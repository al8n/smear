//! Constant expression evaluation and model emission (§5.1–§5.6).
//!
//! Expressions live inside `const { … }` blocks and are represented in [`RawValues`] as pre-order
//! subtrees rooted at [`RawKind::Unary`] or [`RawKind::Binary`]. Every pass over an expression —
//! evaluation, row emission, and diagnostic reporting — is iterative (explicit heap stacks only,
//! zero recursion, 2S4), so chains of `2^17` operators analyze cleanly on a 2 MiB thread.
//!
//! Plain GraphQL programs allocate nothing here: [`Coercion::exprs`] stays `None` until the first
//! expression is evaluated.

use std::{borrow::Cow, collections::BTreeMap, format, string::String, vec, vec::Vec};

use tokora::{SimpleSpan, diagnostic::Location};

use crate::graphqlx::{
  builtin::spelled,
  code::DiagnosticKind,
  diagnostic::{Diagnostic, Excerpt, Message},
  id::{DefId, PoolRange, TyId, ValueId, dense},
  model::{
    BinaryExpr, BinaryOp, ConstantUse, Expr, IntPrimitive, Primitive, Shape, UnaryExpr, UnaryOp,
  },
  options::IntegerArithmetic,
  raw::{
    FloatSpelling, FloatSuffixKind, IntSpelling, RawBinary, RawKind, RawNode, RawTree, RawUnary,
  },
  resolve::{ConstantLookup, Root},
  types::{Limit, Spent, Stop},
};

use super::{
  Base, Coded, Coercion, Count, FloatBase, Ident, Making, MismatchContext, Mode, Range,
  bigint::{self, BigInt},
  constant::{ConstState, ConstValKind, FloatRowSrc},
  number::{self, ExactFloat},
  range_help,
};

/// Mandatory help for a left shift that overflows under `FinalValue` or `EveryStep` (§5.3, 2S8).
const SHL_OVERFLOW_HELP: &str = "under `IntegerArithmetic::FinalValue` and \
                                 `IntegerArithmetic::EveryStep`, a left shift's result must fit \
                                 the type; write `!(-1 << 31)` or `0x7FFF_FFFF` for a signed \
                                 maximum, `!0xF` for a high-bit mask, or set \
                                 `Options::integer_arithmetic` to `IntegerArithmetic::Rust`";

/// Target type at which a constant expression is computed.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum ExprTarget {
  Int {
    signed: bool,
    width: u32,
    non_zero: bool,
  },
  Float {
    single: bool,
  },
  Bool,
}

impl ExprTarget {
  /// Target type for inner operands of an expression: strips `non_zero` (§5.2).
  const fn inner(self) -> Self {
    match self {
      Self::Int { signed, width, .. } => Self::Int {
        signed,
        width,
        non_zero: false,
      },
      Self::Float { single } => Self::Float { single },
      Self::Bool => Self::Bool,
    }
  }

  /// Target type from a coercion [`Base`], when the base supports operators.
  pub(super) const fn from_base(base: Base) -> Option<Self> {
    match base {
      Base::Int(Range {
        signed,
        width,
        non_zero,
      }) => Some(Self::Int {
        signed,
        width,
        non_zero,
      }),
      Base::Float(FloatBase { single }) => Some(Self::Float { single }),
      Base::Bool => Some(Self::Bool),
      _ => None,
    }
  }
}

/// Lazily allocated expression evaluation state and caches on [`Coercion`].
#[derive(Default)]
pub(super) struct ExprState {
  /// Cached nullable `u32` `TyId` for shift right operands (DC18).
  u32_ty: Option<TyId>,
  /// Cached nullable `u8` `TyId` for expressions inside `bytes` lists.
  u8_ty: Option<TyId>,
  /// Evaluation results memoized by `(root_node, target, env)` for non-judge evaluations.
  cache: BTreeMap<(u32, ExprTarget, Option<TyId>), CachedExpr>,
  /// Per-node results for successful cached expressions (`root..raw.after`).
  nodes: Vec<CachedNode>,
  /// Stored failure payloads referenced by `CachedExpr::Err` and `Why::ExprFailed`.
  fails: Vec<ExprFail>,
  /// Reusable little-endian magnitude buffer when materializing computed `IntRow`s.
  le_buf: Vec<u8>,
}

/// Memoized evaluation outcome for a `(root_node, target, env)` expression.
#[derive(Clone, Copy)]
enum CachedExpr {
  Ok {
    /// Range in `ExprState::nodes` matching `root_node..raw.after` 1-to-1.
    nodes: PoolRange,
    /// Root value summary for constants and set/map identities.
    root: CachedRoot,
    /// Exact number of `ValueRow`s emitted by this expression (excluding `RawKind::Typed` wrappers).
    emitted_rows: u32,
    /// Whether this expression contains any `RawKind::Typed` operand wrapper.
    has_typed: bool,
  },
  Err(u32),
}

/// Summary of an evaluated expression's root value.
#[derive(Clone, Copy)]
pub(super) enum CachedRoot {
  Int {
    row: u32,
    negative: bool,
    bits: u64,
    power: bool,
  },
  Float {
    row: u32,
    value: f64,
    single: bool,
  },
  Bool(bool),
}

/// Per-node cached evaluation output for emitting `ValueRow`s without re-evaluating.
#[derive(Clone, Copy)]
struct CachedNode {
  /// Operand type (`None` for the root node, which receives the caller's expected `TyId`).
  ty: Option<TyId>,
  /// Materialized scalar value.
  val: CachedVal,
  /// Whether this intermediate operand lies outside its type's range (`FinalValue` only).
  out_of_range: bool,
  /// Constant referenced by this operand, when it was a constant path (`Expr::Constant`).
  const_def: Option<DefId>,
}

#[derive(Clone, Copy)]
enum CachedVal {
  IntRow(u32),
  FloatRow(u32),
  Bool(bool),
}

impl Default for CachedNode {
  fn default() -> Self {
    Self {
      ty: None,
      val: CachedVal::Bool(false),
      out_of_range: false,
      const_def: None,
    }
  }
}

/// Target description carried by [`ExprFail::DisallowedOp`].
#[derive(Clone, Copy)]
enum DisallowedTarget {
  Float { single: bool },
  Bool,
  Other(Option<TyId>),
}

/// Why an operand is refused with `invalid-operand`.
#[derive(Clone, Copy)]
enum InvalidOperandReason {
  /// Wrong literal kind, wrong suffix, or non-constant path.
  WrongKind { expected_ty: Option<TyId> },
  /// Integer literal or integer constant used in a float expression while
  /// `Options::integer_operands_in_floats` is off.
  IntInFloat {
    single: bool,
    const_def: Option<DefId>,
  },
  /// Constant whose value kind does not match the expression's computed type.
  ConstWrongKind {
    const_def: DefId,
    expected_ty: Option<TyId>,
  },
  /// Typed form operand whose type does not match the expression's operand type (gate S2).
  TypedMismatch {
    actual_ty: TyId,
    expected_ty: Option<TyId>,
  },
}

/// Why a literal operand overflowed its type.
#[derive(Clone, Copy)]
enum LiteralOverflowWhy {
  IntRange(Range),
  FloatSingle,
  FloatInfinite,
}

/// Why a constant operand failed conversion or range checking.
#[derive(Clone, Copy)]
enum ConstOperandMismatch {
  IntRange(Range),
  FloatSingle,
  FloatInfinite,
  InexactInt { int_row: u32, single: bool },
  InexactFloat { value: f64 },
}

/// Why an operator overflowed.
#[derive(Clone)]
enum OpOverflowKind {
  Int {
    signed: bool,
    width: u32,
    value_text: String,
  },
  UnsignedNot {
    width: u32,
    value_text: String,
  },
  Shl {
    signed: bool,
    width: u32,
  },
  Float {
    single: bool,
  },
}

/// Failure produced while evaluating a constant expression.
#[derive(Clone)]
enum ExprFail {
  /// Already reported (lowering refusal, cyclic/failed constant, ambiguous glob, resolver error).
  Silent,
  /// `Limits::max_expression_steps` exhausted at `operator`.
  ExprLimit { operator: SimpleSpan },
  /// `Limits::max_value_steps` exhausted converting a long decimal integer literal.
  ValueLimit { node: u32, digits: u64 },
  /// Operator used where no operator (or not this operator) may stand.
  DisallowedOp {
    operator: SimpleSpan,
    target: DisallowedTarget,
    op_str: &'static str,
  },
  /// Operand of wrong kind, wrong suffix, non-constant path, or int operand in float.
  InvalidOperand {
    operand: u32,
    reason: InvalidOperandReason,
  },
  /// Literal operand out of range.
  LiteralOverflow { node: u32, why: LiteralOverflowWhy },
  /// Constant operand out of range or inexact float conversion.
  ConstOperand {
    node: u32,
    const_def: DefId,
    mismatch: ConstOperandMismatch,
  },
  /// Division or remainder by zero.
  DivisionByZero {
    operator: SimpleSpan,
    left: SimpleSpan,
    right: SimpleSpan,
  },
  /// Shift amount outside `0..width`.
  ShiftOutOfRange {
    operator: SimpleSpan,
    left: SimpleSpan,
    right: SimpleSpan,
    amount: String,
    width: u32,
  },
  /// Overflow at an operator (`-`, `!`, `+`, `-`, `*`, `/`, `<<`, or float arithmetic).
  OpOverflow {
    operator: SimpleSpan,
    left: SimpleSpan,
    right: Option<SimpleSpan>,
    kind: OpOverflowKind,
  },
  /// Final value of an integer position out of range (`FinalValue`).
  FinalOverflow {
    root: SimpleSpan,
    signed: bool,
    width: u32,
    value_text: String,
  },
  /// A typed operand `T(…)` whose type failed to resolve; reported via `report_raw_type_errors`.
  UnresolvedTyped { raw_type: u32 },
  /// A typed operand `T(…)` whose type is still open (names type parameters).
  OpenTyped,
  /// Rebuilding a typed operand `T(…)` under type arguments hit a resource limit.
  TypedStop { node: u32, stop: Stop },
  /// Final value of a `NonZero<P>` position is zero.
  NonZeroZero { root: SimpleSpan },
}

/// Value held on the iterative evaluator's value stack.
enum EvalVal {
  Int(BigInt),
  Float(f64),
  Bool(bool),
  /// An unsuffixed shift-amount literal whose digit count exceeds `u32`, kept unconverted so the
  /// enclosing shift reports `shift-out-of-range` without spending decimal conversion work.
  OutOfRangeShift(u32),
}

/// Role of an expression node relative to its enclosing position.
#[derive(Clone, Copy, PartialEq, Eq)]
enum PositionRole {
  /// Whole expression root: final value must fit `P` (and be non-zero for `NonZero<P>`).
  Root,
  /// Right operand of `<<` or `>>`: final value must satisfy `0 <= s < width`, otherwise the
  /// enclosing shift reports `shift-out-of-range` with both operand labels.
  ShiftAmount,
  /// Ordinary inner operand.
  Inner,
}

/// Frame of the iterative post-order expression evaluator.
#[derive(Clone, Copy)]
enum EvalFrame {
  Enter {
    node: u32,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    role: PositionRole,
  },
  ApplyUnary {
    node: u32,
    unary: RawUnary,
    operand_node: u32,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    role: PositionRole,
  },
  ApplyBinary {
    node: u32,
    binary: RawBinary,
    left_node: u32,
    right_node: u32,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    role: PositionRole,
  },
}

/// Outcome of pre-evaluating an expression inside a constant definition.
pub(super) enum ConstExprOutcome {
  Value(ConstValKind, Option<Ident>),
  Failed,
  LimitHit(u32),
}

/// Result of judging an expression without keeping any rows or model entries.
pub(super) enum JudgeExprOutcome {
  Ok {
    ident: Option<Ident>,
    emitted_rows: u32,
  },
  Unfit,
  OpenTyped,
  ExprLimit,
  ValueLimit,
  Unbuilt(Limit),
}

impl Coercion<'_, '_, '_> {
  /// Returns a mutable reference to the lazily allocated [`ExprState`].
  fn exprs_mut(&mut self) -> &mut ExprState {
    self.exprs.get_or_insert_with(Default::default)
  }

  /// Stores `fail` in [`ExprState::fails`] and returns its index.
  fn push_expr_fail(&mut self, fail: ExprFail) -> u32 {
    let exprs = self.exprs_mut();
    let idx = dense(exprs.fails.len());
    exprs.fails.push(fail);
    idx
  }

  /// Whether stored failure `fail_idx` is `ExprFail::ExprLimit`.
  pub(super) fn is_expr_limit(&self, fail_idx: u32) -> bool {
    self
      .exprs
      .as_ref()
      .and_then(|e| e.fails.get(fail_idx as usize))
      .is_some_and(|f| matches!(f, ExprFail::ExprLimit { .. }))
  }

  /// Whether stored failure `fail_idx` is `ExprFail::ValueLimit` or a `Stop::Steps` typed stop.
  pub(super) fn is_expr_value_limit(&self, fail_idx: u32) -> bool {
    self
      .exprs
      .as_ref()
      .and_then(|e| e.fails.get(fail_idx as usize))
      .is_some_and(|f| {
        matches!(
          f,
          ExprFail::ValueLimit { .. }
            | ExprFail::TypedStop {
              stop: Stop::Steps,
              ..
            }
        )
      })
  }

  /// If stored failure `fail_idx` is a type-building limit from a typed operand, returns that limit.
  pub(super) fn expr_unbuilt_limit(&self, fail_idx: u32) -> Option<Limit> {
    self
      .exprs
      .as_ref()
      .and_then(|e| e.fails.get(fail_idx as usize))
      .and_then(|f| match f {
        ExprFail::TypedStop {
          stop: Stop::Built(limit),
          ..
        } => Some(*limit),
        _ => None,
      })
  }

  /// Whether stored failure `fail_idx` is `ExprFail::OpenTyped`.
  pub(super) fn is_expr_open_typed(&self, fail_idx: u32) -> bool {
    self
      .exprs
      .as_ref()
      .and_then(|e| e.fails.get(fail_idx as usize))
      .is_some_and(|f| matches!(f, ExprFail::OpenTyped))
  }

  /// If stored failure `fail_idx` is `ExprFail::UnresolvedTyped`, returns its `RawType` index.
  pub(super) fn expr_unresolved_typed(&self, fail_idx: u32) -> Option<u32> {
    self
      .exprs
      .as_ref()
      .and_then(|e| e.fails.get(fail_idx as usize))
      .and_then(|f| match f {
        ExprFail::UnresolvedTyped { raw_type } => Some(*raw_type),
        _ => None,
      })
  }

  /// Whether stored failure `fail_idx` is `ExprFail::Silent` (already reported elsewhere).
  pub(super) fn is_expr_silent(&self, fail_idx: u32) -> bool {
    self
      .exprs
      .as_ref()
      .and_then(|e| e.fails.get(fail_idx as usize))
      .is_some_and(|f| matches!(f, ExprFail::Silent))
  }

  /// Nullable `TyId` of `core`'s `u32` primitive, cached for shift right operands (DC18).
  fn u32_ty(&mut self) -> Option<TyId> {
    if let Some(ty) = self.exprs.as_ref().and_then(|e| e.u32_ty) {
      return Some(ty);
    }
    let def = self.find_int_primitive_def(false, 32)?;
    let ty = self.builder.intern_named(def, &[], false);
    self.exprs_mut().u32_ty = Some(ty);
    Some(ty)
  }

  /// Nullable `TyId` of `core`'s `u8` primitive, cached for `bytes` list expressions.
  pub(super) fn u8_ty(&mut self) -> Option<TyId> {
    if let Some(ty) = self.exprs.as_ref().and_then(|e| e.u8_ty) {
      return Some(ty);
    }
    let def = self.find_int_primitive_def(false, 8)?;
    let ty = self.builder.intern_named(def, &[], false);
    self.exprs_mut().u8_ty = Some(ty);
    Some(ty)
  }

  /// Looks up the `DefId` of an integer primitive materialized in `core`.
  fn find_int_primitive_def(&self, signed: bool, width: u32) -> Option<DefId> {
    let wanted = Primitive::Int(IntPrimitive::new(signed, width));
    self
      .primitives
      .iter()
      .find(|&&(p, _): &&(Primitive, DefId)| p == wanted)
      .map(|&(_, def)| def)
  }

  /// Nullable operand type for an expression expected at `ty` (`P` for `P!` / `NonZero<P>`,
  /// `f32`/`f64`/`bool` without `!`, per §5.2).
  fn operand_ty_of(&mut self, ty: Option<TyId>, base: Base) -> Option<TyId> {
    let ty = ty?;
    match (base, self.builder.ty_shape(ty)) {
      (Base::Int(Range { non_zero: true, .. }), Some(Shape::Named(_))) => {
        self.builder.ty_args(ty).first().copied()
      }
      (_, Some(Shape::Named(def))) => Some(self.nullable(ty, def)),
      _ => Some(ty),
    }
  }

  /// Charges `steps` against `Limits::max_expression_steps` (skipped for built-in library sources).
  fn charge_expr_steps(&mut self, steps: u64, library: bool) -> bool {
    if library {
      return true;
    }
    match u32::try_from(steps) {
      Ok(n) => self.expr_steps.charge(n),
      Err(_) => false,
    }
  }

  /// Evaluates an expression rooted at `node` (`Unary` or `Binary`) for a constant definition in
  /// the pre-pass, caching its result for the main walk and returning the root [`ConstValKind`]
  /// and [`Ident`].
  pub(super) fn eval_expr_for_const(
    &mut self,
    node: u32,
    tree: RawTree,
    ty: Option<TyId>,
    base: Base,
    env: Option<(TyId, DefId)>,
  ) -> ConstExprOutcome {
    let Some(target) = ExprTarget::from_base(base) else {
      return ConstExprOutcome::Failed;
    };
    let operand_ty = self.operand_ty_of(ty, base);
    match self.eval_expr_cached(node, tree, target, operand_ty, env) {
      CachedExpr::Ok { root, .. } => match root {
        CachedRoot::Int {
          row,
          negative,
          bits,
          power,
        } => ConstExprOutcome::Value(
          ConstValKind::Int {
            row,
            negative,
            bits,
            power,
          },
          Some(Ident::IntRow(row)),
        ),
        CachedRoot::Float { row, value, single } => {
          let ident = float_ident(value, single);
          ConstExprOutcome::Value(ConstValKind::Float { row, value, single }, Some(ident))
        }
        CachedRoot::Bool(flag) => {
          ConstExprOutcome::Value(ConstValKind::Bool(flag), Some(Ident::Bool(flag)))
        }
      },
      CachedExpr::Err(fail_idx) => {
        let is_limit = self
          .exprs
          .as_ref()
          .and_then(|e| e.fails.get(fail_idx as usize))
          .is_some_and(|f| {
            matches!(
              f,
              ExprFail::ExprLimit { .. } | ExprFail::ValueLimit { .. } | ExprFail::TypedStop { .. }
            )
          });
        if is_limit {
          ConstExprOutcome::LimitHit(fail_idx)
        } else {
          ConstExprOutcome::Failed
        }
      }
    }
  }

  /// Evaluates an expression inside a `bytes` list element (`const { [1 + 2, 0xFF] }`) at `u8`.
  /// Returns `Ok(byte)` or `Err(fail_idx)`. Does not emit child `ValueRow`s or unused `IntRow`s;
  /// `self.byte_strings` caches the resulting `Bytes` for the enclosing list node.
  pub(super) fn eval_byte_list_expr(
    &mut self,
    node: u32,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
  ) -> Result<u8, u32> {
    let target = ExprTarget::Int {
      signed: false,
      width: 8,
      non_zero: false,
    };
    let operand_ty = self.u8_ty();
    match self.eval_expr_uncached(node, tree, target, operand_ty, env, false) {
      Ok((EvalVal::Int(val), _, _)) => Ok(val.to_u32().unwrap_or(0) as u8),
      Ok(_) => Err(self.push_expr_fail(ExprFail::Silent)),
      Err(fail) => Err(self.push_expr_fail(fail)),
    }
  }

  /// Handles `RawKind::Unary(_) | RawKind::Binary(_)` inside `make()`: evaluates (or reads from
  /// cache), emits all operand `ValueRow`s in pre-order on success, sets `Expr::Unary`/`Binary`,
  /// `Value::ty()`, `Value::path()`, and `Value::is_in_range()`, or reports the single diagnostic
  /// on failure while leaving `id` as one unresolved row.
  pub(super) fn make_expr(&mut self, id: ValueId, making: Making, base: Base) {
    let Making {
      node,
      ty,
      tree,
      mode,
      env,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let Some(target) = ExprTarget::from_base(base) else {
      if mode.written() {
        let (operator, op_str) = self.operator_span_and_str(raw.kind, raw.span);
        self.report_expr_fail_val(
          &ExprFail::DisallowedOp {
            operator,
            target: DisallowedTarget::Other(ty),
            op_str,
          },
          tree,
          ty,
          mode,
        );
      }
      return;
    };
    let operand_ty = self.operand_ty_of(ty, base);
    match self.eval_expr_cached(node, tree, target, operand_ty, env) {
      CachedExpr::Ok {
        nodes,
        root,
        has_typed,
        ..
      } => {
        self.write_expr_rows(id, node, raw.after, tree, ty, mode, nodes, has_typed);
        let ident = root_ident(root);
        if let Some(last) = self.idents.last_mut() {
          last.ident = Some(ident);
        }
      }
      CachedExpr::Err(fail_idx) => {
        if self.is_expr_open_typed(fail_idx) {
          self.tree_saw_open_typed = true;
          self.literal(id, node, tree);
        } else if mode.written() {
          self.report_expr_fail(fail_idx, tree, ty, mode);
        }
      }
    }
  }

  /// Handles `RawKind::Unary(_) | RawKind::Binary(_)` inside `count_node()`.
  ///
  /// Remember `count_node` has ALREADY added `1` row for `node` before matching `Class::Leaf`.
  /// When the expression succeeds, this adds the remaining `(raw.after - node) - 1` operand rows.
  /// When it fails, no extra rows are added (matching `make_expr`'s single unresolved row).
  #[allow(
    clippy::too_many_arguments,
    reason = "mirrors count_node's own arguments plus the classified Base"
  )]
  pub(super) fn count_expr(
    &mut self,
    node: u32,
    ty: Option<TyId>,
    base: Base,
    slot: Option<u32>,
    charged: bool,
    judged: bool,
  ) -> Result<(), Count> {
    if self.raw.nodes.get(node as usize).is_none() {
      return Ok(());
    }
    let Some(frame) = self.frames.last().copied() else {
      return Ok(());
    };
    let Some(tree) = self.raw.trees.get(frame.tree as usize).copied() else {
      return Ok(());
    };
    let Some(target) = ExprTarget::from_base(base) else {
      if judged {
        self.misfit();
      }
      return Ok(());
    };
    let operand_ty = self.operand_ty_of(ty, base);
    let env = frame.env;

    // During post-walk instantiation checks (`checking_instantiations`), evaluate without keeping
    // anything in `model` or `ExprState::cache` (§5.4). During the walk (`ask` for omitted
    // defaults that are about to be copied), evaluate and cache so `count` and `make` share the
    // exact result and never double-charge `max_expression_steps`.
    if self.checking_instantiations {
      if let Some(top) = self.frames.last_mut() {
        top.has_uncached_expr = true;
      }
      match self.judge_expr_uncached(node, tree, target, operand_ty, env, slot.is_some()) {
        JudgeExprOutcome::Ok {
          ident,
          emitted_rows,
        } => {
          if let Some(slot) = slot
            && let Some(held) = self.held.get_mut(slot as usize)
          {
            *held = ident;
          }
          let extra = emitted_rows.saturating_sub(1);
          if extra > 0 {
            self.add_rows(extra, charged)?;
          }
          Ok(())
        }
        JudgeExprOutcome::Unfit => {
          if judged {
            self.misfit();
          }
          Ok(())
        }
        JudgeExprOutcome::OpenTyped => Ok(()),
        JudgeExprOutcome::ExprLimit => Err(Count::PastExpr),
        JudgeExprOutcome::ValueLimit => Err(Count::Past),
        JudgeExprOutcome::Unbuilt(limit) => Err(Count::Unbuilt(limit)),
      }
    } else {
      match self.eval_expr_cached(node, tree, target, operand_ty, env) {
        CachedExpr::Ok {
          root, emitted_rows, ..
        } => {
          if let Some(slot) = slot
            && let Some(held) = self.held.get_mut(slot as usize)
          {
            *held = Some(root_ident(root));
          }
          let extra = emitted_rows.saturating_sub(1);
          if extra > 0 {
            self.add_rows(extra, charged)?;
          }
          Ok(())
        }
        CachedExpr::Err(fail_idx) => {
          if self.is_expr_open_typed(fail_idx) {
            return Ok(());
          }
          if self.is_expr_limit(fail_idx) {
            return Err(Count::PastExpr);
          }
          if self.is_expr_value_limit(fail_idx) {
            return Err(Count::Past);
          }
          if let Some(limit) = self.expr_unbuilt_limit(fail_idx) {
            return Err(Count::Unbuilt(limit));
          }
          if judged && !self.is_expr_silent(fail_idx) {
            self.misfit();
          }
          Ok(())
        }
      }
    }
  }

  /// Evaluates `(node, target, env)` once and caches the result in `self.exprs`.
  fn eval_expr_cached(
    &mut self,
    node: u32,
    tree: RawTree,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    env: Option<(TyId, DefId)>,
  ) -> CachedExpr {
    let env_key = if self.raw.has_typed_forms
      && let (Some((t, def)), Some(owner)) = (env, tree.owner)
      && def == owner
    {
      Some(self.nullable(t, def))
    } else {
      None
    };
    if let Some(&cached) = self
      .exprs
      .as_ref()
      .and_then(|e| e.cache.get(&(node, target, env_key)))
    {
      return cached;
    }
    let outcome = match self.eval_expr_materialize(node, tree, target, operand_ty, env) {
      Ok((nodes, root, emitted_rows, has_typed)) => CachedExpr::Ok {
        nodes,
        root,
        emitted_rows,
        has_typed,
      },
      Err(fail) => CachedExpr::Err(self.push_expr_fail(fail)),
    };
    self
      .exprs_mut()
      .cache
      .insert((node, target, env_key), outcome);
    outcome
  }

  /// Evaluates an expression in judge-only mode: charges `max_expression_steps`, keeps nothing in
  /// `model.ints`, `model.floats`, or `ExprState::cache`.
  fn judge_expr_uncached(
    &mut self,
    node: u32,
    tree: RawTree,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    env: Option<(TyId, DefId)>,
    need_ident: bool,
  ) -> JudgeExprOutcome {
    match self.eval_expr_uncached(node, tree, target, operand_ty, env, need_ident) {
      Ok((_, ident, emitted_rows)) => JudgeExprOutcome::Ok {
        ident,
        emitted_rows,
      },
      Err(ExprFail::ExprLimit { .. }) => JudgeExprOutcome::ExprLimit,
      Err(ExprFail::ValueLimit { .. })
      | Err(ExprFail::TypedStop {
        stop: Stop::Steps, ..
      }) => JudgeExprOutcome::ValueLimit,
      Err(ExprFail::TypedStop {
        stop: Stop::Built(limit),
        ..
      }) => JudgeExprOutcome::Unbuilt(limit),
      Err(ExprFail::OpenTyped) => JudgeExprOutcome::OpenTyped,
      Err(ExprFail::Silent) => JudgeExprOutcome::Ok {
        ident: None,
        emitted_rows: 1,
      },
      Err(_) => JudgeExprOutcome::Unfit,
    }
  }

  /// Evaluates `root_node..after` iteratively, materializing `IntRow`/`FloatRow`s and per-node
  /// [`CachedNode`] entries into `ExprState::nodes`.
  fn eval_expr_materialize(
    &mut self,
    root_node: u32,
    tree: RawTree,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    env: Option<(TyId, DefId)>,
  ) -> Result<(PoolRange, CachedRoot, u32, bool), ExprFail> {
    let raw = self
      .raw
      .nodes
      .get(root_node as usize)
      .copied()
      .ok_or(ExprFail::Silent)?;
    let count = raw.after.saturating_sub(root_node) as usize;
    let mut local_nodes: Vec<CachedNode> = vec![CachedNode::default(); count];
    let mut has_typed = false;
    let root_val = self.eval_expr_loop(
      root_node,
      tree,
      target,
      operand_ty,
      env,
      Some(&mut local_nodes),
      &mut has_typed,
    )?;

    let emitted_rows = if has_typed {
      (root_node..raw.after)
        .filter(|&n| !matches!(self.kind(n), RawKind::Typed(_)))
        .count() as u32
    } else {
      dense(count)
    };

    let root_cached = local_nodes[0];
    let root_summary = match (target, root_val, root_cached.val) {
      (ExprTarget::Int { .. }, EvalVal::Int(val), CachedVal::IntRow(row)) => CachedRoot::Int {
        row,
        negative: val.is_negative(),
        bits: val.bit_length(),
        power: val.is_power_of_two(),
      },
      (ExprTarget::Float { single }, EvalVal::Float(value), CachedVal::FloatRow(row)) => {
        CachedRoot::Float { row, value, single }
      }
      (ExprTarget::Bool, EvalVal::Bool(flag), CachedVal::Bool(_)) => CachedRoot::Bool(flag),
      _ => return Err(ExprFail::Silent),
    };

    let exprs = self.exprs_mut();
    let start = dense(exprs.nodes.len());
    exprs.nodes.extend(local_nodes);
    let end = dense(exprs.nodes.len());
    Ok((
      PoolRange { start, end },
      root_summary,
      emitted_rows,
      has_typed,
    ))
  }

  /// Evaluates `root_node..after` iteratively without storing anything in `model` or
  /// `ExprState::cache`. When `need_ident` is true, produces a root [`Ident`] using coercion's own
  /// scratch pool (never `model.magnitudes`).
  fn eval_expr_uncached(
    &mut self,
    root_node: u32,
    tree: RawTree,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    env: Option<(TyId, DefId)>,
    need_ident: bool,
  ) -> Result<(EvalVal, Option<Ident>, u32), ExprFail> {
    let mut has_typed = false;
    let root_val = self.eval_expr_loop(
      root_node,
      tree,
      target,
      operand_ty,
      env,
      None,
      &mut has_typed,
    )?;
    let emitted_rows = self
      .raw
      .nodes
      .get(root_node as usize)
      .map_or(1, |raw: &RawNode| {
        if has_typed {
          (root_node..raw.after)
            .filter(|&n| !matches!(self.kind(n), RawKind::Typed(_)))
            .count() as u32
        } else {
          raw.after.saturating_sub(root_node)
        }
      });
    let ident = if need_ident {
      Some(match (target, &root_val) {
        (ExprTarget::Int { .. }, EvalVal::Int(val)) => {
          let start = dense(self.magnitudes.len());
          let mut buf = Vec::new();
          val.write_le_bytes(&mut buf);
          let len = dense(buf.len());
          self.magnitudes.extend_from_slice(&buf);
          Ident::Int(super::Digits {
            negative: val.is_negative() && len != 0,
            start,
            len,
          })
        }
        (ExprTarget::Float { single }, EvalVal::Float(v)) => float_ident(*v, single),
        (ExprTarget::Bool, EvalVal::Bool(flag)) => Ident::Bool(*flag),
        _ => return Ok((root_val, None, emitted_rows)),
      })
    } else {
      None
    };
    Ok((root_val, ident, emitted_rows))
  }

  /// Core iterative post-order expression evaluator (zero recursion, 2S4).
  ///
  /// When `out_nodes` is `Some`, populates one [`CachedNode`] per raw node in `root_node..after`
  /// and materializes `IntRow`/`FloatRow` records in `self.builder`. When `out_nodes` is `None`,
  /// performs pure evaluation in judge mode without modifying `self.builder`.
  #[allow(
    clippy::too_many_arguments,
    reason = "iterative evaluator tracks root node, tree, target, expected operand type, generic env, optional node output, and typed flag"
  )]
  fn eval_expr_loop(
    &mut self,
    root_node: u32,
    tree: RawTree,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    env: Option<(TyId, DefId)>,
    mut out_nodes: Option<&mut [CachedNode]>,
    has_typed: &mut bool,
  ) -> Result<EvalVal, ExprFail> {
    let library = tree.source < self.supplied;
    let arithmetic = self.types.options().integer_arithmetic();
    let judge = out_nodes.is_none();

    let mut frames: Vec<EvalFrame> = vec![EvalFrame::Enter {
      node: root_node,
      target,
      operand_ty,
      role: PositionRole::Root,
    }];
    let mut vals: Vec<EvalVal> = Vec::new();

    while let Some(frame) = frames.pop() {
      match frame {
        EvalFrame::Enter {
          node,
          target,
          operand_ty,
          role,
        } => {
          let raw = self
            .raw
            .nodes
            .get(node as usize)
            .copied()
            .ok_or(ExprFail::Silent)?;
          match raw.kind {
            RawKind::Unary(u_idx) => {
              let unary = self
                .raw
                .unaries
                .get(u_idx as usize)
                .copied()
                .ok_or(ExprFail::Silent)?;
              self.check_unary_allowed(unary, target)?;
              let operand_node = node.saturating_add(1);
              frames.push(EvalFrame::ApplyUnary {
                node,
                unary,
                operand_node,
                target,
                operand_ty,
                role,
              });
              frames.push(EvalFrame::Enter {
                node: operand_node,
                target: target.inner(),
                operand_ty,
                role: PositionRole::Inner,
              });
            }
            RawKind::Binary(b_idx) => {
              let binary = self
                .raw
                .binaries
                .get(b_idx as usize)
                .copied()
                .ok_or(ExprFail::Silent)?;
              self.check_binary_allowed(binary, target)?;
              let left_node = node.saturating_add(1);
              let right_node = self
                .raw
                .nodes
                .get(left_node as usize)
                .map_or(raw.after, |n| n.after);
              let (right_target, right_op_ty, right_role) =
                if matches!(binary.op, BinaryOp::Shl | BinaryOp::Shr) {
                  (
                    ExprTarget::Int {
                      signed: false,
                      width: 32,
                      non_zero: false,
                    },
                    self.u32_ty(),
                    PositionRole::ShiftAmount,
                  )
                } else {
                  (target.inner(), operand_ty, PositionRole::Inner)
                };
              frames.push(EvalFrame::ApplyBinary {
                node,
                binary,
                left_node,
                right_node,
                target,
                operand_ty,
                role,
              });
              frames.push(EvalFrame::Enter {
                node: right_node,
                target: right_target,
                operand_ty: right_op_ty,
                role: right_role,
              });
              frames.push(EvalFrame::Enter {
                node: left_node,
                target: target.inner(),
                operand_ty,
                role: PositionRole::Inner,
              });
            }
            RawKind::Typed(raw_type) => {
              *has_typed = true;
              let resolved = match self.resolve_raw_type_silent(raw_type, tree, env, library) {
                Ok(r) => r,
                Err(stop) => return Err(ExprFail::TypedStop { node, stop }),
              };
              let Some(t_ty) = resolved else {
                return Err(ExprFail::UnresolvedTyped { raw_type });
              };
              if !self.builder.ty_closed(t_ty) {
                return Err(ExprFail::OpenTyped);
              }
              if !operand_ty.is_some_and(|exp| self.same_nullable(t_ty, exp)) {
                return Err(ExprFail::InvalidOperand {
                  operand: node,
                  reason: InvalidOperandReason::TypedMismatch {
                    actual_ty: t_ty,
                    expected_ty: operand_ty,
                  },
                });
              }
              // A typed value's inside is a position of its own (§5.3:1106).
              frames.push(EvalFrame::Enter {
                node: node.saturating_add(1),
                target,
                operand_ty,
                role: PositionRole::Root,
              });
            }
            _ => {
              let (val, cached) = self
                .eval_leaf_operand(node, raw, tree, target, operand_ty, role, arithmetic, judge)?;
              if let Some(slot) = out_nodes
                .as_deref_mut()
                .and_then(|slice| slice.get_mut((node - root_node) as usize))
              {
                *slot = cached;
              }
              vals.push(val);
            }
          }
        }
        EvalFrame::ApplyUnary {
          node,
          unary,
          operand_node,
          target,
          operand_ty,
          role,
        } => {
          let operand_val = vals.pop().ok_or(ExprFail::Silent)?;
          let operand_span = self
            .raw
            .nodes
            .get(operand_node as usize)
            .map_or(SimpleSpan::new(0, 0), |n| n.span);
          let node_span = self
            .raw
            .nodes
            .get(node as usize)
            .map_or(SimpleSpan::new(0, 0), |n| n.span);
          let (res_val, out_of_range) = match (target, operand_val) {
            (ExprTarget::Bool, EvalVal::Bool(flag)) => {
              if !self.charge_expr_steps(1, library) {
                return Err(ExprFail::ExprLimit {
                  operator: unary.operator,
                });
              }
              (EvalVal::Bool(!flag), false)
            }
            (ExprTarget::Float { single }, EvalVal::Float(v)) => {
              if !self.charge_expr_steps(1, library) {
                return Err(ExprFail::ExprLimit {
                  operator: unary.operator,
                });
              }
              let res = if single { f64::from(-(v as f32)) } else { -v };
              (EvalVal::Float(res), false)
            }
            (
              ExprTarget::Int {
                signed,
                width,
                non_zero,
              },
              EvalVal::Int(a),
            ) => {
              let op_cost = 1u64.saturating_add(a.limb_count());
              if !self.charge_expr_steps(op_cost, library) {
                return Err(ExprFail::ExprLimit {
                  operator: unary.operator,
                });
              }
              let res = match unary.op {
                UnaryOp::Neg => {
                  let r = a.neg();
                  if !self.charge_expr_steps(r.limb_count(), library) {
                    return Err(ExprFail::ExprLimit {
                      operator: unary.operator,
                    });
                  }
                  if arithmetic != IntegerArithmetic::FinalValue && !r.fits(signed, width) {
                    return Err(ExprFail::OpOverflow {
                      operator: unary.operator,
                      left: operand_span,
                      right: None,
                      kind: OpOverflowKind::Int {
                        signed,
                        width,
                        value_text: r.format_bounded(),
                      },
                    });
                  }
                  r
                }
                UnaryOp::Not => {
                  if signed {
                    let r = a.not_signed();
                    if !self.charge_expr_steps(r.limb_count(), library) {
                      return Err(ExprFail::ExprLimit {
                        operator: unary.operator,
                      });
                    }
                    if arithmetic != IntegerArithmetic::FinalValue && !r.fits(signed, width) {
                      return Err(ExprFail::OpOverflow {
                        operator: unary.operator,
                        left: operand_span,
                        right: None,
                        kind: OpOverflowKind::Int {
                          signed,
                          width,
                          value_text: r.format_bounded(),
                        },
                      });
                    }
                    r
                  } else {
                    if !a.fits(false, width) {
                      return Err(ExprFail::OpOverflow {
                        operator: unary.operator,
                        left: operand_span,
                        right: None,
                        kind: OpOverflowKind::UnsignedNot {
                          width,
                          value_text: a.format_bounded(),
                        },
                      });
                    }
                    let res_limbs = a.not_unsigned_result_limbs(width);
                    if !self.charge_expr_steps(res_limbs, library) {
                      return Err(ExprFail::ExprLimit {
                        operator: unary.operator,
                      });
                    }
                    a.not_unsigned_with_limbs(width, res_limbs as usize)
                  }
                }
              };
              let oor =
                check_position_root(&res, node_span, signed, width, non_zero, role, arithmetic)?;
              (EvalVal::Int(res), oor)
            }
            _ => return Err(ExprFail::Silent),
          };
          if let Some(nodes_slice) = out_nodes.as_deref_mut() {
            let skip_materialize = role == PositionRole::ShiftAmount
              && matches!(&res_val, EvalVal::Int(v) if !v.fits(false, 32));
            if !skip_materialize {
              let cached = self.materialize_computed(
                node,
                tree,
                &res_val,
                if node == root_node { None } else { operand_ty },
                out_of_range,
              );
              if let Some(slot) = nodes_slice.get_mut((node - root_node) as usize) {
                *slot = cached;
              }
            }
          }
          vals.push(res_val);
        }
        EvalFrame::ApplyBinary {
          node,
          binary,
          left_node,
          right_node,
          target,
          operand_ty,
          role,
        } => {
          let right_val = vals.pop().ok_or(ExprFail::Silent)?;
          let left_val = vals.pop().ok_or(ExprFail::Silent)?;
          let left_span = self
            .raw
            .nodes
            .get(left_node as usize)
            .map_or(SimpleSpan::new(0, 0), |n| n.span);
          let right_span = self
            .raw
            .nodes
            .get(right_node as usize)
            .map_or(SimpleSpan::new(0, 0), |n| n.span);
          let node_span = self
            .raw
            .nodes
            .get(node as usize)
            .map_or(SimpleSpan::new(0, 0), |n| n.span);

          let (res_val, out_of_range) = match (target, left_val, right_val) {
            (ExprTarget::Float { single }, EvalVal::Float(a), EvalVal::Float(b)) => {
              if !self.charge_expr_steps(1, library) {
                return Err(ExprFail::ExprLimit {
                  operator: binary.operator,
                });
              }
              if matches!(binary.op, BinaryOp::Div | BinaryOp::Rem) && b == 0.0 {
                return Err(ExprFail::DivisionByZero {
                  operator: binary.operator,
                  left: left_span,
                  right: right_span,
                });
              }
              let res = if single {
                let (af, bf) = (a as f32, b as f32);
                let rf = match binary.op {
                  BinaryOp::Add => af + bf,
                  BinaryOp::Sub => af - bf,
                  BinaryOp::Mul => af * bf,
                  BinaryOp::Div => af / bf,
                  BinaryOp::Rem => af % bf,
                  _ => return Err(ExprFail::Silent),
                };
                if !rf.is_finite() {
                  return Err(ExprFail::OpOverflow {
                    operator: binary.operator,
                    left: left_span,
                    right: Some(right_span),
                    kind: OpOverflowKind::Float { single: true },
                  });
                }
                f64::from(rf)
              } else {
                let r = match binary.op {
                  BinaryOp::Add => a + b,
                  BinaryOp::Sub => a - b,
                  BinaryOp::Mul => a * b,
                  BinaryOp::Div => a / b,
                  BinaryOp::Rem => a % b,
                  _ => return Err(ExprFail::Silent),
                };
                if !r.is_finite() {
                  return Err(ExprFail::OpOverflow {
                    operator: binary.operator,
                    left: left_span,
                    right: Some(right_span),
                    kind: OpOverflowKind::Float { single: false },
                  });
                }
                r
              };
              (EvalVal::Float(res), false)
            }
            (
              ExprTarget::Int { width, .. },
              EvalVal::Int(a),
              EvalVal::OutOfRangeShift(shift_node),
            ) if matches!(binary.op, BinaryOp::Shl | BinaryOp::Shr) => {
              let op_cost = 1u64.saturating_add(a.limb_count());
              if !self.charge_expr_steps(op_cost, library) {
                return Err(ExprFail::ExprLimit {
                  operator: binary.operator,
                });
              }
              let amount = self
                .raw
                .nodes
                .get(shift_node as usize)
                .map_or_else(String::new, |n| {
                  format!("{}", Excerpt(self.raw.text(tree.source, n.span)))
                });
              return Err(ExprFail::ShiftOutOfRange {
                operator: binary.operator,
                left: left_span,
                right: right_span,
                amount,
                width,
              });
            }
            (
              ExprTarget::Int {
                signed,
                width,
                non_zero,
              },
              EvalVal::Int(a),
              EvalVal::Int(b),
            ) => {
              let op_cost = match binary.op {
                BinaryOp::Mul | BinaryOp::Div | BinaryOp::Rem => {
                  1u64.saturating_add(a.limb_count().saturating_mul(b.limb_count()))
                }
                BinaryOp::Add
                | BinaryOp::Sub
                | BinaryOp::BitAnd
                | BinaryOp::BitXor
                | BinaryOp::BitOr
                | BinaryOp::Shl
                | BinaryOp::Shr => 1u64
                  .saturating_add(a.limb_count())
                  .saturating_add(b.limb_count()),
              };
              if !self.charge_expr_steps(op_cost, library) {
                return Err(ExprFail::ExprLimit {
                  operator: binary.operator,
                });
              }
              let res = match binary.op {
                BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul => {
                  let r = match binary.op {
                    BinaryOp::Add => a.add(&b),
                    BinaryOp::Sub => a.sub(&b),
                    BinaryOp::Mul => a.mul(&b),
                    _ => unreachable!(),
                  };
                  if !self.charge_expr_steps(r.limb_count(), library) {
                    return Err(ExprFail::ExprLimit {
                      operator: binary.operator,
                    });
                  }
                  if arithmetic != IntegerArithmetic::FinalValue && !r.fits(signed, width) {
                    return Err(ExprFail::OpOverflow {
                      operator: binary.operator,
                      left: left_span,
                      right: Some(right_span),
                      kind: OpOverflowKind::Int {
                        signed,
                        width,
                        value_text: r.format_bounded(),
                      },
                    });
                  }
                  r
                }
                BinaryOp::Div | BinaryOp::Rem => {
                  let Some((q, rem)) = a.div_rem(&b) else {
                    return Err(ExprFail::DivisionByZero {
                      operator: binary.operator,
                      left: left_span,
                      right: right_span,
                    });
                  };
                  let r = if matches!(binary.op, BinaryOp::Div) {
                    q
                  } else {
                    rem
                  };
                  if !self.charge_expr_steps(r.limb_count(), library) {
                    return Err(ExprFail::ExprLimit {
                      operator: binary.operator,
                    });
                  }
                  if matches!(binary.op, BinaryOp::Div)
                    && arithmetic != IntegerArithmetic::FinalValue
                    && !r.fits(signed, width)
                  {
                    return Err(ExprFail::OpOverflow {
                      operator: binary.operator,
                      left: left_span,
                      right: Some(right_span),
                      kind: OpOverflowKind::Int {
                        signed,
                        width,
                        value_text: r.format_bounded(),
                      },
                    });
                  }
                  r
                }
                BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor => {
                  let r = match binary.op {
                    BinaryOp::BitAnd => a.bitand(&b),
                    BinaryOp::BitOr => a.bitor(&b),
                    BinaryOp::BitXor => a.bitxor(&b),
                    _ => unreachable!(),
                  };
                  if !self.charge_expr_steps(r.limb_count(), library) {
                    return Err(ExprFail::ExprLimit {
                      operator: binary.operator,
                    });
                  }
                  r
                }
                BinaryOp::Shl => {
                  let Some(shift) = b.to_u32().filter(|&s| s < width) else {
                    return Err(ExprFail::ShiftOutOfRange {
                      operator: binary.operator,
                      left: left_span,
                      right: right_span,
                      amount: b.format_bounded(),
                      width,
                    });
                  };
                  if arithmetic == IntegerArithmetic::Rust {
                    let plan = a.plan_shl_rust(shift, signed, width);
                    if !self.charge_expr_steps(plan.result_limbs(), library) {
                      return Err(ExprFail::ExprLimit {
                        operator: binary.operator,
                      });
                    }
                    a.shl_rust_with_plan(shift, width, plan)
                  } else {
                    let fits = a.is_zero()
                      || number::fits(
                        a.is_negative(),
                        a.bit_length().saturating_add(u64::from(shift)),
                        a.is_power_of_two(),
                        signed,
                        width,
                      );
                    if !fits {
                      return Err(ExprFail::OpOverflow {
                        operator: binary.operator,
                        left: left_span,
                        right: Some(right_span),
                        kind: OpOverflowKind::Shl { signed, width },
                      });
                    }
                    let res_limbs = if a.is_zero() {
                      0
                    } else {
                      a.bit_length().saturating_add(u64::from(shift)).div_ceil(64)
                    };
                    if !self.charge_expr_steps(res_limbs, library) {
                      return Err(ExprFail::ExprLimit {
                        operator: binary.operator,
                      });
                    }
                    a.shl_exact(shift)
                  }
                }
                BinaryOp::Shr => {
                  let Some(shift) = b.to_u32().filter(|&s| s < width) else {
                    return Err(ExprFail::ShiftOutOfRange {
                      operator: binary.operator,
                      left: left_span,
                      right: right_span,
                      amount: b.format_bounded(),
                      width,
                    });
                  };
                  let r = a.shr_floor(shift);
                  if !self.charge_expr_steps(r.limb_count(), library) {
                    return Err(ExprFail::ExprLimit {
                      operator: binary.operator,
                    });
                  }
                  r
                }
              };
              let oor =
                check_position_root(&res, node_span, signed, width, non_zero, role, arithmetic)?;
              (EvalVal::Int(res), oor)
            }
            _ => return Err(ExprFail::Silent),
          };
          if let Some(nodes_slice) = out_nodes.as_deref_mut() {
            let skip_materialize = role == PositionRole::ShiftAmount
              && matches!(&res_val, EvalVal::Int(v) if !v.fits(false, 32));
            if !skip_materialize {
              let cached = self.materialize_computed(
                node,
                tree,
                &res_val,
                if node == root_node { None } else { operand_ty },
                out_of_range,
              );
              if let Some(slot) = nodes_slice.get_mut((node - root_node) as usize) {
                *slot = cached;
              }
            }
          }
          vals.push(res_val);
        }
      }
    }

    vals.pop().ok_or(ExprFail::Silent)
  }

  /// Validates that `unary` is permitted on `target`.
  fn check_unary_allowed(&self, unary: RawUnary, target: ExprTarget) -> Result<(), ExprFail> {
    match (target, unary.op) {
      (ExprTarget::Int { .. }, UnaryOp::Neg | UnaryOp::Not)
      | (ExprTarget::Float { .. }, UnaryOp::Neg)
      | (ExprTarget::Bool, UnaryOp::Not) => Ok(()),
      (ExprTarget::Float { single }, UnaryOp::Not) => Err(ExprFail::DisallowedOp {
        operator: unary.operator,
        target: DisallowedTarget::Float { single },
        op_str: "!",
      }),
      (ExprTarget::Bool, UnaryOp::Neg) => Err(ExprFail::DisallowedOp {
        operator: unary.operator,
        target: DisallowedTarget::Bool,
        op_str: "-",
      }),
    }
  }

  /// Validates that `binary` is permitted on `target`.
  fn check_binary_allowed(&self, binary: RawBinary, target: ExprTarget) -> Result<(), ExprFail> {
    match (target, binary.op) {
      (ExprTarget::Int { .. }, _)
      | (
        ExprTarget::Float { .. },
        BinaryOp::Mul | BinaryOp::Div | BinaryOp::Rem | BinaryOp::Add | BinaryOp::Sub,
      ) => Ok(()),
      (ExprTarget::Float { single }, op) => Err(ExprFail::DisallowedOp {
        operator: binary.operator,
        target: DisallowedTarget::Float { single },
        op_str: binary_op_str(op),
      }),
      (ExprTarget::Bool, op) => Err(ExprFail::DisallowedOp {
        operator: binary.operator,
        target: DisallowedTarget::Bool,
        op_str: binary_op_str(op),
      }),
    }
  }

  /// Evaluates a single leaf operand (`Int`, `Float`, `Boolean`, `Path`, etc.) inside an expression.
  #[allow(
    clippy::too_many_arguments,
    reason = "operand evaluation needs node, raw, tree, target, expected operand type, position flag, switch, and judge flag"
  )]
  fn eval_leaf_operand(
    &mut self,
    node: u32,
    raw: RawNode,
    tree: RawTree,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    role: PositionRole,
    arithmetic: IntegerArithmetic,
    judge: bool,
  ) -> Result<(EvalVal, CachedNode), ExprFail> {
    let source = tree.source;
    if matches!(raw.kind, RawKind::Refused) {
      return Err(ExprFail::Silent);
    }
    if let RawKind::Path(row) = raw.kind {
      return self.eval_path_operand(node, row, tree, target, operand_ty, role, arithmetic, judge);
    }
    match (target, raw.kind) {
      (
        ExprTarget::Int {
          signed,
          width,
          non_zero: _,
        },
        RawKind::Int(IntSpelling { radix, suffix_len }),
      ) => {
        if suffix_len > 0
          && self.int_suffix(node, source, suffix_len) != Some(IntPrimitive::new(signed, width))
        {
          return Err(ExprFail::InvalidOperand {
            operand: node,
            reason: InvalidOperandReason::WrongKind {
              expected_ty: operand_ty,
            },
          });
        }
        let scanned = self
          .scanned(node, source, radix)
          .ok_or(ExprFail::InvalidOperand {
            operand: node,
            reason: InvalidOperandReason::WrongKind {
              expected_ty: operand_ty,
            },
          })?;
        // Unsuffixed shift-amount literals defer range checking to the enclosing shift so negative
        // or huge amounts report `shift-out-of-range` at the shift operator (§5.3, DC18).
        if role == PositionRole::ShiftAmount && suffix_len == 0 {
          if scanned.significant > number::max_digits(radix, 32) {
            return Ok((EvalVal::OutOfRangeShift(node), CachedNode::default()));
          }
          let Some(converted) = self.converted(node, source, radix, scanned) else {
            return Err(ExprFail::ValueLimit {
              node,
              digits: scanned.significant,
            });
          };
          let fits = number::fits(scanned.negative, converted.bits, converted.power, false, 32);
          let val = BigInt::from_le_bytes(scanned.negative, self.magnitude(converted));
          let cached_val = if judge || !fits {
            CachedVal::IntRow(0)
          } else {
            CachedVal::IntRow(self.int_row(node, tree, scanned.negative, converted))
          };
          return Ok((
            EvalVal::Int(val),
            CachedNode {
              ty: operand_ty,
              val: cached_val,
              out_of_range: false,
              const_def: None,
            },
          ));
        }
        // A literal must fit `P` when `EveryStep`/`Rust` is active, when it stands as the outer
        // position root, or when it carries an explicit type suffix (§4.1).
        let check_range = role == PositionRole::Root
          || arithmetic != IntegerArithmetic::FinalValue
          || suffix_len > 0;
        let range = Range {
          signed,
          width,
          non_zero: false,
        };
        if check_range && scanned.significant > number::max_digits(radix, width) {
          return Err(ExprFail::LiteralOverflow {
            node,
            why: LiteralOverflowWhy::IntRange(range),
          });
        }
        let Some(converted) = self.converted(node, source, radix, scanned) else {
          return Err(ExprFail::ValueLimit {
            node,
            digits: scanned.significant,
          });
        };
        let fits = number::fits(
          scanned.negative,
          converted.bits,
          converted.power,
          signed,
          width,
        );
        if check_range && !fits {
          return Err(ExprFail::LiteralOverflow {
            node,
            why: LiteralOverflowWhy::IntRange(range),
          });
        }
        let val = BigInt::from_le_bytes(scanned.negative, self.magnitude(converted));
        let cached_val = if judge {
          CachedVal::IntRow(0)
        } else {
          CachedVal::IntRow(self.int_row(node, tree, scanned.negative, converted))
        };
        Ok((
          EvalVal::Int(val),
          CachedNode {
            ty: operand_ty,
            val: cached_val,
            out_of_range: role == PositionRole::Inner && !fits,
            const_def: None,
          },
        ))
      }
      (ExprTarget::Float { single }, RawKind::Float(FloatSpelling { suffix, .. })) => {
        if let Some(suffix) = suffix {
          let expected = if single {
            FloatSuffixKind::F32
          } else {
            FloatSuffixKind::F64
          };
          if suffix != expected {
            return Err(ExprFail::InvalidOperand {
              operand: node,
              reason: InvalidOperandReason::WrongKind {
                expected_ty: operand_ty,
              },
            });
          }
        }
        self.eval_float_literal_operand(node, tree, single, operand_ty, judge)
      }
      (ExprTarget::Float { single }, RawKind::Int(IntSpelling { suffix_len, .. })) => {
        if !self.types.options().integer_operands_in_floats() {
          return Err(ExprFail::InvalidOperand {
            operand: node,
            reason: InvalidOperandReason::IntInFloat {
              single,
              const_def: None,
            },
          });
        }
        if suffix_len > 0 {
          return Err(ExprFail::InvalidOperand {
            operand: node,
            reason: InvalidOperandReason::WrongKind {
              expected_ty: operand_ty,
            },
          });
        }
        self.eval_float_literal_operand(node, tree, single, operand_ty, judge)
      }
      (ExprTarget::Bool, RawKind::Boolean(flag)) => Ok((
        EvalVal::Bool(flag),
        CachedNode {
          ty: operand_ty,
          val: CachedVal::Bool(flag),
          out_of_range: false,
          const_def: None,
        },
      )),
      _ => Err(ExprFail::InvalidOperand {
        operand: node,
        reason: InvalidOperandReason::WrongKind {
          expected_ty: operand_ty,
        },
      }),
    }
  }

  /// Evaluates a float (or allowed unsuffixed integer) literal operand inside a float expression.
  fn eval_float_literal_operand(
    &mut self,
    node: u32,
    tree: RawTree,
    single: bool,
    operand_ty: Option<TyId>,
    judge: bool,
  ) -> Result<(EvalVal, CachedNode), ExprFail> {
    let read = self
      .float_read(node, tree.source)
      .ok_or(ExprFail::InvalidOperand {
        operand: node,
        reason: InvalidOperandReason::WrongKind {
          expected_ty: operand_ty,
        },
      })?;
    let value = if single {
      let narrow = read.single.ok_or(ExprFail::LiteralOverflow {
        node,
        why: LiteralOverflowWhy::FloatSingle,
      })?;
      f64::from(narrow)
    } else {
      read.value.ok_or(ExprFail::LiteralOverflow {
        node,
        why: LiteralOverflowWhy::FloatInfinite,
      })?
    };
    let cached_val = if judge {
      CachedVal::FloatRow(0)
    } else {
      CachedVal::FloatRow(self.float_row(node, tree, value, single))
    };
    Ok((
      EvalVal::Float(value),
      CachedNode {
        ty: operand_ty,
        val: cached_val,
        out_of_range: false,
        const_def: None,
      },
    ))
  }

  /// Evaluates a path operand (constant reference or invalid path) inside an expression.
  #[allow(
    clippy::too_many_arguments,
    reason = "path operand evaluation mirrors eval_leaf_operand plus the path row"
  )]
  fn eval_path_operand(
    &mut self,
    node: u32,
    row: u32,
    tree: RawTree,
    target: ExprTarget,
    operand_ty: Option<TyId>,
    role: PositionRole,
    arithmetic: IntegerArithmetic,
    judge: bool,
  ) -> Result<(EvalVal, CachedNode), ExprFail> {
    if self.unknown_root(node) {
      return Err(ExprFail::Silent);
    }
    match self.lookup_constant(row, tree) {
      ConstantLookup::Found(const_def) => {
        let val_idx = {
          let Some(constants) = self.constants.as_ref() else {
            return Err(ExprFail::Silent);
          };
          let Some(idx) = constants.index_of(const_def) else {
            return Err(ExprFail::Silent);
          };
          match constants.entries[idx].state {
            ConstState::Ready(v) => v,
            ConstState::Pending | ConstState::Cyclic | ConstState::LimitExceeded => {
              return Err(ExprFail::Silent);
            }
          }
        };
        let cval_kind =
          self.constants.as_ref().expect("constants initialized").vals[val_idx as usize].kind;
        if matches!(cval_kind, ConstValKind::Unresolved) {
          return Err(ExprFail::Silent);
        }
        match (target, cval_kind) {
          (
            ExprTarget::Int { signed, width, .. },
            ConstValKind::Int {
              row: int_row,
              negative,
              bits,
              power,
            },
          ) => {
            let fits = number::fits(negative, bits, power, signed, width);
            let check_range = match role {
              PositionRole::Root => true,
              PositionRole::ShiftAmount => false,
              PositionRole::Inner => arithmetic != IntegerArithmetic::FinalValue,
            };
            if check_range && !fits {
              return Err(ExprFail::ConstOperand {
                node,
                const_def,
                mismatch: ConstOperandMismatch::IntRange(Range {
                  signed,
                  width,
                  non_zero: false,
                }),
              });
            }
            let val = match self.builder.int_row(int_row) {
              Some((neg, mag, _)) => BigInt::from_le_bytes(neg, mag),
              None => return Err(ExprFail::Silent),
            };
            Ok((
              EvalVal::Int(val),
              CachedNode {
                ty: operand_ty,
                val: CachedVal::IntRow(int_row),
                out_of_range: role == PositionRole::Inner && !fits,
                const_def: Some(const_def),
              },
            ))
          }
          (
            ExprTarget::Float { single },
            ConstValKind::Float {
              row: float_row,
              value,
              single: c_single,
            },
          ) => {
            if !single || c_single {
              return Ok((
                EvalVal::Float(value),
                CachedNode {
                  ty: operand_ty,
                  val: CachedVal::FloatRow(float_row),
                  out_of_range: false,
                  const_def: Some(const_def),
                },
              ));
            }
            let narrow = value as f32;
            if !narrow.is_finite() {
              return Err(ExprFail::ConstOperand {
                node,
                const_def,
                mismatch: ConstOperandMismatch::FloatSingle,
              });
            }
            if f64::from(narrow) == value {
              return Ok((
                EvalVal::Float(value),
                CachedNode {
                  ty: operand_ty,
                  val: CachedVal::FloatRow(float_row),
                  out_of_range: false,
                  const_def: Some(const_def),
                },
              ));
            }
            if self.types.options().rounded_float_constants() {
              let rounded = f64::from(narrow);
              let out_row = if judge {
                0
              } else {
                let text = self
                  .builder
                  .float_row(float_row)
                  .map(|(_, text)| text)
                  .ok_or(ExprFail::Silent)?;
                self.cached_const_float_row(FloatRowSrc::FloatRow(float_row), true, rounded, text)
              };
              return Ok((
                EvalVal::Float(rounded),
                CachedNode {
                  ty: operand_ty,
                  val: CachedVal::FloatRow(out_row),
                  out_of_range: false,
                  const_def: Some(const_def),
                },
              ));
            }
            Err(ExprFail::ConstOperand {
              node,
              const_def,
              mismatch: ConstOperandMismatch::InexactFloat { value },
            })
          }
          (
            ExprTarget::Float { single },
            ConstValKind::Int {
              row: int_row,
              negative,
              ..
            },
          ) => {
            if !self.types.options().integer_operands_in_floats() {
              return Err(ExprFail::InvalidOperand {
                operand: node,
                reason: InvalidOperandReason::IntInFloat {
                  single,
                  const_def: Some(const_def),
                },
              });
            }
            // Ruling 2 (2M4): integer constants at float types stay exact even under
            // `Options::rounded_float_constants`.
            let (exact, text) = {
              let Some((_, mag, text)) = self.builder.int_row(int_row) else {
                return Err(ExprFail::Silent);
              };
              (number::exact_int_float(negative, mag, single), text)
            };
            match exact {
              ExactFloat::Exact(value) => {
                let out_row = if judge {
                  0
                } else {
                  self.cached_const_float_row(FloatRowSrc::IntRow(int_row), single, value, text)
                };
                Ok((
                  EvalVal::Float(value),
                  CachedNode {
                    ty: operand_ty,
                    val: CachedVal::FloatRow(out_row),
                    out_of_range: false,
                    const_def: Some(const_def),
                  },
                ))
              }
              ExactFloat::Inexact => Err(ExprFail::ConstOperand {
                node,
                const_def,
                mismatch: ConstOperandMismatch::InexactInt { int_row, single },
              }),
              ExactFloat::OutOfRange => Err(ExprFail::ConstOperand {
                node,
                const_def,
                mismatch: if single {
                  ConstOperandMismatch::FloatSingle
                } else {
                  ConstOperandMismatch::FloatInfinite
                },
              }),
            }
          }
          (ExprTarget::Bool, ConstValKind::Bool(flag)) => Ok((
            EvalVal::Bool(flag),
            CachedNode {
              ty: operand_ty,
              val: CachedVal::Bool(flag),
              out_of_range: false,
              const_def: Some(const_def),
            },
          )),
          _ => Err(ExprFail::InvalidOperand {
            operand: node,
            reason: InvalidOperandReason::ConstWrongKind {
              const_def,
              expected_ty: operand_ty,
            },
          }),
        }
      }
      ConstantLookup::Ambiguous(ambig) => {
        self.report_ambiguous_constant_once(row, ambig);
        Err(ExprFail::Silent)
      }
      ConstantLookup::NotConstant => {
        if let Some(Ok(None)) = self.check_non_constant_qualified_path(row, tree) {
          return Err(ExprFail::Silent);
        }
        Err(ExprFail::InvalidOperand {
          operand: node,
          reason: InvalidOperandReason::WrongKind {
            expected_ty: operand_ty,
          },
        })
      }
    }
  }

  /// Materializes one computed operator node's value into `model.ints` / `model.floats`.
  fn materialize_computed(
    &mut self,
    node: u32,
    tree: RawTree,
    val: &EvalVal,
    ty: Option<TyId>,
    out_of_range: bool,
  ) -> CachedNode {
    let cached_val = match val {
      EvalVal::Int(int) => {
        let text = self.text(node, tree);
        let mut buf = self
          .exprs
          .as_mut()
          .map(|e| core::mem::take(&mut e.le_buf))
          .unwrap_or_default();
        int.write_le_bytes(&mut buf);
        let row = self.builder.push_int(int.is_negative(), &buf, text);
        self.exprs_mut().le_buf = buf;
        CachedVal::IntRow(row)
      }
      EvalVal::Float(v) => {
        let text = self.text(node, tree);
        let row = self.builder.push_float(*v, text);
        CachedVal::FloatRow(row)
      }
      EvalVal::Bool(flag) => CachedVal::Bool(*flag),
      EvalVal::OutOfRangeShift(_) => CachedVal::Bool(false),
    };
    CachedNode {
      ty,
      val: cached_val,
      out_of_range,
      const_def: None,
    }
  }

  /// Emits all `ValueRow`s for a cached expression rooted at `root_node..after` into `self.builder`
  /// in one flat pre-order pass (zero recursion, 2S4).
  ///
  /// The root row `root_id` has already been pushed by `make()`. Every node `root_node + offset`
  /// receives `ValueId::new(root_id.get() + offset)` directly because `lower.rs` emits every
  /// expression subtree in strict pre-order with no gaps.
  #[allow(
    clippy::too_many_arguments,
    reason = "row emission needs root id, raw range, tree, expected type, mode, cached pool range, and typed flag"
  )]
  fn write_expr_rows(
    &mut self,
    root_id: ValueId,
    root_node: u32,
    after: u32,
    tree: RawTree,
    root_ty: Option<TyId>,
    mode: Mode,
    nodes_range: PoolRange,
    has_typed: bool,
  ) {
    let count = after.saturating_sub(root_node);
    let source = tree.source;
    let written = mode.written();
    let base_id = root_id.get();

    if !has_typed {
      // Fast path: 1-to-1 contiguous pre-order mapping with zero heap allocations.
      for offset in 1..count {
        let node = root_node.saturating_add(offset);
        let span = self
          .raw
          .nodes
          .get(node as usize)
          .map_or(SimpleSpan::new(0, 0), |n| n.span);
        let pushed = self
          .builder
          .push_value(Location::new(source, span), written);
        debug_assert_eq!(
          pushed.get(),
          base_id.saturating_add(offset),
          "expression operand rows are appended contiguously after the root row"
        );
        if !written {
          self.copied = self.copied.saturating_add(1);
        }
      }

      for offset in 0..count {
        let node = root_node.saturating_add(offset);
        let val_id = ValueId::new(base_id.saturating_add(offset));
        let cached = self
          .exprs
          .as_ref()
          .and_then(|e| {
            e.nodes
              .get((nodes_range.start.saturating_add(offset)) as usize)
              .copied()
          })
          .unwrap_or_default();
        let ty = if offset == 0 { root_ty } else { cached.ty };
        if let Some(ty) = ty {
          self.builder.set_value_ty(val_id, ty);
        }
        match cached.val {
          CachedVal::IntRow(row) => self.builder.give_int(val_id, row),
          CachedVal::FloatRow(row) => self.builder.give_float(val_id, row),
          CachedVal::Bool(flag) => self.builder.set_bool(val_id, flag),
        }
        if cached.out_of_range {
          self.builder.set_value_out_of_range(val_id);
        }
        let raw_kind = self.kind(node);
        self.path(val_id, raw_kind);
        if let Some(const_def) = cached.const_def {
          self
            .builder
            .set_value_expr(val_id, Expr::Constant(ConstantUse::new(const_def)));
        } else {
          match raw_kind {
            RawKind::Unary(u_idx) => {
              if let Some(unary) = self.raw.unaries.get(u_idx as usize).copied() {
                let operand = ValueId::new(base_id.saturating_add(offset).saturating_add(1));
                self.builder.set_value_expr(
                  val_id,
                  Expr::Unary(UnaryExpr::new(
                    unary.op,
                    Location::new(source, unary.operator),
                    operand,
                  )),
                );
              }
            }
            RawKind::Binary(b_idx) => {
              if let Some(binary) = self.raw.binaries.get(b_idx as usize).copied() {
                let left_node = node.saturating_add(1);
                let right_node = self
                  .raw
                  .nodes
                  .get(left_node as usize)
                  .map_or(after, |n| n.after);
                let left =
                  ValueId::new(base_id.saturating_add(left_node.saturating_sub(root_node)));
                let right =
                  ValueId::new(base_id.saturating_add(right_node.saturating_sub(root_node)));
                self.builder.set_value_expr(
                  val_id,
                  Expr::Binary(BinaryExpr::new(
                    binary.op,
                    Location::new(source, binary.operator),
                    left,
                    right,
                  )),
                );
              }
            }
            _ => {}
          }
        }
      }
      return;
    }

    // Typed-operand path: `RawKind::Typed` wrappers emit no `ValueRow` of their own and attach
    // their outermost `TypeExprId` onto the wrapped operand's row in ascending pre-order.
    let count_usize = count as usize;
    let mut node_to_val: Vec<ValueId> = vec![root_id; count_usize];
    let mut pending_rt: Vec<Option<u32>> = vec![None; count_usize];
    let mut nested_rts: Vec<u32> = Vec::new();
    let mut outer_typed: Option<(u32, SimpleSpan)> = None;

    for offset in 1..count {
      let node = root_node.saturating_add(offset);
      let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
        continue;
      };
      if let RawKind::Typed(rt) = raw.kind {
        if outer_typed.is_none() {
          outer_typed = Some((rt, raw.span));
        } else if written {
          nested_rts.push(rt);
        }
        continue;
      }
      let span = outer_typed.map_or(raw.span, |(_, outer_span)| outer_span);
      let pushed = self
        .builder
        .push_value(Location::new(source, span), written);
      node_to_val[offset as usize] = pushed;
      if let Some((rt, _)) = outer_typed.take() {
        pending_rt[offset as usize] = Some(rt);
      }
      if !written {
        self.copied = self.copied.saturating_add(1);
      }
    }

    // Backward pass: each `RawKind::Typed` wrapper points to its inner non-`Typed` row's `ValueId`.
    for offset in (0..count_usize).rev() {
      let node = root_node.saturating_add(dense(offset));
      if matches!(self.kind(node), RawKind::Typed(_)) && offset + 1 < count_usize {
        node_to_val[offset] = node_to_val[offset + 1];
      }
    }

    // Pass 2: populate rows and materialize outermost `Value::typed()` in ascending `ValueId` order.
    for offset in 0..count {
      let node = root_node.saturating_add(offset);
      let raw_kind = self.kind(node);
      if matches!(raw_kind, RawKind::Typed(_)) {
        continue;
      }
      let val_id = node_to_val[offset as usize];
      if written
        && let Some(rt) = pending_rt[offset as usize]
        && let Some((te, _)) = self.materialize_raw_type(rt, tree, None)
      {
        self.builder.set_value_typed(val_id, te);
      }
      let cached = self
        .exprs
        .as_ref()
        .and_then(|e| {
          e.nodes
            .get((nodes_range.start.saturating_add(offset)) as usize)
            .copied()
        })
        .unwrap_or_default();
      let ty = if offset == 0 { root_ty } else { cached.ty };
      if let Some(ty) = ty {
        self.builder.set_value_ty(val_id, ty);
      }
      match cached.val {
        CachedVal::IntRow(row) => self.builder.give_int(val_id, row),
        CachedVal::FloatRow(row) => self.builder.give_float(val_id, row),
        CachedVal::Bool(flag) => self.builder.set_bool(val_id, flag),
      }
      if cached.out_of_range {
        self.builder.set_value_out_of_range(val_id);
      }
      self.path(val_id, raw_kind);
      if let Some(const_def) = cached.const_def {
        self
          .builder
          .set_value_expr(val_id, Expr::Constant(ConstantUse::new(const_def)));
      } else {
        match raw_kind {
          RawKind::Unary(u_idx) => {
            if let Some(unary) = self.raw.unaries.get(u_idx as usize).copied() {
              let operand = node_to_val[(offset.saturating_add(1)) as usize];
              self.builder.set_value_expr(
                val_id,
                Expr::Unary(UnaryExpr::new(
                  unary.op,
                  Location::new(source, unary.operator),
                  operand,
                )),
              );
            }
          }
          RawKind::Binary(b_idx) => {
            if let Some(binary) = self.raw.binaries.get(b_idx as usize).copied() {
              let left_node = node.saturating_add(1);
              let right_node = self
                .raw
                .nodes
                .get(left_node as usize)
                .map_or(after, |n| n.after);
              let left = node_to_val[left_node.saturating_sub(root_node) as usize];
              let right = node_to_val[right_node.saturating_sub(root_node) as usize];
              self.builder.set_value_expr(
                val_id,
                Expr::Binary(BinaryExpr::new(
                  binary.op,
                  Location::new(source, binary.operator),
                  left,
                  right,
                )),
              );
            }
          }
          _ => {}
        }
      }
    }
    for rt in nested_rts {
      let _ = self.judge_raw_type_unretained(rt, tree, None);
    }
  }

  /// Reports the stored failure at `fail_idx` (when `mode` is `Mode::Written`).
  pub(super) fn report_expr_fail(
    &mut self,
    fail_idx: u32,
    tree: RawTree,
    ty: Option<TyId>,
    mode: Mode,
  ) {
    let Some(fail) = self
      .exprs
      .as_ref()
      .and_then(|e| e.fails.get(fail_idx as usize))
      .cloned()
    else {
      return;
    };
    self.report_expr_fail_val(&fail, tree, ty, mode);
  }

  /// Reports `fail` for an expression in `tree` expected at `ty` (when `mode` is `Mode::Written`).
  fn report_expr_fail_val(&mut self, fail: &ExprFail, tree: RawTree, ty: Option<TyId>, mode: Mode) {
    let Mode::Written(site) = mode else {
      return;
    };
    let source = tree.source;
    match fail {
      ExprFail::Silent | ExprFail::OpenTyped => {}
      ExprFail::UnresolvedTyped { raw_type } => {
        self.report_raw_type_errors(*raw_type, tree);
      }
      ExprFail::TypedStop { node, stop } => {
        if let Some(raw) = self.raw.nodes.get(*node as usize).copied() {
          let at = Location::new(source, raw.span);
          let message = self.stopped(*stop, "this typed operand takes");
          self.limit(at, *stop, message);
        }
      }
      ExprFail::ExprLimit { operator } => {
        let at = Location::new(source, *operator);
        let max = self.expr_steps.max();
        let message = Message {
          text: format!(
            "evaluating this expression passes `Limits::max_expression_steps`, {max}, the steps \
             evaluating constant expressions may take"
          ),
          help: Cow::Borrowed(
            "raise the limit with `Limits::with_max_expression_steps`, or simplify the expression",
          ),
        };
        self.report_limit(at, Spent::ExpressionSteps, message);
      }
      ExprFail::ValueLimit { node, digits } => {
        let Some(raw) = self.raw.nodes.get(*node as usize).copied() else {
          return;
        };
        let at = Location::new(source, raw.span);
        let cost = number::decimal_cost(*digits);
        let max = self.values.max();
        let message = Message {
          text: format!(
            "converting this decimal integer of {digits} digits takes {cost} steps, more than is \
             left of `Limits::max_value_steps`, {max}, the steps the analysis may take to complete \
             values"
          ),
          help: Cow::Borrowed(
            "raise the limit with `Limits::with_max_value_steps`, or write the integer in \
             hexadecimal, which costs nothing to convert",
          ),
        };
        self.report_limit(at, Spent::ValueSteps, message);
      }
      ExprFail::DisallowedOp {
        operator,
        target,
        op_str,
      } => {
        let kind = DiagnosticKind::InvalidOperand;
        let at = Location::new(source, *operator);
        let (message, help): (String, Option<&'static str>) = match *target {
          DisallowedTarget::Float { single } => {
            let name = if single { "f32" } else { "f64" };
            (
              format!("the operator `{op_str}` cannot be applied where `{name}` is expected"),
              Some("floating-point expressions support `+`, `-`, `*`, `/`, `%`, and prefix `-`"),
            )
          }
          DisallowedTarget::Bool => (
            format!("the operator `{op_str}` cannot be applied where `bool` is expected"),
            Some("boolean expressions support prefix `!` alone"),
          ),
          DisallowedTarget::Other(other_ty) => {
            let expected = self.expected_name(other_ty.or(ty));
            (
              format!("the operator `{op_str}` cannot be applied where `{expected}` is expected"),
              Some(
                "operators may stand only where an integer, `NonZero`, `f32`, `f64`, or `bool` is \
                 expected",
              ),
            )
          }
        };
        let mut report = Diagnostic::builder(kind.code(), at)
          .severity(kind.severity())
          .message(message)
          .primary_label(kind.title());
        if let Some(help) = help {
          report = report.help(help);
        }
        self.reporter.report(report.build());
      }
      ExprFail::InvalidOperand { operand, reason } => {
        let Some(raw) = self.raw.nodes.get(*operand as usize).copied() else {
          return;
        };
        if self.reported_by_lowering(*operand) {
          return;
        }
        let kind = DiagnosticKind::InvalidOperand;
        let at = Location::new(source, raw.span);
        let literal = Excerpt(self.raw.text(source, raw.span));
        let mut label_const: Option<DefId> = None;
        let (message, help): (String, Option<String>) = match *reason {
          InvalidOperandReason::IntInFloat { single, const_def } => {
            label_const = const_def;
            let float_name = if single { "f32" } else { "f64" };
            let help = if const_def.is_some() {
              format!(
                "use a `{float_name}` constant or float literal, or enable \
                 `Options::integer_operands_in_floats`"
              )
            } else {
              let example = if single {
                "`2.0` or `2f32`"
              } else {
                "`2.0` or `2f64`"
              };
              format!(
                "integers and floats are not mixed in expressions; write a float literal such as \
                 {example}, or enable `Options::integer_operands_in_floats`"
              )
            };
            (
              format!(
                "the integer operand `{literal}` cannot be used where `{float_name}` is computed"
              ),
              Some(help),
            )
          }
          InvalidOperandReason::ConstWrongKind {
            const_def,
            expected_ty,
          } => {
            label_const = Some(const_def);
            let expected = self.expected_name(expected_ty.or(ty));
            (
              format!("the constant `{literal}` is not a valid operand of type `{expected}`"),
              None,
            )
          }
          InvalidOperandReason::TypedMismatch {
            actual_ty,
            expected_ty,
          } => {
            let actual = self.expected_name(Some(actual_ty));
            let expected = self.expected_name(expected_ty.or(ty));
            (
              format!("operand typed `{actual}` does not match expected operand type `{expected}`"),
              Some(String::from(
                "a typed form is an ascription, never a conversion",
              )),
            )
          }
          InvalidOperandReason::WrongKind { expected_ty } => {
            let expected_ty = expected_ty.or(ty);
            let expected = self.expected_name(expected_ty);
            if let Some(actual) = self.literal_suffix(*operand, source) {
              (
                format!("`{literal}` is not a valid operand of type `{expected}`"),
                Some(self.suffix_mismatch_help(
                  literal,
                  actual,
                  expected_ty,
                  MismatchContext::Value,
                )),
              )
            } else {
              let help = if let RawKind::Path(row) = raw.kind
                && self.constants.is_some()
                && let Some(path) = self.raw.paths.get(row as usize).copied()
                && matches!(path.root, Root::Relative)
                && self.raw.path_segments(path).len() == 1
              {
                self
                  .scopes
                  .nearest_constant(&*self.builder, tree.module, self.raw.text(source, raw.span))
                  .map(|spelled: &[u8]| {
                    format!("did you mean the constant `{}`?", Excerpt(spelled))
                  })
              } else {
                None
              };
              (
                format!("`{literal}` is not a valid operand of type `{expected}`"),
                help,
              )
            }
          }
        };
        let mut report = Diagnostic::builder(kind.code(), at)
          .severity(kind.severity())
          .message(message)
          .primary_label(kind.title());
        if let Some(const_def) = label_const {
          let const_loc = self.builder.def_location(const_def);
          if !const_loc.is_entire() {
            report = report.label(const_loc, "constant defined here");
          }
        }
        if let Some(help) = help {
          report = report.help(help);
        }
        self.reporter.report(report.build());
      }
      ExprFail::LiteralOverflow { node, why } => {
        let Some(raw) = self.raw.nodes.get(*node as usize).copied() else {
          return;
        };
        let at = Location::new(source, raw.span);
        let literal = Excerpt(self.raw.text(source, raw.span));
        let width_code = Coded::Kind(DiagnosticKind::WidthOverflow);
        let (coded, message, help): (Coded, String, Option<String>) = match *why {
          LiteralOverflowWhy::IntRange(range) => {
            let name = spelled(Primitive::Int(IntPrimitive::new(range.signed, range.width)));
            let coded = if !raw.kind.is_suffixed() && range.signed && range.width == 32 {
              Coded::Site
            } else {
              width_code
            };
            (
              coded,
              format!("`{literal}` is out of the range of `{name}`"),
              Some(range_help(range)),
            )
          }
          LiteralOverflowWhy::FloatSingle => (
            width_code,
            format!("`{literal}` is out of the range of `f32`, a 32-bit float"),
            Some(String::from(
              "a 32-bit float holds the values below 2^128 - 2^103 in magnitude; one of that \
               magnitude or more rounds to infinity",
            )),
          ),
          LiteralOverflowWhy::FloatInfinite => {
            if raw.kind.is_suffixed() {
              (
                width_code,
                format!("`{literal}` is out of the range of `f64`, a 64-bit float"),
                Some(String::from(
                  "a 64-bit float holds the values below 2^1024 - 2^970 in magnitude; one of that \
                   magnitude or more rounds to infinity",
                )),
              )
            } else {
              (
                Coded::Site,
                format!("`{literal}` is not finite as a 64-bit float"),
                None,
              )
            }
          }
        };
        let mut report = match coded {
          Coded::Kind(kind) => Diagnostic::builder(kind.code(), at)
            .severity(kind.severity())
            .primary_label(kind.title()),
          Coded::Site => {
            let (code, label) = site.refusal();
            Diagnostic::builder(code, at).primary_label(label)
          }
          Coded::Schema(s) => Diagnostic::builder(s.code, at).primary_label(s.label),
        }
        .message(message);
        if let Some(help) = help {
          report = report.help(help);
        }
        self.reporter.report(report.build());
      }
      ExprFail::ConstOperand {
        node,
        const_def,
        mismatch,
      } => {
        let Some(raw) = self.raw.nodes.get(*node as usize).copied() else {
          return;
        };
        let at = Location::new(source, raw.span);
        let literal = Excerpt(self.raw.text(source, raw.span));
        let width_code = Coded::Kind(DiagnosticKind::WidthOverflow);
        let (coded, message, help): (Coded, String, Option<String>) = match *mismatch {
          ConstOperandMismatch::IntRange(range) => {
            let name = spelled(Primitive::Int(IntPrimitive::new(range.signed, range.width)));
            let coded = if range.signed && range.width == 32 {
              Coded::Site
            } else {
              width_code
            };
            (
              coded,
              format!("the value of `{literal}` is out of the range of `{name}`"),
              Some(range_help(range)),
            )
          }
          ConstOperandMismatch::FloatSingle => (
            width_code,
            format!("the value of `{literal}` is out of the range of `f32`, a 32-bit float"),
            Some(String::from(
              "a 32-bit float holds the values below 2^128 - 2^103 in magnitude; one of that \
               magnitude or more rounds to infinity",
            )),
          ),
          ConstOperandMismatch::FloatInfinite => (
            Coded::Site,
            format!("the value of `{literal}` is not finite as a 64-bit float"),
            None,
          ),
          ConstOperandMismatch::InexactInt { int_row, single } => {
            let exact = self
              .builder
              .int_row(int_row)
              .map_or("", |(_, _, text)| self.builder.kept_text(text));
            let float_kind = if single { "f32" } else { "f64" };
            (
              Coded::Site,
              format!(
                "the integer value of `{literal}` cannot be represented exactly as `{float_kind}`"
              ),
              Some(format!(
                "the exact integer value `{}` loses precision in `{float_kind}`",
                Excerpt(exact.as_bytes())
              )),
            )
          }
          ConstOperandMismatch::InexactFloat { value } => (
            Coded::Site,
            format!("the float value of `{literal}` cannot be represented exactly as `f32`"),
            Some(format!(
              "the exact value is `{value}`; enable `Options::rounded_float_constants` to round \
               float constants to `f32`"
            )),
          ),
        };
        let mut report = match coded {
          Coded::Kind(kind) => Diagnostic::builder(kind.code(), at)
            .severity(kind.severity())
            .primary_label(kind.title()),
          Coded::Site => {
            let (code, label) = site.refusal();
            Diagnostic::builder(code, at).primary_label(label)
          }
          Coded::Schema(s) => Diagnostic::builder(s.code, at).primary_label(s.label),
        }
        .message(message);
        let const_loc = self.builder.def_location(*const_def);
        if !const_loc.is_entire() {
          report = report.label(const_loc, "constant defined here");
        }
        if let Some(help) = help {
          report = report.help(help);
        }
        self.reporter.report(report.build());
      }
      ExprFail::DivisionByZero {
        operator,
        left,
        right,
      } => {
        let kind = DiagnosticKind::DivisionByZero;
        self.reporter.report(
          Diagnostic::builder(kind.code(), Location::new(source, *operator))
            .severity(kind.severity())
            .message("attempt to divide or take remainder by zero in a constant expression")
            .primary_label(kind.title())
            .label(Location::new(source, *left), "dividend")
            .label(Location::new(source, *right), "zero divisor")
            .build(),
        );
      }
      ExprFail::ShiftOutOfRange {
        operator,
        left,
        right,
        amount,
        width,
      } => {
        let kind = DiagnosticKind::ShiftOutOfRange;
        let help = if *width == 0 {
          String::from("a 0-bit integer type has no valid shift amount")
        } else {
          format!("the shift amount must be non-negative and less than the bit width ({width})")
        };
        self.reporter.report(
          Diagnostic::builder(kind.code(), Location::new(source, *operator))
            .severity(kind.severity())
            .message(format!(
              "shift amount `{amount}` is out of range for a {width}-bit integer"
            ))
            .primary_label(kind.title())
            .label(Location::new(source, *left), "shifted value")
            .label(Location::new(source, *right), "shift amount")
            .help(help)
            .build(),
        );
      }
      ExprFail::OpOverflow {
        operator,
        left,
        right,
        kind: overflow_kind,
      } => {
        let kind = DiagnosticKind::ArithmeticOverflow;
        let (message, help): (String, Option<String>) = match overflow_kind {
          OpOverflowKind::Int {
            signed,
            width,
            value_text,
          } => {
            let type_name = spelled(Primitive::Int(IntPrimitive::new(*signed, *width)));
            let range = bigint::format_range(*signed, *width);
            (
              format!(
                "arithmetic overflow: `{value_text}` is out of the range of `{type_name}` \
                 (`{range}`)"
              ),
              None,
            )
          }
          OpOverflowKind::UnsignedNot { width, value_text } => {
            let type_name = spelled(Primitive::Int(IntPrimitive::new(false, *width)));
            let range = bigint::format_range(false, *width);
            (
              format!(
                "bitwise complement operand `{value_text}` is out of the range of `{type_name}` \
                 (`{range}`)"
              ),
              None,
            )
          }
          OpOverflowKind::Shl { signed, width } => {
            let type_name = spelled(Primitive::Int(IntPrimitive::new(*signed, *width)));
            let range = bigint::format_range(*signed, *width);
            (
              format!("left shift overflows `{type_name}` (range `{range}`)"),
              Some(String::from(SHL_OVERFLOW_HELP)),
            )
          }
          OpOverflowKind::Float { single } => {
            let type_name = if *single { "f32" } else { "f64" };
            (
              format!("floating-point operation overflows `{type_name}` to infinity"),
              None,
            )
          }
        };
        let mut report = Diagnostic::builder(kind.code(), Location::new(source, *operator))
          .severity(kind.severity())
          .message(message)
          .primary_label(kind.title())
          .label(
            Location::new(source, *left),
            if right.is_some() {
              "left operand"
            } else {
              "operand"
            },
          );
        if let Some(right) = right {
          report = report.label(Location::new(source, *right), "right operand");
        }
        if let Some(help) = help {
          report = report.help(help);
        }
        self.reporter.report(report.build());
      }
      ExprFail::FinalOverflow {
        root,
        signed,
        width,
        value_text,
      } => {
        let kind = DiagnosticKind::ArithmeticOverflow;
        let type_name = spelled(Primitive::Int(IntPrimitive::new(*signed, *width)));
        let range = bigint::format_range(*signed, *width);
        self.reporter.report(
          Diagnostic::builder(kind.code(), Location::new(source, *root))
            .severity(kind.severity())
            .message(format!(
              "constant expression evaluates to `{value_text}`, which is out of the range of \
               `{type_name}` (`{range}`)"
            ))
            .primary_label(kind.title())
            .build(),
        );
      }
      ExprFail::NonZeroZero { root } => {
        let kind = DiagnosticKind::NonZeroZero;
        let expected = self.expected_name(ty);
        self.reporter.report(
          Diagnostic::builder(kind.code(), Location::new(source, *root))
            .severity(kind.severity())
            .message(format!(
              "constant expression evaluates to `0`, and `{expected}` is never zero"
            ))
            .primary_label(kind.title())
            .build(),
        );
      }
    }
  }

  /// Operator token span and display text for a `RawKind::Unary` or `RawKind::Binary` node.
  fn operator_span_and_str(
    &self,
    kind: RawKind,
    fallback: SimpleSpan,
  ) -> (SimpleSpan, &'static str) {
    match kind {
      RawKind::Unary(u) => self
        .raw
        .unaries
        .get(u as usize)
        .map_or((fallback, ""), |u| (u.operator, unary_op_str(u.op))),
      RawKind::Binary(b) => self
        .raw
        .binaries
        .get(b as usize)
        .map_or((fallback, ""), |b| (b.operator, binary_op_str(b.op))),
      _ => (fallback, ""),
    }
  }
}

/// Checks position-root range and non-zero constraints on `res` and returns whether `res` is an
/// out-of-range intermediate (`false` on position roots and under `EveryStep`/`Rust`).
fn check_position_root(
  res: &BigInt,
  root_span: SimpleSpan,
  signed: bool,
  width: u32,
  non_zero: bool,
  role: PositionRole,
  arithmetic: IntegerArithmetic,
) -> Result<bool, ExprFail> {
  match role {
    PositionRole::Root => {
      if !res.fits(signed, width) {
        return Err(ExprFail::FinalOverflow {
          root: root_span,
          signed,
          width,
          value_text: res.format_bounded(),
        });
      }
      if non_zero && res.is_zero() {
        return Err(ExprFail::NonZeroZero { root: root_span });
      }
      Ok(false)
    }
    PositionRole::ShiftAmount => Ok(false),
    PositionRole::Inner => {
      Ok(arithmetic == IntegerArithmetic::FinalValue && !res.fits(signed, width))
    }
  }
}

/// Canonical set/map [`Ident`] of a float value (`-0.0` normalized to `0.0`).
fn float_ident(value: f64, single: bool) -> Ident {
  if single {
    Ident::Float(u64::from(((value as f32) + 0.0).to_bits()))
  } else {
    Ident::Float((value + 0.0).to_bits())
  }
}

/// Canonical set/map [`Ident`] of a cached expression root.
fn root_ident(root: CachedRoot) -> Ident {
  match root {
    CachedRoot::Int { row, .. } => Ident::IntRow(row),
    CachedRoot::Float { value, single, .. } => float_ident(value, single),
    CachedRoot::Bool(flag) => Ident::Bool(flag),
  }
}

const fn unary_op_str(op: UnaryOp) -> &'static str {
  match op {
    UnaryOp::Neg => "-",
    UnaryOp::Not => "!",
  }
}

const fn binary_op_str(op: BinaryOp) -> &'static str {
  match op {
    BinaryOp::Mul => "*",
    BinaryOp::Div => "/",
    BinaryOp::Rem => "%",
    BinaryOp::Add => "+",
    BinaryOp::Sub => "-",
    BinaryOp::Shl => "<<",
    BinaryOp::Shr => ">>",
    BinaryOp::BitAnd => "&",
    BinaryOp::BitXor => "^",
    BinaryOp::BitOr => "|",
  }
}
