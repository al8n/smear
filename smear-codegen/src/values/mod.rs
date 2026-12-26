//! Lowering: the Rust expression of a schema's value at a Rust type, or why it has none.
//!
//! It is the one reader of a value at a type. One pass answers the expression, whether its own
//! tokens are `const`, and each generated `new` it calls;
//! [`Ctors`](crate::kinds::ctor::Ctors) says from those which `new` is `const` and which defaults
//! call themselves. The lowering reports nothing: a value with no expression is
//! [`Refused`], and the hook that asks for the default reports it.

use std::{
  borrow::Cow,
  collections::{BTreeMap, BTreeSet},
  rc::Rc,
};

use proc_macro2::Span;
use quote::ToTokens;
use smear_compiler::graphqlx::{
  Collection, Def, DefId, Diagnostic, LiteralKind, MemberId, Model, ObjectEntry, TyId, TyKind,
  TypeExprId, ValueId, ValueKind,
};
use smear_lexer::decode_string_value_to_string;
use syn::{
  AngleBracketedGenericArguments, Attribute, Block, Expr, ExprArray, ExprBlock, ExprCall,
  ExprMacro, ExprMethodCall, ExprPath, ExprTuple, GenericArgument, Ident, LitByteStr, Local,
  LocalInit, Macro, MacroDelimiter, Pat, PatIdent, Path, PathArguments, PathSegment, Stmt, Token,
  Type, parse_quote, punctuated::Punctuated,
};
use tokora::diagnostic::Location;
use vitrina_codegen::Family;

use crate::{
  DiagnosticKind, GenCx, RustType, Shape, TypeInfo,
  kinds::ctor::Start,
  names::methods,
  outline::Whose,
  rust_type::{Leaf, Lower, MapKind, SetKind},
  tree::Heap,
  types::{
    compact,
    route::{Route, RoutedPrim},
    size,
    views::record,
  },
};

pub(crate) mod number;
mod type_default;

use type_default::Leaned;
pub(crate) use type_default::{fixed_default, is_fixed, own_default, type_default, writes_default};

/// How many defaults that may leave something out in their turn one expression writes for what its
/// literals leave out: each may name the next twice, and the expression would double at each.
const MAX_LEFT: usize = 1024;

/// Maximum inline expression nesting depth before sub-expressions are hoisted into ordered `let`
/// bindings, keeping AST depth O(1) for `vitrina`, `syn`, `prettyplease`, and `Drop`.
const MAX_INLINE_DEPTH: usize = 16;

/// Maximum consecutive chained `.with_*` / `.maybe_with_*` calls on one receiver before hoisting
/// the receiver into a local `let` binding, keeping wide literals shallow and linear to construct.
const MAX_INLINE_CHAIN: usize = 16;

/// A value lowered at a type.
#[derive(Clone, Debug)]
pub(crate) struct Lowered {
  expr: Expr,
  /// Whether the expression's own tokens are `const`. The constructors it calls are not counted:
  /// [`Ctors::is_const_value`](crate::kinds::ctor::Ctors::is_const_value) counts them.
  own_const: bool,
  /// Each generated `new` it calls, in the order the lowering reaches them.
  calls: Vec<Call>,
}

impl Lowered {
  /// The expression.
  #[inline]
  pub(crate) const fn expr(&self) -> &Expr {
    &self.expr
  }

  /// Whether the expression's own tokens are `const`, the constructors it calls not counted.
  #[inline]
  pub(crate) const fn own_const(&self) -> bool {
    self.own_const
  }

  /// Each generated `new` it calls, in the order the lowering reaches them.
  #[inline]
  pub(crate) const fn calls(&self) -> &[Call] {
    self.calls.as_slice()
  }
}

/// A generated `new` that an expression calls, and the literal that calls it.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Call {
  pub(crate) callee: DefId,
  pub(crate) at: Location,
}

/// Why a value has no Rust expression. The lowering reports nothing: whoever asks for the expression
/// does, through [`GenCx::refuse`], so a default that no hook asks for is no error.
#[derive(Clone, Debug)]
pub(crate) enum Refused {
  /// `smear::codegen::unresolved`, at this value.
  Unresolved(Location),
  /// `smear::codegen::unlowered-value` at `second`, with a label on `first`, when an object
  /// literal of `def` sets `field` more than once. Kept without formatted text so shared constant
  /// references deduplicate before any diagnostic string is allocated.
  DuplicateField {
    def: DefId,
    field: MemberId,
    first: Location,
    second: Location,
  },
  /// This report.
  Report(Box<Diagnostic>),
  /// A name, a type or a method plan the expression needs is missing, which an earlier stage
  /// reported.
  Missing,
}

impl Refused {
  /// Refused with `diagnostic`.
  pub(crate) fn report(diagnostic: Diagnostic) -> Self {
    Self::Report(Box::new(diagnostic))
  }
}

/// The Rust expression of `value_id` at the type `at`, as the module `cx` emits names it, or why it
/// has none. No walk recurses, and the expression nests to a bounded depth.
pub(crate) fn lower(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  at: &RustType,
) -> Result<Lowered, Refused> {
  let recipe = Rc::clone(at.lower());
  lower_task(cx, Task::Lower { value_id, recipe })
}

/// Whether `kind` is `null`, either coerced (`ValueKind::Null`) or kept as written inside a
/// generic definition (`ValueKind::Literal(LiteralKind::Null)`).
fn is_null_value(kind: ValueKind<'_>) -> bool {
  matches!(kind, ValueKind::Null)
    || matches!(kind, ValueKind::Literal(lit) if lit.kind() == LiteralKind::Null)
}

/// `recipe` with each type parameter of `owner` replaced by its argument, and shared when it names
/// none.
pub(crate) fn substitute_lower(recipe: &Rc<Lower>, owner: DefId, args: &[Rc<Lower>]) -> Rc<Lower> {
  if args.is_empty() || !recipe.mentions_param() {
    return Rc::clone(recipe);
  }
  substitute_lower_inner(recipe, owner, args)
}

fn substitute_lower_inner(recipe: &Rc<Lower>, owner: DefId, args: &[Rc<Lower>]) -> Rc<Lower> {
  #[cfg(test)]
  crate::steps::tick();
  let inner = |recipe: &Rc<Lower>| substitute_lower_inner(recipe, owner, args);
  let leaf = match recipe.as_ref() {
    Lower::Option(value) => return Rc::new(Lower::Option(inner(value))),
    Lower::Presence(value) => return Rc::new(Lower::Presence(inner(value))),
    Lower::Box(value) => return Rc::new(Lower::Box(inner(value))),
    Lower::Vec(element) => return Rc::new(Lower::Vec(inner(element))),
    Lower::Leaf(leaf) => leaf,
  };
  Rc::new(Lower::Leaf(match leaf {
    Leaf::Param {
      def,
      index,
      non_null,
    } if *def == owner => {
      let Some(arg) = args.get(*index as usize) else {
        return Rc::clone(recipe);
      };
      if !*non_null {
        return Rc::clone(arg);
      }
      match arg.as_ref() {
        Lower::Option(value) | Lower::Presence(value) => return Rc::clone(value),
        Lower::Leaf(Leaf::Param { def, index, .. }) => Leaf::Param {
          def: *def,
          index: *index,
          non_null: true,
        },
        _ => return Rc::clone(arg),
      }
    }
    Leaf::Map { kind, key, value } => Leaf::Map {
      kind: *kind,
      key: inner(key),
      value: inner(value),
    },
    Leaf::Set { kind, member } => Leaf::Set {
      kind: *kind,
      member: inner(member),
    },
    Leaf::Generated { def, args } => Leaf::Generated {
      def: *def,
      args: args.iter().map(inner).collect(),
    },
    Leaf::ExternGeneric {
      def,
      route,
      collection,
      args,
    } => Leaf::ExternGeneric {
      def: *def,
      route: Rc::clone(route),
      collection: *collection,
      args: args.iter().map(inner).collect(),
    },
    _ => return Rc::clone(recipe),
  }))
}

/// Lowered intermediate expression with whether its own tokens are `const`, its AST nesting depth,
/// and its consecutive builder chain length.
struct ValueResult {
  expr: Expr,
  constant: bool,
  depth: usize,
  chain_len: usize,
}

impl ValueResult {
  fn new(expr: Expr, constant: bool, depth: usize) -> Self {
    Self {
      expr,
      constant,
      depth,
      chain_len: 0,
    }
  }
}

/// Accumulates shallow ordered `let __smear_vN = …;` bindings whenever a lowered expression would
/// otherwise grow deep or chain many builder calls.
struct HoistCtx {
  stmts: Vec<Stmt>,
  next_id: usize,
}

impl HoistCtx {
  fn new() -> Self {
    Self {
      stmts: Vec::new(),
      next_id: 0,
    }
  }

  /// Hoists `expr` into `let __smear_v{N} = <expr>;` and returns the local identifier expression.
  fn hoist(&mut self, expr: Expr) -> Expr {
    let ident = Ident::new(&format!("__smear_v{}", self.next_id), Span::call_site());
    self.next_id += 1;
    self.stmts.push(Stmt::Local(Local {
      attrs: Vec::new(),
      modifiers: Default::default(),
      let_token: Default::default(),
      pat: Pat::Ident(PatIdent {
        attrs: Vec::new(),
        by_ref: None,
        mutability: None,
        ident: ident.clone(),
        subpat: None,
      }),
      init: Some(LocalInit {
        eq_token: Default::default(),
        expr: Box::new(expr),
        diverge: None,
      }),
      semi_token: Default::default(),
    }));
    ident_expr(ident)
  }

  /// Finishes the lowered expression, wrapping in `{ let …; final_expr }` iff any binding was
  /// hoisted.
  fn finish(mut self, final_expr: Expr) -> Expr {
    if self.stmts.is_empty() {
      return final_expr;
    }
    self.stmts.push(Stmt::Expr(final_expr, None));
    Expr::Block(ExprBlock {
      attrs: Vec::new(),
      label: None,
      block: Block {
        brace_token: Default::default(),
        stmts: self.stmts,
      },
    })
  }
}

/// Hoists every outstanding earlier result on `results[flushed_len..]` in strict left-to-right
/// order before any later sub-expression is hoisted, in O(1) amortized time per result.
fn flush_results(hoist: &mut HoistCtx, results: &mut [ValueResult], flushed_len: &mut usize) {
  for res in &mut results[*flushed_len..] {
    if res.depth > 0 {
      let expr = core::mem::replace(&mut res.expr, option_none_expr());
      res.expr = hoist.hoist(expr);
      res.depth = 0;
      res.chain_len = 0;
    }
  }
  *flushed_len = results.len();
}

/// Bounds a single child expression to `< MAX_INLINE_DEPTH`, flushing any earlier outstanding
/// results before hoisting it so Rust's left-to-right evaluation order is preserved.
fn bound_single(
  hoist: &mut HoistCtx,
  results: &mut [ValueResult],
  flushed_len: &mut usize,
  mut child: ValueResult,
) -> ValueResult {
  if child.depth >= MAX_INLINE_DEPTH {
    flush_results(hoist, results, flushed_len);
    child.expr = hoist.hoist(child.expr);
    child.depth = 0;
    child.chain_len = 0;
  }
  child
}

/// Bounds every element of an ordered operand list (`new` args, `vec!`, map pairs, set elements)
/// to `< MAX_INLINE_DEPTH`, flushing any earlier outer results and earlier siblings before
/// hoisting a later operand, in O(n) time.
fn bound_ordered_slice(
  hoist: &mut HoistCtx,
  results: &mut [ValueResult],
  flushed_len: &mut usize,
  children: &mut [ValueResult],
) {
  let mut local_flushed = 0usize;
  for i in 0..children.len() {
    if children[i].depth >= MAX_INLINE_DEPTH {
      flush_results(hoist, results, flushed_len);
      for prev in &mut children[local_flushed..i] {
        if prev.depth > 0 {
          let expr = core::mem::replace(&mut prev.expr, option_none_expr());
          prev.expr = hoist.hoist(expr);
          prev.depth = 0;
          prev.chain_len = 0;
        }
      }
      let expr = core::mem::replace(&mut children[i].expr, option_none_expr());
      children[i].expr = hoist.hoist(expr);
      children[i].depth = 0;
      children[i].chain_len = 0;
      local_flushed = i + 1;
    }
  }
}

/// How a field spells its null.
#[derive(Clone, Copy)]
enum Null {
  /// `Option::None`.
  Option,
  /// `Presence::Null`.
  Presence,
}

/// One chained builder call on an input object constructor.
enum BuilderStep {
  /// `.maybe_with_<field>(<null>)`.
  MaybeWithNull {
    null: Null,
    method: Ident,
    is_const: bool,
    deprecated: bool,
  },
  /// `.with_<field>(<child>)`.
  WithVal {
    method: Ident,
    is_const: bool,
    deprecated: bool,
  },
}

/// One pending builder step and what lowers the value it sets, if it sets one.
struct BuilderOp {
  step: BuilderStep,
  child: Option<Task>,
}

/// Payload for `Task::CallNew` (boxed to keep `Task` compact on the work stack).
struct CallNewTask {
  struct_path: Path,
  rendered_args: Vec<Type>,
  param_count: usize,
}

/// Explicit work-stack item for iterative, constant-call-depth value lowering.
enum Task {
  Lower {
    value_id: ValueId,
    recipe: Rc<Lower>,
  },
  /// A default that the schema writes for what a literal leaves out: a field's or a type's.
  Left {
    value_id: ValueId,
    recipe: Rc<Lower>,
  },
  /// A type's own default, where a value is left out.
  Default(Leaned),
  WrapSome,
  /// `Presence::Value(<child>)`.
  WrapValue,
  WrapBox {
    box_path: Path,
  },
  /// Cursor over a non-empty list literal: lowers one element at a time using the shared
  /// `elem_recipe`, then assembles `vec![…]` once `next_idx == len`.
  VecNext {
    list_id: ValueId,
    vec_macro: Path,
    elem_recipe: Rc<Lower>,
    next_idx: usize,
    len: usize,
  },
  /// Cursor over a non-empty map literal: lowers one `(key, value)` pair at a time using shared
  /// recipes, then assembles `FromIterator::from_iter([…])` once `next_idx == len`.
  MapNext {
    map_id: ValueId,
    key_recipe: Rc<Lower>,
    val_recipe: Rc<Lower>,
    next_idx: usize,
    len: usize,
  },
  /// Cursor over a non-empty set literal: lowers one member at a time using the shared
  /// `member_recipe`, then assembles `FromIterator::from_iter([…])` once `next_idx == len`.
  SetNext {
    set_id: ValueId,
    member_recipe: Rc<Lower>,
    next_idx: usize,
    len: usize,
  },
  BuildOneOf {
    enum_path: Path,
    rendered_args: Vec<Type>,
    variant: Ident,
    deprecated: bool,
  },
  CallNew(Box<CallNewTask>),
  ApplyBuilder(BuilderStep),
}

/// Lowers what `root` asks iteratively using an explicit work stack.
fn lower_task(cx: &GenCx<'_, '_>, root: Task) -> Result<Lowered, Refused> {
  let mut work: Vec<Task> = vec![root];
  let mut results: Vec<ValueResult> = Vec::new();
  let mut flushed_len = 0usize;
  let mut hoist = HoistCtx::new();
  let mut calls: Vec<Call> = Vec::new();
  let mut left = 0usize;

  while let Some(task) = work.pop() {
    #[cfg(test)]
    crate::steps::tick();
    match task {
      Task::Lower { value_id, recipe } => {
        dispatch_lower(cx, value_id, recipe, &mut work, &mut results, &mut calls)?;
      }
      Task::Left { value_id, recipe } => {
        let value = cx.model().value(value_id);
        // One of these may leave something out in its turn.
        if matches!(
          value.kind(),
          ValueKind::Object(_)
            | ValueKind::Variant(_)
            | ValueKind::List(_)
            | ValueKind::Map(_)
            | ValueKind::Set(_)
        ) {
          left += 1;
          if left > MAX_LEFT {
            return Err(too_many_left(value.location()));
          }
        }
        dispatch_lower(cx, value_id, recipe, &mut work, &mut results, &mut calls)?;
      }
      Task::Default(leaned) => {
        type_default::dispatch(cx, leaned, &mut work, &mut results)?;
      }
      Task::WrapSome => {
        let raw = results.pop().expect("WrapSome child");
        flushed_len = flushed_len.min(results.len());
        let child = bound_single(&mut hoist, &mut results, &mut flushed_len, raw);
        let expr = expr_call(parse_quote!(::core::option::Option::Some), vec![child.expr]);
        results.push(ValueResult::new(expr, child.constant, child.depth + 1));
      }
      Task::WrapValue => {
        let raw = results.pop().expect("WrapValue child");
        flushed_len = flushed_len.min(results.len());
        let child = bound_single(&mut hoist, &mut results, &mut flushed_len, raw);
        let expr = expr_call(presence_path(cx, "Value"), vec![child.expr]);
        results.push(ValueResult::new(expr, child.constant, child.depth + 1));
      }
      Task::WrapBox { box_path } => {
        let raw = results.pop().expect("WrapBox child");
        flushed_len = flushed_len.min(results.len());
        let child = bound_single(&mut hoist, &mut results, &mut flushed_len, raw);
        let path = path_append_ident(box_path, Ident::new("new", Span::call_site()));
        let expr = expr_call(path, vec![child.expr]);
        results.push(ValueResult::new(expr, false, child.depth + 1));
      }
      Task::VecNext {
        list_id,
        vec_macro,
        elem_recipe,
        next_idx,
        len,
      } => {
        if next_idx < len {
          let ValueKind::List(items) = cx.model().value(list_id).kind() else {
            unreachable!("VecNext always points to a List value");
          };
          let item_id = items[next_idx];
          let item_recipe = Rc::clone(&elem_recipe);
          work.push(Task::VecNext {
            list_id,
            vec_macro,
            elem_recipe,
            next_idx: next_idx + 1,
            len,
          });
          work.push(Task::Lower {
            value_id: item_id,
            recipe: item_recipe,
          });
        } else {
          let start = results.len() - len;
          let mut children: Vec<ValueResult> = results.drain(start..).collect();
          flushed_len = flushed_len.min(results.len());
          bound_ordered_slice(&mut hoist, &mut results, &mut flushed_len, &mut children);
          let mut exprs = Vec::with_capacity(len);
          let mut max_depth = 0usize;
          for child in children {
            max_depth = max_depth.max(child.depth);
            exprs.push(child.expr);
          }
          let expr = Expr::Macro(ExprMacro {
            attrs: Vec::new(),
            mac: Macro {
              path: vec_macro,
              bang_token: Default::default(),
              delimiter: MacroDelimiter::Bracket(Default::default()),
              tokens: quote::quote!(#(#exprs),*),
            },
          });
          results.push(ValueResult::new(expr, false, max_depth + 1));
        }
      }
      Task::MapNext {
        map_id,
        key_recipe,
        val_recipe,
        next_idx,
        len,
      } => {
        if next_idx < len {
          let ValueKind::Map(entries) = cx.model().value(map_id).kind() else {
            unreachable!("MapNext always points to a Map value");
          };
          let (k_id, v_id) = entries[next_idx];
          let k_recipe = Rc::clone(&key_recipe);
          let v_recipe = Rc::clone(&val_recipe);
          work.push(Task::MapNext {
            map_id,
            key_recipe,
            val_recipe,
            next_idx: next_idx + 1,
            len,
          });
          // Push value before key so key lowers first in strict left-to-right order.
          work.push(Task::Lower {
            value_id: v_id,
            recipe: v_recipe,
          });
          work.push(Task::Lower {
            value_id: k_id,
            recipe: k_recipe,
          });
        } else {
          let start = results.len() - len * 2;
          let mut children: Vec<ValueResult> = results.drain(start..).collect();
          flushed_len = flushed_len.min(results.len());
          bound_ordered_slice(&mut hoist, &mut results, &mut flushed_len, &mut children);
          let mut iter = children.into_iter();
          let mut pairs = Vec::with_capacity(len);
          let mut max_depth = 0usize;
          for _ in 0..len {
            let k = iter.next().expect("map key");
            let v = iter.next().expect("map value");
            max_depth = max_depth.max(k.depth).max(v.depth);
            pairs.push(expr_tuple(vec![k.expr, v.expr]));
          }
          let expr = expr_call(
            parse_quote!(::core::iter::FromIterator::from_iter),
            vec![expr_array(pairs)],
          );
          results.push(ValueResult::new(expr, false, max_depth + 2));
        }
      }
      Task::SetNext {
        set_id,
        member_recipe,
        next_idx,
        len,
      } => {
        if next_idx < len {
          let ValueKind::Set(items) = cx.model().value(set_id).kind() else {
            unreachable!("SetNext always points to a Set value");
          };
          let item_id = items[next_idx];
          let item_recipe = Rc::clone(&member_recipe);
          work.push(Task::SetNext {
            set_id,
            member_recipe,
            next_idx: next_idx + 1,
            len,
          });
          work.push(Task::Lower {
            value_id: item_id,
            recipe: item_recipe,
          });
        } else {
          let start = results.len() - len;
          let mut children: Vec<ValueResult> = results.drain(start..).collect();
          flushed_len = flushed_len.min(results.len());
          bound_ordered_slice(&mut hoist, &mut results, &mut flushed_len, &mut children);
          let mut elems = Vec::with_capacity(len);
          let mut max_depth = 0usize;
          for child in children {
            max_depth = max_depth.max(child.depth);
            elems.push(child.expr);
          }
          let expr = expr_call(
            parse_quote!(::core::iter::FromIterator::from_iter),
            vec![expr_array(elems)],
          );
          results.push(ValueResult::new(expr, false, max_depth + 2));
        }
      }
      Task::BuildOneOf {
        enum_path,
        rendered_args,
        variant,
        deprecated,
      } => {
        let raw = results.pop().expect("oneOf payload");
        flushed_len = flushed_len.min(results.len());
        let payload = bound_single(&mut hoist, &mut results, &mut flushed_len, raw);
        let ctor_path = path_with_turbofish_member(enum_path, rendered_args, variant);
        let mut expr = expr_call(ctor_path, vec![payload.expr]);
        let mut depth = payload.depth + 1;
        if deprecated {
          expr = expr_allow_deprecated(expr);
          depth += 1;
        }
        results.push(ValueResult::new(expr, payload.constant, depth));
      }
      Task::CallNew(call) => {
        let CallNewTask {
          struct_path,
          rendered_args,
          param_count,
        } = *call;
        let start = results.len() - param_count;
        let mut children: Vec<ValueResult> = results.drain(start..).collect();
        flushed_len = flushed_len.min(results.len());
        bound_ordered_slice(&mut hoist, &mut results, &mut flushed_len, &mut children);

        let mut is_const = true;
        let mut new_args = Vec::with_capacity(param_count);
        let mut max_arg_depth = 0usize;
        for arg in children {
          is_const &= arg.constant;
          max_arg_depth = max_arg_depth.max(arg.depth);
          new_args.push(arg.expr);
        }
        let new_path = path_with_turbofish_member(
          struct_path,
          rendered_args,
          Ident::new("new", Span::call_site()),
        );
        let expr = expr_call(new_path, new_args);
        results.push(ValueResult::new(expr, is_const, max_arg_depth + 1));
      }
      Task::ApplyBuilder(step) => match step {
        BuilderStep::MaybeWithNull {
          null,
          method,
          is_const: step_const,
          deprecated,
        } => {
          let mut recv = results.pop().expect("builder receiver");
          flushed_len = flushed_len.min(results.len());
          if recv.chain_len >= MAX_INLINE_CHAIN || recv.depth >= MAX_INLINE_DEPTH {
            flush_results(&mut hoist, &mut results, &mut flushed_len);
            recv.expr = hoist.hoist(recv.expr);
            recv.depth = 0;
            recv.chain_len = 0;
          }
          let null = match null {
            Null::Option => option_none_expr(),
            Null::Presence => presence_expr(cx, "Null"),
          };
          let call = expr_method_call(recv.expr, method, vec![null]);
          let expr = if deprecated {
            expr_allow_deprecated(call)
          } else {
            call
          };
          results.push(ValueResult {
            expr,
            constant: recv.constant && step_const,
            depth: recv.depth + 1 + usize::from(deprecated),
            chain_len: recv.chain_len + 1,
          });
        }
        BuilderStep::WithVal {
          method,
          is_const: step_const,
          deprecated,
        } => {
          let mut val = results.pop().expect("builder arg");
          let mut recv = results.pop().expect("builder receiver");
          flushed_len = flushed_len.min(results.len());
          if recv.chain_len >= MAX_INLINE_CHAIN || recv.depth >= MAX_INLINE_DEPTH {
            flush_results(&mut hoist, &mut results, &mut flushed_len);
            recv.expr = hoist.hoist(recv.expr);
            recv.depth = 0;
            recv.chain_len = 0;
          }
          if val.depth >= MAX_INLINE_DEPTH {
            flush_results(&mut hoist, &mut results, &mut flushed_len);
            if recv.depth > 0 {
              recv.expr = hoist.hoist(recv.expr);
              recv.depth = 0;
              recv.chain_len = 0;
            }
            val.expr = hoist.hoist(val.expr);
            val.depth = 0;
            val.chain_len = 0;
          }
          let call = expr_method_call(recv.expr, method, vec![val.expr]);
          let expr = if deprecated {
            expr_allow_deprecated(call)
          } else {
            call
          };
          results.push(ValueResult {
            expr,
            constant: recv.constant && step_const && val.constant,
            depth: recv.depth.max(val.depth) + 1 + usize::from(deprecated),
            chain_len: recv.chain_len + 1,
          });
        }
      },
    }
  }

  let final_res = results.pop().expect("final lowered value");
  Ok(Lowered {
    expr: hoist.finish(final_res.expr),
    own_const: final_res.constant,
    calls,
  })
}

/// Dispatches one `Task::Lower` step onto `work` or pushes an immediate leaf result onto `results`.
fn dispatch_lower(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  recipe: Rc<Lower>,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
  calls: &mut Vec<Call>,
) -> Result<(), Refused> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  if matches!(value.kind(), ValueKind::Unresolved) {
    return Err(Refused::Unresolved(at));
  }

  match recipe.as_ref() {
    Lower::Option(inner) => {
      if is_null_value(value.kind()) {
        results.push(ValueResult::new(option_none_expr(), true, 0));
        return Ok(());
      }
      work.push(Task::WrapSome);
      work.push(Task::Lower {
        value_id,
        recipe: Rc::clone(inner),
      });
      Ok(())
    }
    Lower::Presence(inner) => {
      if is_null_value(value.kind()) {
        results.push(ValueResult::new(presence_expr(cx, "Null"), true, 0));
        return Ok(());
      }
      work.push(Task::WrapValue);
      work.push(Task::Lower {
        value_id,
        recipe: Rc::clone(inner),
      });
      Ok(())
    }
    Lower::Box(inner) => {
      let Some(box_path) = cx.tables().tree().heap(Heap::Box) else {
        return Err(unsupported(at, "this tree's tier has no `Box` path"));
      };
      work.push(Task::WrapBox { box_path });
      work.push(Task::Lower {
        value_id,
        recipe: Rc::clone(inner),
      });
      Ok(())
    }
    Lower::Vec(elem_lower) => {
      let ValueKind::List(items) = value.kind() else {
        return Err(unlowered_value(model, value_id));
      };
      if items.is_empty() {
        results.push(empty_vec(cx, at)?);
        return Ok(());
      }
      let Some(vec_macro) = cx.tables().tree().heap(Heap::VecMacro) else {
        return Err(unsupported(at, "this tree's tier has no `vec!` path"));
      };
      work.push(Task::VecNext {
        list_id: value_id,
        vec_macro,
        elem_recipe: Rc::clone(elem_lower),
        next_idx: 0,
        len: items.len(),
      });
      Ok(())
    }
    Lower::Leaf(leaf) => dispatch_leaf(cx, value_id, &recipe, leaf, work, results, calls),
  }
}

/// Dispatches one leaf lowering recipe, `recipe`, whose leaf is `leaf`, onto `work` or pushes an
/// immediate result onto `results`.
fn dispatch_leaf(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  recipe: &Lower,
  leaf: &Leaf,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
  calls: &mut Vec<Call>,
) -> Result<(), Refused> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  // A `Literal` kept at an unresolved type is `unresolved`, not `unlowered-value`.
  if matches!(value.kind(), ValueKind::Literal(_))
    && matches!(model.ty(value.ty()).kind(), TyKind::Unresolved)
  {
    return Err(Refused::Unresolved(at));
  }

  match leaf {
    Leaf::Bool => match value.kind() {
      ValueKind::Bool(flag) => {
        results.push(ValueResult::new(parse_quote!(#flag), true, 1));
        Ok(())
      }
      _ => Err(unlowered_value(model, value_id)),
    },
    Leaf::Char => match value.kind() {
      ValueKind::Char(ch) => {
        results.push(ValueResult::new(parse_quote!(#ch), true, 1));
        Ok(())
      }
      _ => Err(unlowered_value(model, value_id)),
    },
    Leaf::Int { signed, width } => match value.kind() {
      ValueKind::Int(int) => match number::lower_int(int, *signed, *width) {
        Some(expr) => {
          results.push(ValueResult::new(expr, true, 1));
          Ok(())
        }
        None => Err(out_of_range(at)),
      },
      _ => Err(unlowered_value(model, value_id)),
    },
    Leaf::Float(width) => match value.kind() {
      ValueKind::Float(float) => match number::lower_float(float.to_f64(), *width) {
        Some(expr) => {
          results.push(ValueResult::new(expr, true, 1));
          Ok(())
        }
        None => Err(out_of_range(at)),
      },
      _ => Err(unlowered_value(model, value_id)),
    },
    Leaf::NonZero { signed, width } => match value.kind() {
      ValueKind::Int(int) => match number::lower_non_zero(int, *signed, *width) {
        Some(expr) => {
          results.push(ValueResult::new(expr, true, 1));
          Ok(())
        }
        None => Err(out_of_range(at)),
      },
      _ => Err(unlowered_value(model, value_id)),
    },
    Leaf::String => match value.kind() {
      ValueKind::String(text) => {
        results.push(utf8(text));
        Ok(())
      }
      _ => Err(unlowered_value(model, value_id)),
    },
    Leaf::Id => match value.kind() {
      ValueKind::String(text) => {
        results.push(utf8(text));
        Ok(())
      }
      ValueKind::Int(int) => {
        let digits = number::decimal(int)
          .or_else(|| one_number(int.text()))
          .ok_or_else(|| unlowered_value(model, value_id))?;
        results.push(utf8(&digits));
        Ok(())
      }
      _ => Err(unlowered_value(model, value_id)),
    },
    Leaf::Bytes => match value.kind() {
      ValueKind::Bytes(held) => {
        results.push(bytes(held));
        Ok(())
      }
      _ => Err(unlowered_value(model, value_id)),
    },
    Leaf::Map {
      kind,
      key,
      value: val_lower,
    } => dispatch_map(
      cx,
      value_id,
      Some(*kind),
      None,
      Rc::clone(key),
      Rc::clone(val_lower),
      work,
      results,
    ),
    Leaf::Set { kind, member } => dispatch_set(
      cx,
      value_id,
      Some(*kind),
      None,
      Rc::clone(member),
      work,
      results,
    ),
    Leaf::ExternGeneric {
      route,
      collection,
      args,
      ..
    } => {
      // A literal kept as written is one text, which only a constructor reads.
      let kept = matches!(value.kind(), ValueKind::Literal(_));
      match (collection, args.as_slice()) {
        (Some(Collection::Map), [key_lower, val_lower]) if !kept => dispatch_map(
          cx,
          value_id,
          route.map_kind(),
          route.path().cloned(),
          Rc::clone(key_lower),
          Rc::clone(val_lower),
          work,
          results,
        ),
        (Some(Collection::Set), [member]) if !kept => dispatch_set(
          cx,
          value_id,
          route.set_kind(),
          route.path().cloned(),
          Rc::clone(member),
          work,
          results,
        ),
        _ => {
          let info = record(&cx.render(), cx.tables().facts(), recipe);
          let made = literal_text(model, value_id).and_then(|text| constructed(&text, info));
          results.push(made.ok_or_else(|| unlowered_value(model, value_id))?);
          Ok(())
        }
      }
    }
    Leaf::Generated { def, args } => {
      dispatch_generated(cx, value_id, *def, args, work, results, calls)
    }
    Leaf::Interface { def, instance, .. } => {
      dispatch_implementor(cx, value_id, *def, instance.unwrap_or_default(), work)
    }
    Leaf::Param { .. } => Err(unlowered_value(model, value_id)),
    Leaf::Routed(route) => {
      results.push(lower_routed(cx, value_id, route)?);
      Ok(())
    }
  }
}

/// An empty `Vec`, asked for at `at`.
fn empty_vec(cx: &GenCx<'_, '_>, at: Location) -> Result<ValueResult, Refused> {
  let Some(vec_path) = cx.tables().tree().heap(Heap::Vec) else {
    return Err(unsupported(at, "this tree's tier has no `Vec` path"));
  };
  let path = path_append_ident(vec_path, Ident::new("new", Span::call_site()));
  Ok(ValueResult::new(expr_call(path, Vec::new()), true, 1))
}

/// An empty map or set, asked for at `at`: `new` of the B-tree collection `heap`, or of `routed` when a
/// route names it, and Rust's own default for any other.
fn empty_collection(
  cx: &GenCx<'_, '_>,
  heap: Option<Heap>,
  routed: Option<Path>,
  at: Location,
) -> Result<ValueResult, Refused> {
  let Some(heap) = heap else {
    let expr = parse_quote!(::core::default::Default::default());
    return Ok(ValueResult::new(expr, false, 1));
  };
  let Some(path) = routed.or_else(|| cx.tables().tree().heap(heap)) else {
    return Err(unsupported(
      at,
      match heap {
        Heap::BTreeSet => "this tree's tier has no `BTreeSet` path",
        _ => "this tree's tier has no `BTreeMap` path",
      },
    ));
  };
  let path = path_append_ident(path, Ident::new("new", Span::call_site()));
  Ok(ValueResult::new(expr_call(path, Vec::new()), true, 1))
}

/// `text` as the text type of the output.
fn utf8(text: &str) -> ValueResult {
  let expr = parse_quote!(<::packvec::Utf8Bytes>::from_static(#text));
  ValueResult::new(expr, true, 1)
}

/// `bytes` as the byte string of the output.
fn bytes(bytes: &[u8]) -> ValueResult {
  let lit = LitByteStr::new(bytes, Span::call_site());
  let expr = parse_quote!(<::packvec::Bytes>::from_static(#lit));
  ValueResult::new(expr, true, 1)
}

/// Dispatches a map literal (`BTreeMap`, `HashMap`, or extern `@map`).
#[allow(
  clippy::too_many_arguments,
  reason = "passes lowering context, effective map kind, optional routed path, and iterative stacks"
)]
fn dispatch_map(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  kind: Option<MapKind>,
  routed_path: Option<Path>,
  key_lower: Rc<Lower>,
  val_lower: Rc<Lower>,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
) -> Result<(), Refused> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();
  let ValueKind::Map(entries) = value.kind() else {
    return Err(unlowered_value(model, value_id));
  };
  if entries.is_empty() {
    let heap = (kind == Some(MapKind::BTree)).then_some(Heap::BTreeMap);
    results.push(empty_collection(cx, heap, routed_path, at)?);
    return Ok(());
  }

  work.push(Task::MapNext {
    map_id: value_id,
    key_recipe: key_lower,
    val_recipe: val_lower,
    next_idx: 0,
    len: entries.len(),
  });
  Ok(())
}

/// Dispatches a set literal (`BTreeSet`, `HashSet`, or extern `@set`).
#[allow(
  clippy::too_many_arguments,
  reason = "passes lowering context, effective set kind, optional routed path, and iterative stacks"
)]
fn dispatch_set(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  kind: Option<SetKind>,
  routed_path: Option<Path>,
  member_lower: Rc<Lower>,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
) -> Result<(), Refused> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();
  let ValueKind::Set(items) = value.kind() else {
    return Err(unlowered_value(model, value_id));
  };
  if items.is_empty() {
    let heap = (kind == Some(SetKind::BTree)).then_some(Heap::BTreeSet);
    results.push(empty_collection(cx, heap, routed_path, at)?);
    return Ok(());
  }

  work.push(Task::SetNext {
    set_id: value_id,
    member_recipe: member_lower,
    next_idx: 0,
    len: items.len(),
  });
  Ok(())
}

/// Dispatches a value of a generated item: a unit enum, a union, a `@oneOf` value enum, or a struct.
fn dispatch_generated(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  def_id: DefId,
  args: &[Rc<Lower>],
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
  calls: &mut Vec<Call>,
) -> Result<(), Refused> {
  let model = cx.model();
  let value = model.value(value_id);
  match value.kind() {
    ValueKind::Enum(enum_ref) => {
      let enum_path = cx.path_to(enum_ref.def()).ok_or(Refused::Missing)?;
      let variant = cx
        .tables()
        .variant_name(enum_ref.value())
        .cloned()
        .ok_or(Refused::Missing)?;
      let mut expr = expr_path(path_append_ident(enum_path, variant));
      let mut depth = 1usize;
      if cx.tables().members().is_deprecated(enum_ref.value()) {
        expr = expr_allow_deprecated(expr);
        depth += 1;
      }
      results.push(ValueResult::new(expr, true, depth));
      Ok(())
    }
    ValueKind::Object(_) | ValueKind::Variant(_) if cx.place(def_id).is_elsewhere() => {
      Err(value_elsewhere(cx, def_id, value.location()))
    }
    ValueKind::Variant(chosen) => {
      let member = chosen
        .index()
        .and_then(|index| model.def(def_id).union_members().get(index as usize))
        .copied()
        .ok_or_else(|| unlowered_value(model, value_id))?;
      let held = Held {
        ty: chosen.member(),
        value: chosen.value(),
      };
      dispatch_member(cx, value_id, def_id, args, member, held, work)
    }
    // A generic union's own default is kept as it is written: `= A`, whatever `A` is here.
    ValueKind::Literal(literal)
      if let Some(member) = type_default::named_member(model, model.def(def_id), literal) =>
    {
      if cx.place(def_id).is_elsewhere() {
        return Err(value_elsewhere(cx, def_id, value.location()));
      }
      let held = Held {
        ty: model.type_expr(member).ty(),
        value: None,
      };
      dispatch_member(cx, value_id, def_id, args, member, held, work)
    }
    ValueKind::Object(entries) => {
      // The literal writes its type's arguments, which may be larger than any position's: each
      // level of a chain can double them. Asked before either arm writes one.
      if !args.is_empty()
        && let Some(excess) = size::excess(model, value.ty())
      {
        return Err(Refused::report(size::refusal(excess, value.location())));
      }
      reject_duplicate_fields(def_id, entries)?;
      if cx.tables().is_one_of(def_id) {
        dispatch_one_of(cx, def_id, args, entries, value_id, work)
      } else {
        dispatch_input_object(cx, def_id, args, entries, value_id, work, calls)
      }
    }
    _ => Err(unlowered_value(model, value_id)),
  }
}

/// What a variant is written with.
struct Held {
  /// The type of the member or of the object.
  ty: TyId,
  /// What is written of it; `None` for a name alone, which stands for the type's own default.
  value: Option<ValueId>,
}

/// Dispatches a value of the union `union` to the variant of `member`, with the union's arguments in
/// place of its parameters.
fn dispatch_member(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  union: DefId,
  args: &[Rc<Lower>],
  member: TypeExprId,
  held: Held,
  work: &mut Vec<Task>,
) -> Result<(), Refused> {
  let model = cx.model();
  let value = model.value(value_id);
  if !args.is_empty()
    && let Some(excess) = size::excess(model, value.ty())
  {
    return Err(Refused::report(size::refusal(excess, value.location())));
  }
  let recorded = cx.union_type(member).ok_or(Refused::Missing)?;
  let recipe = substitute_lower(recorded.lower(), union, args);
  let render = cx.render();
  work.push(Task::BuildOneOf {
    enum_path: cx.path_to(union).ok_or(Refused::Missing)?,
    rendered_args: args
      .iter()
      .map(|arg| render.ty(arg))
      .collect::<Option<Vec<Type>>>()
      .ok_or(Refused::Missing)?,
    variant: cx.union_variant(member).cloned().ok_or(Refused::Missing)?,
    deprecated: false,
  });
  work.push(match held.value {
    Some(value_id) => Task::Lower { value_id, recipe },
    None => type_default::named(held.ty, recipe, value.location()),
  });
  Ok(())
}

/// Dispatches a value of the instance `at` of `interface` to the variant of its value enum that holds the
/// object the value is of: with what is written of it, or, for a name alone, at its own default.
fn dispatch_implementor(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  interface: DefId,
  at: u32,
  work: &mut Vec<Task>,
) -> Result<(), Refused> {
  let (model, tables) = (cx.model(), cx.tables());
  let value = model.value(value_id);
  if cx.place(interface).is_elsewhere() {
    return Err(value_elsewhere(cx, interface, value.location()));
  }
  let (object, held) = match value.kind() {
    ValueKind::Variant(chosen) => {
      let TyKind::Named(named) = model.ty(chosen.member()).kind() else {
        return Err(unlowered_value(model, value_id));
      };
      let held = Held {
        ty: chosen.member(),
        value: chosen.value(),
      };
      (named.def(), held)
    }
    // The default of an interface with type parameters is kept as it is written.
    ValueKind::Literal(literal) => {
      let object = type_default::named_object(cx, model.def(interface), at, literal);
      let held = Held {
        ty: value.ty(),
        value: None,
      };
      (
        object.ok_or_else(|| unlowered_value(model, value_id))?,
        held,
      )
    }
    _ => return Err(unlowered_value(model, value_id)),
  };
  // An object that lists the interface at other arguments is no value of this enum.
  let index = tables
    .interfaces()
    .implementor(interface, at, object)
    .ok_or_else(|| unlowered_value(model, value_id))?;
  let variants = tables.names().value_variants(interface, at);
  let variant = variants.get(index).cloned().flatten();
  let variant = variant.ok_or(Refused::Missing)?;
  work.push(Task::BuildOneOf {
    enum_path: cx.render().value(interface, at).ok_or(Refused::Missing)?,
    rendered_args: Vec::new(),
    variant,
    deprecated: false,
  });
  // An interface with a generic implementor has no value enum.
  let recipe = Rc::new(Lower::Leaf(Leaf::Generated {
    def: object,
    args: Vec::new(),
  }));
  work.push(match held.value {
    Some(value_id) => Task::Lower { value_id, recipe },
    None => type_default::named(held.ty, recipe, value.location()),
  });
  Ok(())
}

/// Dispatches a `@oneOf` input object value to its single variant constructor, rebuilding any
/// generic type arguments relative to the current emitting module.
fn dispatch_one_of(
  cx: &GenCx<'_, '_>,
  def_id: DefId,
  args: &[Rc<Lower>],
  entries: &[ObjectEntry],
  value_id: ValueId,
  work: &mut Vec<Task>,
) -> Result<(), Refused> {
  let [entry] = entries else {
    return Err(unlowered_value(cx.model(), value_id));
  };
  let enum_path = cx.path_to(def_id).ok_or(Refused::Missing)?;
  let render = cx.render();
  let rendered_args = args
    .iter()
    .map(|arg| render.ty(arg))
    .collect::<Option<Vec<Type>>>()
    .ok_or(Refused::Missing)?;
  let variant = cx
    .tables()
    .variant_name(entry.field())
    .cloned()
    .ok_or(Refused::Missing)?;
  let field_rt = cx
    .tables()
    .field_type(entry.field())
    .ok_or(Refused::Missing)?;
  let recipe = substitute_lower(field_rt.lower(), def_id, args);
  let deprecated = cx.tables().members().is_deprecated(entry.field());
  work.push(Task::BuildOneOf {
    enum_path,
    rendered_args,
    variant,
    deprecated,
  });
  work.push(Task::Lower {
    value_id: entry.value(),
    recipe,
  });
  Ok(())
}

/// Dispatches a regular input object value to `Path::new(…)` plus builder steps, rebuilding
/// generic type arguments relative to the current emitting module and never descending into filled
/// entries `new` already initializes.
fn dispatch_input_object(
  cx: &GenCx<'_, '_>,
  def_id: DefId,
  args: &[Rc<Lower>],
  entries: &[ObjectEntry],
  value_id: ValueId,
  work: &mut Vec<Task>,
  calls: &mut Vec<Call>,
) -> Result<(), Refused> {
  let model = cx.model();
  let value = model.value(value_id);
  calls.push(Call {
    callee: def_id,
    at: value.location(),
  });
  let struct_path = cx.path_to(def_id).ok_or(Refused::Missing)?;
  let render = cx.render();
  let rendered_args = args
    .iter()
    .map(|arg| render.ty(arg))
    .collect::<Option<Vec<Type>>>()
    .ok_or(Refused::Missing)?;

  let members = cx.tables().outline().members(def_id);
  for entry in entries {
    // One that the schema's default filled is written nowhere, and is left out with the field.
    if entry.name().is_some() && members.binary_search(&entry.field()).is_err() {
      let field = model.member(entry.field()).name();
      return Err(left_out(
        model.def(def_id),
        field,
        model.value(entry.value()).location(),
      ));
    }
  }
  // A field that has a default and no entry was left out where the model copies none: in an output
  // field's default, or in a type's own. Elsewhere the model gives each such field an entry.
  let own_default = |field: MemberId| model.member(field).default();

  let new_params = cx.tables().ctors().params(Whose::Def(def_id));
  let mut new_tasks: Vec<Task> = Vec::with_capacity(new_params.len());
  if !new_params.is_empty() {
    let mut by_field: BTreeMap<MemberId, ObjectEntry> = BTreeMap::new();
    for &entry in entries {
      by_field.insert(entry.field(), entry);
    }
    for &field_id in new_params {
      let field_rt = cx.tables().field_type(field_id).ok_or(Refused::Missing)?;
      let recipe = substitute_lower(field_rt.lower(), def_id, args);
      let Some(entry) = by_field.get(&field_id) else {
        // A field left out is at its own default, or else at its type's.
        new_tasks.push(match own_default(field_id) {
          Some(value_id) => Task::Left { value_id, recipe },
          None => {
            let ty = field_type_at(model, field_id, value.ty())
              .ok_or_else(|| unlowered_value(model, value_id))?;
            // A field written `T!` holds no null, whatever its argument allows.
            let written = model.member(field_id).ty();
            let non_null = |id| model.ty(model.type_expr(id).ty()).non_null();
            if written.is_some_and(non_null) {
              type_default::named(ty, recipe, value.location())
            } else {
              type_default::leaned(cx, ty, recipe, value.location())?
            }
          }
        });
        continue;
      };
      new_tasks.push(Task::Lower {
        value_id: entry.value(),
        recipe,
      });
    }
  }

  // Each field that is set after `new`, with its value, and whether the literal writes it.
  let mut set: Vec<(MemberId, ValueId, bool)> = entries
    .iter()
    .map(|entry| (entry.field(), entry.value(), entry.name().is_some()))
    .collect();
  let written: BTreeSet<MemberId> = entries.iter().map(|entry| entry.field()).collect();
  // `new` starts such a field at Rust's default, and the literal's is the schema's.
  let left = members.iter().copied().filter(|&field| {
    !written.contains(&field) && cx.tables().ctors().start(field) == Some(Start::Rust)
  });
  set.extend(left.filter_map(|field| Some((field, own_default(field)?, false))));
  set.sort_by_key(|&(field, ..)| field);

  let mut builder_ops: Vec<BuilderOp> = Vec::new();
  for (field_id, set_id, written) in set {
    // `new`'s parameters stand in id order.
    if new_params.binary_search(&field_id).is_ok() {
      continue;
    }
    let has_rust_default = cx.tables().ctors().start(field_id) == Some(Start::Rust);
    // A filled entry whose field `new` already starts at the schema's own default is never descended
    // into.
    if !written && !has_rust_default {
      continue;
    }

    let field_rt = cx.tables().field_type(field_id).ok_or(Refused::Missing)?;
    let field_ident = cx.tables().member_name(field_id).ok_or(Refused::Missing)?;
    let plan = cx
      .tables()
      .claims()
      .plan(field_id)
      .ok_or(Refused::Missing)?;
    let stem = methods::field_stem(field_ident);
    let val = model.value(set_id);
    let val_at = val.location();
    let deprecated = cx.tables().members().is_deprecated(field_id);

    if is_null_value(val.kind()) {
      if !plan.has(Family::MaybeWith) {
        return Err(dropped_builder(val_at, &format!("maybe_with_{stem}")));
      }
      let name =
        methods::field_method_name(&stem, Family::MaybeWith, None).ok_or(Refused::Missing)?;
      builder_ops.push(BuilderOp {
        step: BuilderStep::MaybeWithNull {
          null: match field_rt.shape() {
            Shape::Presence { .. } => Null::Presence,
            _ => Null::Option,
          },
          method: Ident::new(&name, Span::call_site()),
          is_const: plan.is_const(Family::MaybeWith),
          deprecated,
        },
        child: None,
      });
    } else {
      if !plan.has(Family::With) {
        return Err(dropped_builder(val_at, &format!("with_{stem}")));
      }
      let base_recipe = substitute_lower(field_rt.lower(), def_id, args);
      let unwrapped = match base_recipe.as_ref() {
        Lower::Option(inner) | Lower::Presence(inner) => Rc::clone(inner),
        _ => Rc::clone(&base_recipe),
      };
      let name = methods::field_method_name(&stem, Family::With, None).ok_or(Refused::Missing)?;
      builder_ops.push(BuilderOp {
        step: BuilderStep::WithVal {
          method: Ident::new(&name, Span::call_site()),
          is_const: plan.is_const(Family::With),
          deprecated,
        },
        child: Some(if written {
          Task::Lower {
            value_id: set_id,
            recipe: unwrapped,
          }
        } else {
          Task::Left {
            value_id: set_id,
            recipe: unwrapped,
          }
        }),
      });
    }
  }

  // Push tasks in reverse Rust evaluation order so `new` args evaluate first, then `new(...)`,
  // then each builder argument followed immediately by its `.with_*`/`.maybe_with_*` call.
  for op in builder_ops.into_iter().rev() {
    work.push(Task::ApplyBuilder(op.step));
    work.extend(op.child);
  }
  let param_count = new_tasks.len();
  work.push(Task::CallNew(Box::new(CallNewTask {
    struct_path,
    rendered_args,
    param_count,
  })));
  for task in new_tasks.into_iter().rev() {
    work.push(task);
  }
  Ok(())
}

/// The type of `field` in a value of the type `of`: the argument, for a field written as a bare type
/// parameter, and otherwise the field's own, whose arguments are not put in.
fn field_type_at(model: &Model, field: MemberId, of: TyId) -> Option<TyId> {
  let ty = model.type_expr(model.member(field).ty()?).ty();
  let TyKind::Param(param) = model.ty(ty).kind() else {
    return Some(ty);
  };
  let TyKind::Named(named) = model.ty(of).kind() else {
    return None;
  };
  named.args().get(param.index() as usize).copied()
}

/// `smear::codegen::unlowered-value` at `at`, the default that is one more than [`MAX_LEFT`].
fn too_many_left(at: Location) -> Refused {
  let kind = DiagnosticKind::UnloweredValue;
  Refused::report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "a value that leaves fields out would write more than {MAX_LEFT} defaults in their place"
      ))
      .help("write more of the fields out where the value is, or give fewer types such a default")
      .build(),
  )
}

/// Refuses an object literal that writes the same field more than once, at the second name with a
/// label on the first.
fn reject_duplicate_fields(def: DefId, entries: &[ObjectEntry]) -> Result<(), Refused> {
  let mut seen: BTreeMap<MemberId, Location> = BTreeMap::new();
  for entry in entries {
    if let Some(second) = entry.name() {
      if let Some(&first) = seen.get(&entry.field()) {
        return Err(Refused::DuplicateField {
          def,
          field: entry.field(),
          first,
          second,
        });
      }
      seen.insert(entry.field(), second);
    }
  }
  Ok(())
}

/// Renders `text` verbatim up to `2 * EXCERPT_END` bytes, or elides the middle with `…` on UTF-8
/// boundaries so diagnostic messages never multiply unbounded identifier lengths.
fn excerpt(text: &str) -> Cow<'_, str> {
  const EXCERPT_END: usize = 64;
  if text.len() <= 2 * EXCERPT_END {
    return Cow::Borrowed(text);
  }
  let mut head = EXCERPT_END;
  while head > 0 && !text.is_char_boundary(head) {
    head -= 1;
  }
  let mut tail = text.len() - EXCERPT_END;
  while tail < text.len() && !text.is_char_boundary(tail) {
    tail += 1;
  }
  if head >= tail {
    return Cow::Borrowed(text);
  }
  Cow::Owned(format!("{}…{}", &text[..head], &text[tail..]))
}

/// Builds `smear::codegen::unlowered-value` at `second`, with a label on `first`, when an object
/// literal of `def` sets `field` more than once.
pub(crate) fn duplicate_field_diagnostic(
  model: &Model,
  def: DefId,
  field: MemberId,
  first: Location,
  second: Location,
) -> Diagnostic {
  let kind = DiagnosticKind::UnloweredValue;
  let def_name = excerpt(model.def(def).name());
  let field_name = excerpt(model.member(field).name());
  Diagnostic::builder(kind.code(), second)
    .severity(kind.severity())
    .message(format!(
      "`{def_name}.{field_name}` is given more than once in this literal"
    ))
    .label(first, "first given here")
    .help("keep only one entry for the field")
    .build()
}

/// `smear::codegen::unlowered-value` at `at`, an entry of a literal of `def` for `field`, which the
/// run's plan leaves out of its item.
fn left_out(def: Def<'_>, field: &str, at: Location) -> Refused {
  let (kind, name) = (DiagnosticKind::UnloweredValue, def.name());
  Refused::report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "this run's plan leaves `{name}.{field}` out, so a value of `{name}` has no place for it"
      ))
      .help("keep the field in this run's plan, or leave it out of the literal")
      .build(),
  )
}

/// Lowers a value at a routed type (`@repr` at position, `@repr(for:)`, non-generic `@extern`, or
/// an opaque `RustType` override).
fn lower_routed(
  cx: &GenCx<'_, '_>,
  value_id: ValueId,
  route: &Route,
) -> Result<ValueResult, Refused> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  // Primitive leaves run their range / finiteness check even when reached via a route. A
  // literal kept as written was never coerced to the primitive: only a constructor reads it.
  if let Some(prim) = route.primitive()
    && !matches!(value.kind(), ValueKind::Literal(_))
  {
    return match (prim, value.kind()) {
      (RoutedPrim::Bool, ValueKind::Bool(flag)) => {
        Ok(ValueResult::new(parse_quote!(#flag), true, 1))
      }
      (RoutedPrim::Char, ValueKind::Char(ch)) => Ok(ValueResult::new(parse_quote!(#ch), true, 1)),
      (RoutedPrim::Int { signed, width }, ValueKind::Int(int)) => {
        match number::lower_int(int, signed, width) {
          Some(expr) => Ok(ValueResult::new(expr, true, 1)),
          None => Err(out_of_range(at)),
        }
      }
      (RoutedPrim::Float(width), ValueKind::Float(float)) => {
        match number::lower_float(float.to_f64(), width) {
          Some(expr) => Ok(ValueResult::new(expr, true, 1)),
          None => Err(out_of_range(at)),
        }
      }
      _ => Err(unlowered_value(model, value_id)),
    };
  }

  literal_text(model, value_id)
    .and_then(|text| constructed(&text, route.info(cx.tables().facts())))
    .ok_or_else(|| unlowered_value(model, value_id))
}

/// The call of the literal constructor that `info` records, with `text`, the one text of a value:
/// `None` when no constructor is recorded.
fn constructed(text: &str, info: Option<&TypeInfo>) -> Option<ValueResult> {
  let info = info?;
  let constructor = info.literal()?;
  let constant = info.is_literal_const();
  let expr = if constant {
    parse_quote!(const { #constructor(#text) })
  } else {
    parse_quote!(#constructor(#text))
  };
  Some(ValueResult::new(expr, constant, 1))
}

/// The one text a literal constructor is given for the value: a string's own text, decoded, and any
/// other scalar, list or object as it is written. `null` has none, since it is the `Option`'s.
fn literal_text(model: &Model, value_id: ValueId) -> Option<String> {
  let value = model.value(value_id);
  match value.kind() {
    ValueKind::String(text) => Some(text.to_owned()),
    ValueKind::Bool(flag) => Some(if flag { "true" } else { "false" }.to_owned()),
    ValueKind::Char(ch) => Some(ch.to_string()),
    ValueKind::Int(int) => {
      // smear reads `0x10` and `"16"` as one `id`, which its digits spell.
      let id = matches!(
        model.ty(value.ty()).kind(),
        TyKind::Named(named) if named.def() == model.builtins().id()
      );
      let written = (!id).then(|| one_number(int.text())).flatten();
      written
        .or_else(|| number::decimal(int))
        .or_else(|| one_number(int.text()))
    }
    ValueKind::Float(float) => {
      one_number(float.text()).or_else(|| Some(format!("{:?}", float.to_f64())))
    }
    ValueKind::Enum(enum_ref) => Some(model.member(enum_ref.value()).name().to_owned()),
    ValueKind::Literal(literal) => match literal.kind() {
      LiteralKind::String => {
        let mut text = String::new();
        decode_string_value_to_string(literal.text().as_bytes(), &mut text).ok()?;
        Some(text)
      }
      LiteralKind::Boolean
      | LiteralKind::Char
      | LiteralKind::Int
      | LiteralKind::Float
      | LiteralKind::Enum
      | LiteralKind::List
      | LiteralKind::Set
      | LiteralKind::Map
      | LiteralKind::Object => Some(literal.text().to_owned()),
      _ => None,
    },
    _ => None,
  }
}

/// `text`, how a number is written, when it is one number. That of a number that operators computed is
/// their expression, `1 << 10`, which no constructor reads.
fn one_number(text: &str) -> Option<String> {
  let digits = text.strip_prefix('-').unwrap_or(text);
  let mut last = None;
  let alone = digits.starts_with(|first: char| first.is_ascii_digit())
    && digits.chars().all(|char| {
      let exponent = matches!(char, '+' | '-') && matches!(last, Some('e' | 'E'));
      last = Some(char);
      exponent || char.is_ascii_alphanumeric() || matches!(char, '_' | '.')
    });
  alone.then(|| text.to_owned())
}

/// Direct AST constructors avoiding `parse_quote!` reparsing of arbitrarily large child expressions.
fn option_none_expr() -> Expr {
  parse_quote!(::core::option::Option::None)
}

/// The path to `variant` of vitrina's `Presence`.
fn presence_path(cx: &GenCx<'_, '_>, variant: &str) -> Path {
  let mut path = cx.options().vitrina();
  for name in ["Presence", variant] {
    path = path_append_ident(path, Ident::new(name, Span::call_site()));
  }
  path
}

/// `variant` of vitrina's `Presence`, which holds no value.
fn presence_expr(cx: &GenCx<'_, '_>, variant: &str) -> Expr {
  expr_path(presence_path(cx, variant))
}

fn ident_expr(ident: Ident) -> Expr {
  let mut segments = Punctuated::new();
  segments.push(PathSegment::from(ident));
  expr_path(Path {
    leading_colon: None,
    segments,
  })
}

fn expr_path(path: Path) -> Expr {
  Expr::Path(ExprPath {
    attrs: Vec::new(),
    qself: None,
    path,
  })
}

fn path_append_ident(mut path: Path, ident: Ident) -> Path {
  path.segments.push(PathSegment::from(ident));
  path
}

fn path_with_turbofish_member(mut path: Path, type_args: Vec<Type>, member: Ident) -> Path {
  if !type_args.is_empty()
    && let Some(last) = path.segments.last_mut()
  {
    last.arguments = PathArguments::AngleBracketed(AngleBracketedGenericArguments {
      colon2_token: Some(Default::default()),
      lt_token: Default::default(),
      args: type_args.into_iter().map(GenericArgument::Type).collect(),
      gt_token: Default::default(),
    });
  }
  path.segments.push(PathSegment::from(member));
  path
}

fn expr_call(func: Path, args: Vec<Expr>) -> Expr {
  let mut punctuated: Punctuated<Expr, Token![,]> = Punctuated::new();
  for arg in args {
    punctuated.push(arg);
  }
  Expr::Call(ExprCall {
    attrs: Vec::new(),
    func: Box::new(expr_path(func)),
    paren_token: Default::default(),
    args: punctuated,
  })
}

fn expr_method_call(receiver: Expr, method: Ident, args: Vec<Expr>) -> Expr {
  let mut punctuated: Punctuated<Expr, Token![,]> = Punctuated::new();
  for arg in args {
    punctuated.push(arg);
  }
  Expr::MethodCall(ExprMethodCall {
    attrs: Vec::new(),
    receiver: Box::new(receiver),
    dot_token: Default::default(),
    method,
    turbofish: None,
    paren_token: Default::default(),
    args: punctuated,
  })
}

fn expr_array(elems: Vec<Expr>) -> Expr {
  let mut punctuated: Punctuated<Expr, Token![,]> = Punctuated::new();
  for elem in elems {
    punctuated.push(elem);
  }
  Expr::Array(ExprArray {
    attrs: Vec::new(),
    bracket_token: Default::default(),
    elems: punctuated,
  })
}

fn expr_tuple(elems: Vec<Expr>) -> Expr {
  let mut punctuated: Punctuated<Expr, Token![,]> = Punctuated::new();
  for elem in elems {
    punctuated.push(elem);
  }
  Expr::Tuple(ExprTuple {
    attrs: Vec::new(),
    paren_token: Default::default(),
    elems: punctuated,
  })
}

/// Wraps an expression touching a deprecated member without reparsing `expr`.
fn expr_allow_deprecated(expr: Expr) -> Expr {
  let allow_attr: Attribute = parse_quote!(#[allow(deprecated)]);
  let ident = Ident::new("value", Span::call_site());
  let local = Stmt::Local(Local {
    attrs: vec![allow_attr],
    modifiers: Default::default(),
    let_token: Default::default(),
    pat: Pat::Ident(PatIdent {
      attrs: Vec::new(),
      by_ref: None,
      mutability: None,
      ident: ident.clone(),
      subpat: None,
    }),
    init: Some(LocalInit {
      eq_token: Default::default(),
      expr: Box::new(expr),
      diverge: None,
    }),
    semi_token: Default::default(),
  });
  Expr::Block(ExprBlock {
    attrs: Vec::new(),
    label: None,
    block: Block {
      brace_token: Default::default(),
      stmts: vec![local, Stmt::Expr(ident_expr(ident), None)],
    },
  })
}

/// `smear::codegen::unlowered-value` at `at`: a value the primitive does not hold.
fn out_of_range(at: Location) -> Refused {
  let kind = DiagnosticKind::UnloweredValue;
  Refused::report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message("this value does not fit the target Rust primitive")
      .help("adjust the default value, change the Rust type, or supply `@rust(default: \"…\")`")
      .build(),
  )
}

/// `smear::codegen::unlowered-value` at `at`: an input object literal needs the builder `method`,
/// which a method-name collision dropped.
fn dropped_builder(at: Location, method: &str) -> Refused {
  let kind = DiagnosticKind::UnloweredValue;
  Refused::report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "cannot lower this input object value because builder `{method}` was dropped by a method \
         name collision"
      ))
      .help(
        "rename the colliding field with `@rust(name: \"…\")`, or supply the field's default with \
         `@rust(default: \"…\")`",
      )
      .build(),
  )
}

/// Whether `value` holds a literal kept as written at a type that names a type parameter, which no
/// Rust expression of the generic item gives.
pub(crate) fn holds_literal_at_param(model: &Model, value: ValueId) -> bool {
  let mut stack = vec![value];
  while let Some(id) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    let value = model.value(id);
    match value.kind() {
      ValueKind::Literal(_) if !model.ty(value.ty()).is_closed() => return true,
      ValueKind::List(held) | ValueKind::Set(held) => stack.extend(held.iter().copied()),
      ValueKind::Map(held) => stack.extend(held.iter().flat_map(|&(key, held)| [key, held])),
      ValueKind::Object(held) => stack.extend(held.iter().map(|entry| entry.value())),
      ValueKind::Variant(held) => stack.extend(held.value()),
      _ => {}
    }
  }
  false
}

/// `smear::codegen::unlowered-value` at the literal `at` of `def`, whose item another crate holds.
fn value_elsewhere(cx: &GenCx<'_, '_>, def: DefId, at: Location) -> Refused {
  let path = cx
    .path_to(def)
    .map(|path| compact(&path.to_token_stream().to_string()))
    .unwrap_or_default();
  let kind = DiagnosticKind::UnloweredValue;
  Refused::report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "this default builds a value of `{}`, whose item is elsewhere, at `{path}`: this release \
         builds values of the items it writes",
        cx.model().def(def).name()
      ))
      .help("leave the default out, and set the value in Rust")
      .build(),
  )
}

/// `smear::codegen::unlowered-value` at `value_id`, with the help its kind of value needs.
fn unlowered_value(model: &Model, value_id: ValueId) -> Refused {
  let value = model.value(value_id);
  let kind = DiagnosticKind::UnloweredValue;
  let (message, help) = match value.kind() {
    ValueKind::Literal(_) if !model.ty(value.ty()).is_closed() => (
      "this default inside a generic definition has no single Rust expression for every type \
       argument",
      "supply the field's default with `@rust(default: \"…\")` using an expression valid for \
       every type argument",
    ),
    ValueKind::Literal(_) => (
      "this literal has no Rust expression in this release",
      "record a literal constructor with `@rust(literal: \"…\")` beside the scalar's `@extern`, or \
       supply the field's default with `@rust(default: \"…\")`",
    ),
    _ => (
      "this value has no Rust expression at its Rust type",
      "supply the field's default with `@rust(default: \"…\")`",
    ),
  };
  Refused::report(
    Diagnostic::builder(kind.code(), value.location())
      .severity(kind.severity())
      .message(message)
      .help(help)
      .build(),
  )
}

/// `smear::codegen::unsupported` at `at`.
fn unsupported(at: Location, message: &'static str) -> Refused {
  let kind = DiagnosticKind::Unsupported;
  Refused::report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .build(),
  )
}

#[cfg(test)]
mod tests;
