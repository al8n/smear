//! Union value coercion (U3), nested `Variant` rows, flattened union membership, and union
//! helpers for constants, D8 defaults, and D10 generic-default exemptions (§4.5, §4.7).
//!
//! Every traversal here uses explicit heap stacks (zero recursion) and caches flattened unions and
//! operator-expression operand scans by model/node ids so plain GraphQL programs pay zero cost.

use std::{
  borrow::Cow,
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use tokora::diagnostic::Location;

use crate::graphqlx::{
  code::DiagnosticKind,
  diagnostic::{Diagnostic, Excerpt},
  id::{DefId, Sym, TyId, TypeExprId, dense},
  model::{BinaryOp, DefKind, IntPrimitive, ModelBuilder, Primitive, Shape, TypeParamRef, UnaryOp},
  raw::{
    FloatSpelling, FloatSuffixKind, IntSpelling, RawBinary, RawKind, RawNode, RawPath, RawTree,
    RawType, RawTypeKind, RawTypedObject, RawUnary,
  },
  resolve::{
    ConstantLookup, NonZeroAlias, ParamName, Position, Request, Resolved, Root, Segment, Wanted,
  },
  types::Stop,
};

use super::{
  Base, Budget, CloseVariantTask, Coercion, Count, FloatBase, Making, Mode, NullForbid, Refused,
  Site, Task, Why,
  constant::{ConstState, ConstValKind, NullableTy, PlanStop},
  defaults::{DefaultNode, MissingDefaultHit},
  typed::HeadProbe,
  unbuilt_count,
};

/// Maximum number of union member names listed in a no-match help message.
const MAX_HELP_MEMBERS: usize = 8;

/// One nesting step from an enclosing union to the written member chosen at that level.
#[derive(Clone, Copy)]
pub(super) struct VariantStep {
  /// The chosen member type at this level (nullable), under the enclosing union's type arguments.
  pub(super) member_ty: TyId,
  /// Zero-based index of the chosen member among the enclosing union's `Def::union_members()`.
  pub(super) index: u32,
}

/// One node in the parent-link path arena of [`FlatUnion`].
#[derive(Clone, Copy)]
pub(super) struct PathNode {
  /// Parent node index in [`FlatUnion::nodes`], or `u32::MAX` for a direct member of the root.
  parent: u32,
  /// Chosen member type and index at this nesting level.
  step: VariantStep,
}

/// One flattened member (leaf or intermediate union) of a closed union, pointing at the tip of its
/// parent-linked path in [`FlatUnion::nodes`].
#[derive(Clone, Copy)]
pub(super) struct FlatMember {
  /// The member's type (nullable).
  pub(super) ty: TyId,
  /// Index of the deepest [`PathNode`] in [`FlatUnion::nodes`] reaching this member.
  pub(super) path_tip: u32,
  /// Number of [`VariantStep`]s from the root union to this member.
  pub(super) path_len: u32,
}

/// Flattened view of one closed union type, cached in [`UnionState`].
pub(super) struct FlatUnion {
  /// Deduplicated non-union leaf members in flattened declaration order.
  pub(super) leaves: Vec<FlatMember>,
  /// Deduplicated intermediate non-cyclic union members in flattened declaration order.
  pub(super) sub_unions: Vec<FlatMember>,
  /// Shared parent-link arena of [`PathNode`]s (one node per traversed member edge).
  pub(super) nodes: Vec<PathNode>,
  /// Whether `leaves` is non-empty and every flattened leaf fits an input position.
  pub(super) all_input: bool,
}

impl FlatUnion {
  /// Reconstructs the [`VariantStep`] path (outermost to innermost) for `member`.
  pub(super) fn path(&self, member: FlatMember) -> Vec<VariantStep> {
    let mut out = Vec::with_capacity(member.path_len as usize);
    let mut cursor = member.path_tip;
    while cursor != u32::MAX {
      let Some(&node) = self.nodes.get(cursor as usize) else {
        break;
      };
      out.push(node.step);
      cursor = node.parent;
    }
    out.reverse();
    out
  }
}

/// Category inferred for an operator application without suffixed operands (U3, §4.7).
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum ExprCat {
  Int,
  Float,
  Bool,
}

/// Result of scanning an operator application's operands once for union matching (U3, RN7, DC18,
/// DC31, 2S4).
#[derive(Clone, Copy)]
pub(super) enum ExprUnionScan {
  /// Every suffixed/typed operand agreed on this nullable primitive type.
  Suffixed(TyId),
  /// Two suffixed/typed operands disagreed (DC31): `invalid-operand` at `second_node`.
  Disagree {
    first_ty: TyId,
    first_node: u32,
    second_ty: TyId,
    second_node: u32,
  },
  /// No suffixed/typed operand; every operand and operator agreed on this category.
  Category(ExprCat),
  /// Operands or operators were invalid or mixed incompatible categories.
  MixedOrNone,
}

/// Memoized union member choice for copying an evaluated constant `ConstVal` into a closed union.
#[derive(Clone, Copy)]
pub(super) enum ConstUnionPick {
  AlreadyVariant {
    member: TyId,
    index: u32,
    inner: u32,
  },
  Wrapped {
    flat_idx: usize,
    member: FlatMember,
  },
  Ambiguous,
  NoMatch,
}

/// Key for memoized constant copy plans in [`UnionState::const_copy_plans`].
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct ConstPlanKey {
  pub(super) val_idx: u32,
  pub(super) ty: TyId,
  pub(super) leans: bool,
  pub(super) in_union: bool,
  pub(super) judged: bool,
}

/// Lazily populated union caches held on [`Coercion`]. Zero allocations for plain GraphQL.
#[derive(Default)]
pub(super) struct UnionState {
  /// Cyclic union definitions (never flattened), computed lazily on first nested union.
  cyclic: Option<BTreeSet<DefId>>,
  /// Cached flattened views of closed union types, indexed by `flattened_index`.
  pub(super) flattened: Vec<FlatUnion>,
  /// Map from nullable closed union `TyId` to index in `flattened`.
  flattened_index: BTreeMap<TyId, usize>,
  /// Cached operand scans for operator expressions, keyed by `(root_node, env_ty)`.
  expr_scans: BTreeMap<(u32, Option<TyId>), ExprUnionScan>,
  /// Memoized union member picks for copying evaluated constants into closed unions, keyed by
  /// `(val_idx, nullable_union_ty, leans)`.
  pub(super) const_union_picks: BTreeMap<(u32, TyId, bool), ConstUnionPick>,
  /// Memoized constant copy plans for union trials & nested union copying.
  pub(super) const_copy_plans: BTreeMap<ConstPlanKey, super::constant::CopyPlan>,
}

/// What a typed form or bare path matched inside a flattened union (U3 Step 1).
pub(super) enum TypedTarget {
  /// Exact ascription `T == U`.
  ExactSelf,
  /// Intermediate union member `Inner` (path in `flat`).
  SubUnion(FlatMember),
  /// Direct flattened leaf member `T` (path in `flat`).
  Leaf(FlatMember),
  /// Object type implementing a unique interface leaf member (when `leans`).
  Interface {
    leaf: FlatMember,
    obj_def: DefId,
    nullable_impl: TyId,
    non_null_impl: TyId,
  },
  /// Matched more than one interface member of the union.
  AmbiguousInterfaces(Vec<TyId>),
  /// Matched nothing in the union.
  NoMatch,
}

/// Outcome of matching a bare object body `{ … }` against a closed union (for `TypedObject` naming
/// `ExactSelf` or a `SubUnion`, U3 Step 1 -> Steps 2–3).
pub(super) enum UnionObjectMatch {
  Object {
    steps: Vec<VariantStep>,
    obj_def: DefId,
    obj_ty: TyId,
  },
  Kept {
    steps: Vec<VariantStep>,
    leaf_ty: TyId,
  },
  Ambiguous {
    union_ty: TyId,
    tied: Vec<TyId>,
  },
  NoMatch {
    flat_idx: usize,
    union_ty: TyId,
  },
}

/// Outcome of matching a constant value against a closed union (`plan_const_copy` /
/// `make_constant_use` / `eval_const_ref_to_val`).
pub(super) enum ConstUnionMatch {
  /// The constant value is already a `ConstValKind::Variant` belonging to `union_ty`.
  AlreadyVariant {
    member: TyId,
    index: u32,
    inner: u32,
  },
  /// The constant value fits a member reached by `steps` whose final member type is `member_ty`.
  Wrapped {
    steps: Vec<VariantStep>,
    member_ty: TyId,
  },
  /// Matched multiple members (tie).
  Ambiguous,
  /// Matched no member.
  NoMatch,
}

/// How [`Coercion::eval_tree_to_const_val`] should evaluate the selected union member payload.
pub(super) enum ConstEvalUnionTarget {
  /// Evaluate the current node directly against `target_ty`.
  Node,
  /// Evaluate the current node directly as a custom-scalar (`Base::Kept`) literal after consuming
  /// a `TypedObject` union, sub-union, or scalar head.
  KeptLiteral,
  /// Evaluate the inner node of a `RawKind::Typed` ascription with its non-null obligation.
  TypedInner { node: u32, forbid_null: bool },
  /// Evaluate the fields of a `RawKind::TypedObject` against input object `def`.
  TypedObject { def: DefId, first: u32 },
}

/// Result of [`Coercion::pick_union_member_for_const_eval`].
pub(super) struct ConstEvalUnionPick {
  pub(super) steps: Vec<VariantStep>,
  pub(super) target_ty: TyId,
  pub(super) target: ConstEvalUnionTarget,
}

impl Coercion<'_, '_, '_> {
  /// Whether `def` is a union definition lying on a membership cycle (directly or relayed through
  /// generic union type parameters), computed lazily once.
  pub(super) fn is_cyclic_union(&mut self, def: DefId) -> bool {
    let cyclic = self
      .unions
      .cyclic
      .get_or_insert_with(|| crate::graphqlx::implement::cyclic_unions_of(&*self.builder));
    cyclic.contains(&def)
  }

  /// Whether closed type `ty` fits an input position (no `Object` or `Interface` anywhere inside
  /// lists, collections, or flattened unions). Iterative, zero recursion.
  fn closed_ty_fits_input(&self, root: TyId) -> bool {
    let builder: &ModelBuilder = &*self.builder;
    let mut stack: Vec<TyId> = vec![root];
    while let Some(ty) = stack.pop() {
      match builder.ty_shape(ty) {
        Some(Shape::List(elem)) => stack.push(elem),
        Some(Shape::Named(def)) => {
          if builder.def_collection(def).is_some() {
            stack.extend_from_slice(builder.ty_args(ty));
          } else {
            match builder.def_kind(def) {
              Some(DefKind::Object | DefKind::Interface) => return false,
              Some(_) => {}
              None => return false,
            }
          }
        }
        Some(Shape::Param(_) | Shape::Unresolved) | None => return false,
      }
    }
    true
  }

  /// Returns the cached index into `self.unions.flattened` for closed union type `union_ty`,
  /// flattening nested non-cyclic unions iteratively on first demand using a parent-link arena
  /// (O(edges) memory) and expanding each instantiated union at most once.
  pub(super) fn flat_union(
    &mut self,
    union_ty: TyId,
    charged: bool,
    library: bool,
  ) -> Result<Option<usize>, Stop> {
    let Some(Shape::Named(root_def)) = self.builder.ty_shape(union_ty) else {
      return Ok(None);
    };
    if self.builder.def_kind(root_def) != Some(DefKind::Union) || !self.builder.ty_closed(union_ty)
    {
      return Ok(None);
    }
    let root_nullable = self.nullable(union_ty, root_def);
    if let Some(&idx) = self.unions.flattened_index.get(&root_nullable) {
      return Ok(Some(idx));
    }
    if self.is_cyclic_union(root_def) {
      let idx = self.unions.flattened.len();
      self.unions.flattened.push(FlatUnion {
        leaves: Vec::new(),
        sub_unions: Vec::new(),
        nodes: Vec::new(),
        all_input: false,
      });
      self.unions.flattened_index.insert(root_nullable, idx);
      return Ok(Some(idx));
    }

    enum FlattenItem {
      Union {
        ty: TyId,
        def: DefId,
        parent: u32,
        depth: u32,
      },
      Leaf {
        ty: TyId,
        tip: u32,
        len: u32,
      },
    }
    let mut leaves: Vec<FlatMember> = Vec::new();
    let mut sub_unions: Vec<FlatMember> = Vec::new();
    let mut nodes: Vec<PathNode> = Vec::new();
    let mut seen_leaves: BTreeSet<TyId> = BTreeSet::new();
    let mut seen_subs: BTreeSet<TyId> = BTreeSet::new();
    let mut expanded: BTreeSet<TyId> = BTreeSet::new();
    let mut stack: Vec<FlattenItem> = vec![FlattenItem::Union {
      ty: root_nullable,
      def: root_def,
      parent: u32::MAX,
      depth: 0,
    }];
    while let Some(item) = stack.pop() {
      match item {
        FlattenItem::Leaf { ty, tip, len } => {
          if seen_leaves.insert(ty) {
            leaves.push(FlatMember {
              ty,
              path_tip: tip,
              path_len: len,
            });
          }
        }
        FlattenItem::Union {
          ty: cur_ty,
          def: cur_def,
          parent,
          depth,
        } => {
          if depth > 0 && seen_subs.insert(cur_ty) {
            sub_unions.push(FlatMember {
              ty: cur_ty,
              path_tip: parent,
              path_len: depth,
            });
          }
          if !expanded.insert(cur_ty) {
            continue;
          }
          let raw_members: Vec<TypeExprId> = self.builder.def_union_members(cur_def).to_vec();
          let mut children: Vec<FlattenItem> = Vec::with_capacity(raw_members.len());
          let next_depth = depth.saturating_add(1);
          for (index, member_te) in raw_members.into_iter().enumerate() {
            if charged && !self.charge(1) {
              return Err(Stop::Steps);
            }
            let Some(m_ty) = self.builder.occurrence(member_te).and_then(|occ| occ.ty) else {
              continue;
            };
            if matches!(self.builder.ty_shape(m_ty), Some(Shape::Unresolved) | None) {
              continue;
            }
            let rebuilt = if self.builder.ty_closed(m_ty) {
              m_ty
            } else {
              match self.rebuilt(m_ty, cur_ty, cur_def, library)? {
                Some(built) => built,
                None => continue,
              }
            };
            if !self.builder.ty_closed(rebuilt)
              || matches!(
                self.builder.ty_shape(rebuilt),
                Some(Shape::Unresolved) | None
              )
            {
              continue;
            }
            let m_nullable = self.builder.intern_nullness(rebuilt, false);
            if let Some(Shape::Named(sub_def)) = self.builder.ty_shape(m_nullable)
              && self.builder.def_kind(sub_def) == Some(DefKind::Union)
            {
              if !self.is_cyclic_union(sub_def) && !expanded.contains(&m_nullable) {
                let node_idx = dense(nodes.len());
                nodes.push(PathNode {
                  parent,
                  step: VariantStep {
                    member_ty: m_nullable,
                    index: dense(index),
                  },
                });
                children.push(FlattenItem::Union {
                  ty: m_nullable,
                  def: sub_def,
                  parent: node_idx,
                  depth: next_depth,
                });
              }
            } else if !seen_leaves.contains(&m_nullable) {
              let node_idx = dense(nodes.len());
              nodes.push(PathNode {
                parent,
                step: VariantStep {
                  member_ty: m_nullable,
                  index: dense(index),
                },
              });
              children.push(FlattenItem::Leaf {
                ty: m_nullable,
                tip: node_idx,
                len: next_depth,
              });
            }
          }
          for child in children.into_iter().rev() {
            stack.push(child);
          }
        }
      }
    }

    let all_input = !leaves.is_empty()
      && leaves
        .iter()
        .all(|leaf: &FlatMember| self.closed_ty_fits_input(leaf.ty));
    let idx = self.unions.flattened.len();
    self.unions.flattened.push(FlatUnion {
      leaves,
      sub_unions,
      nodes,
      all_input,
    });
    self.unions.flattened_index.insert(root_nullable, idx);
    Ok(Some(idx))
  }

  /// Whether closed type `ty` is a `DefKind::Union` that takes values in a position with `leans`.
  /// Non-empty closed unions always take values when `leans` is true; in `!leans` positions, only
  /// unions whose flattened members are all input types take values (leaving output unions as
  /// `Class::NoValue` for `MemberTypeKind`, matching GraphQL). Enforces the step budget whenever
  /// `charged` is true.
  pub(super) fn union_takes_value(
    &mut self,
    ty: TyId,
    leans: bool,
    charged: bool,
    library: bool,
  ) -> Result<bool, Stop> {
    let Some(Shape::Named(def)) = self.builder.ty_shape(ty) else {
      return Ok(false);
    };
    if self.builder.def_kind(def) != Some(DefKind::Union) || !self.builder.ty_closed(ty) {
      return Ok(false);
    }
    match self.flat_union(ty, charged, library)? {
      Some(idx) => {
        let flat = &self.unions.flattened[idx];
        Ok(!flat.leaves.is_empty() && (leans || flat.all_input))
      }
      None => Ok(false),
    }
  }

  /// Whether `root_node` effectively evaluates to `null` at nullable field type `field_ty`
  /// (direct `null`, transparent nullable typed form `T(null)` matching `field_ty`, or a
  /// non-colliding constant reference evaluating to `ConstValKind::Null`). Used by OneOf checks
  /// across counting, constant evaluation, and writing so every path agrees on the 1-row refusal.
  pub(super) fn node_evaluates_to_null(
    &mut self,
    root_node: u32,
    field_ty: TyId,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
  ) -> bool {
    let library = tree.source < self.supplied;
    let mut cur = root_node;
    loop {
      let Some(raw) = self.raw.nodes.get(cur as usize).copied() else {
        return false;
      };
      match raw.kind {
        RawKind::Null => return true,
        RawKind::Typed(raw_type) => {
          let Ok(Some(t_ty)) = self.resolve_raw_type_silent(raw_type, tree, env, library) else {
            return false;
          };
          if self.builder.ty_non_null(t_ty) || !self.same_nullable(t_ty, field_ty) {
            return false;
          }
          let inner = cur.saturating_add(1);
          if inner <= cur {
            return false;
          }
          cur = inner;
        }
        RawKind::Path(row) => {
          if self.constants.is_none() {
            return false;
          }
          let ConstantLookup::Found(const_def) = self.lookup_constant(row, tree) else {
            return false;
          };
          let (const_ty, is_null) = {
            let Some(constants) = self.constants.as_ref() else {
              return false;
            };
            let Some(idx) = constants.index_of(const_def) else {
              return false;
            };
            let cty = constants.entries[idx].ty;
            let null = matches!(
              constants.entries[idx].state,
              ConstState::Ready(v)
                if matches!(constants.vals.get(v as usize).map(|val| val.kind), Some(ConstValKind::Null))
            );
            (cty, null)
          };
          if !is_null {
            return false;
          }
          if matches!(
            self.builder.ty_shape(field_ty),
            Some(Shape::Named(d)) if self.builder.def_kind(d) == Some(DefKind::Union)
          ) && !const_ty.is_some_and(|ct| self.same_nullable(ct, field_ty))
          {
            return false;
          }
          return matches!(
            self.constant_enum_collision(row, field_ty, !library, library),
            Ok(None)
          );
        }
        _ => return false,
      }
    }
  }

  /// Looks up the nullable `TyId` of an intrinsic primitive materialized in `core`.
  fn find_primitive_ty(&mut self, wanted: Primitive) -> Option<TyId> {
    let def = self
      .primitives
      .iter()
      .find(|&&(p, _): &&(Primitive, DefId)| p == wanted)
      .map(|&(_, def)| def)?;
    Some(self.builder.intern_named(def, &[], false))
  }

  /// Scans an operator application (`Unary` / `Binary`) iteratively left-to-right (zero recursion,
  /// `2^17`-safe) to classify it for union matching (U3, RN7, DC18, DC31). Cached by `(root_node,
  /// env_ty)` so each expression is scanned at most once across all union member trials.
  pub(super) fn scan_expr_for_union(
    &mut self,
    root_node: u32,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
    charged: bool,
  ) -> Result<ExprUnionScan, Stop> {
    let env_key = env.map(|(t, _)| t);
    if let Some(&cached) = self.unions.expr_scans.get(&(root_node, env_key)) {
      return Ok(cached);
    }
    let library = tree.source < self.supplied;
    let mut stack: Vec<u32> = vec![root_node];
    let mut first_suffixed: Option<(TyId, u32)> = None;
    let mut saw_int = false;
    let mut saw_float = false;
    let mut saw_bool = false;
    let mut requires_int = false;
    let mut requires_num = false;
    let mut saw_bad = false;

    while let Some(node) = stack.pop() {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
        saw_bad = true;
        continue;
      };
      match raw.kind {
        RawKind::Unary(idx) => {
          let Some(RawUnary { op, .. }) = self.raw.unaries.get(idx as usize).copied() else {
            saw_bad = true;
            continue;
          };
          match op {
            UnaryOp::Neg => requires_num = true,
            UnaryOp::Not => {}
          }
          stack.push(node.saturating_add(1));
        }
        RawKind::Binary(idx) => {
          let Some(RawBinary { op, .. }) = self.raw.binaries.get(idx as usize).copied() else {
            saw_bad = true;
            continue;
          };
          let lhs = node.saturating_add(1);
          let rhs = self
            .raw
            .nodes
            .get(lhs as usize)
            .map_or(raw.after, |n: &RawNode| n.after);
          match op {
            // DC18: shift RHS is always `u32` (a position of its own) and never types the outer
            // expression or triggers a DC31 suffix conflict.
            BinaryOp::Shl | BinaryOp::Shr => {
              requires_int = true;
              stack.push(lhs);
            }
            BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor => {
              requires_int = true;
              if rhs < raw.after {
                stack.push(rhs);
              }
              stack.push(lhs);
            }
            BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul | BinaryOp::Div | BinaryOp::Rem => {
              requires_num = true;
              if rhs < raw.after {
                stack.push(rhs);
              }
              stack.push(lhs);
            }
          }
        }
        RawKind::Int(IntSpelling { suffix_len, .. }) => {
          if suffix_len > 0 {
            if let Some(prim) = self.int_suffix(node, tree.source, suffix_len)
              && let Some(prim_ty) = self.find_primitive_ty(Primitive::Int(prim))
            {
              match first_suffixed {
                None => first_suffixed = Some((prim_ty, node)),
                Some((first_ty, first_node)) if first_ty != prim_ty => {
                  let ans = ExprUnionScan::Disagree {
                    first_ty,
                    first_node,
                    second_ty: prim_ty,
                    second_node: node,
                  };
                  self.unions.expr_scans.insert((root_node, env_key), ans);
                  return Ok(ans);
                }
                Some(_) => {}
              }
            } else {
              saw_bad = true;
            }
          } else {
            saw_int = true;
          }
        }
        RawKind::Float(FloatSpelling { suffix, .. }) => {
          if let Some(suffix) = suffix {
            let prim = match suffix {
              FloatSuffixKind::F32 => Primitive::F32,
              FloatSuffixKind::F64 => Primitive::F64,
            };
            if let Some(prim_ty) = self.find_primitive_ty(prim) {
              match first_suffixed {
                None => first_suffixed = Some((prim_ty, node)),
                Some((first_ty, first_node)) if first_ty != prim_ty => {
                  let ans = ExprUnionScan::Disagree {
                    first_ty,
                    first_node,
                    second_ty: prim_ty,
                    second_node: node,
                  };
                  self.unions.expr_scans.insert((root_node, env_key), ans);
                  return Ok(ans);
                }
                Some(_) => {}
              }
            } else {
              saw_bad = true;
            }
          } else {
            saw_float = true;
          }
        }
        RawKind::Boolean(_) => {
          saw_bool = true;
        }
        RawKind::Path(row) => {
          // §4.7:954: a constant is an operand by its value and names no member here.
          match self.lookup_constant(row, tree) {
            ConstantLookup::Found(const_def) => {
              let kind = self.constants.as_ref().and_then(|c| {
                let idx = c.index_of(const_def)?;
                match c.entries[idx].state {
                  ConstState::Ready(v) => Some(c.vals[v as usize].kind),
                  ConstState::Pending | ConstState::Cyclic | ConstState::LimitExceeded => None,
                }
              });
              match kind {
                Some(ConstValKind::Int { .. }) => saw_int = true,
                Some(ConstValKind::Float { .. }) => saw_float = true,
                Some(ConstValKind::Bool(_)) => saw_bool = true,
                Some(ConstValKind::Unresolved) | None => {}
                Some(_) => saw_bad = true,
              }
            }
            ConstantLookup::Ambiguous(_) | ConstantLookup::NotConstant => {
              saw_bad = true;
            }
          }
        }
        RawKind::Typed(raw_type) => {
          if let Some(t_ty) = self.resolve_raw_type_silent(raw_type, tree, env, library)? {
            let t_nullable = self.builder.intern_nullness(t_ty, false);
            let op_compatible = match self.builder.ty_shape(t_nullable) {
              Some(Shape::Named(def)) => self
                .base(def, t_nullable, false)
                .and_then(super::expr::ExprTarget::from_base)
                .is_some(),
              _ => false,
            };
            if op_compatible {
              match first_suffixed {
                None => first_suffixed = Some((t_nullable, node)),
                Some((first_ty, first_node)) if first_ty != t_nullable => {
                  let ans = ExprUnionScan::Disagree {
                    first_ty,
                    first_node,
                    second_ty: t_nullable,
                    second_node: node,
                  };
                  self.unions.expr_scans.insert((root_node, env_key), ans);
                  return Ok(ans);
                }
                Some(_) => {}
              }
            } else {
              saw_bad = true;
            }
          } else {
            saw_bad = true;
          }
        }
        RawKind::Refused => {}
        _ => saw_bad = true,
      }
    }

    let ans = if let Some((suff_ty, _)) = first_suffixed {
      ExprUnionScan::Suffixed(suff_ty)
    } else if saw_bad {
      ExprUnionScan::MixedOrNone
    } else if saw_bool {
      if saw_int || saw_float || requires_int || requires_num {
        ExprUnionScan::MixedOrNone
      } else {
        ExprUnionScan::Category(ExprCat::Bool)
      }
    } else if saw_float {
      if requires_int || (saw_int && !self.types.options().integer_operands_in_floats()) {
        ExprUnionScan::MixedOrNone
      } else {
        ExprUnionScan::Category(ExprCat::Float)
      }
    } else if saw_int || requires_int {
      ExprUnionScan::Category(ExprCat::Int)
    } else {
      ExprUnionScan::MixedOrNone
    };

    self.unions.expr_scans.insert((root_node, env_key), ans);
    Ok(ans)
  }

  /// Resolves the prefix `segments[..len-1]` of a qualified path silently, returning the target
  /// `DefId` if it names an enum (directly or through a bare type alias).
  fn resolve_prefix_enum_silent(&mut self, path: RawPath, tree: RawTree) -> Option<DefId> {
    path.written?;
    let all = self.raw.path_segments(path);
    if all.len() < 2 {
      return None;
    }
    let prefix_segs = &all[..all.len() - 1];
    let builder: &ModelBuilder = &*self.builder;
    let segments: Vec<Segment<'_>> = prefix_segs
      .iter()
      .map(|&(sym, span)| Segment {
        name: builder.spelling(sym),
        at: Location::new(tree.source, span),
      })
      .collect();
    let one: [ParamName<'_>; 1];
    let params: &[ParamName<'_>] = match (path.param, all.first()) {
      (Some(index), Some(&(first, _))) => {
        one = [ParamName {
          spelling: builder.spelling(first),
          index,
        }];
        &one
      }
      _ => &[],
    };
    let request = Request {
      module: tree.module,
      source: crate::graphqlx::id::SourceId::new(tree.source),
      wanted: Wanted::Type,
      position: Position::Type,
      params,
    };
    let resolved = self
      .scopes
      .resolve_segments_silent(builder, &request, path.root, &segments);
    match resolved {
      Resolved::Def(def) if self.builder.def_kind(def) == Some(DefKind::Enum) => Some(def),
      Resolved::Def(def) if self.builder.def_kind(def) == Some(DefKind::Alias) => {
        let ty = self.resolve_def_silent_in_coerce(def, &[], false)?;
        match self.builder.ty_shape(ty) {
          Some(Shape::Named(target)) if self.builder.def_kind(target) == Some(DefKind::Enum) => {
            Some(target)
          }
          _ => None,
        }
      }
      _ => None,
    }
  }

  /// Silently resolves a bare or qualified member path (`= A`, `= pkg::A`, or type parameter `= A`
  /// under `env`) to `(Option<DefId>, TyId)` (nullable `TyId`, and `Some(DefId)` when a bare
  /// definition needs instantiation in `Mode::Written`).
  pub(super) fn resolve_union_member_path_silent(
    &mut self,
    row: u32,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
  ) -> Option<(Option<DefId>, TyId)> {
    match self.resolve_raw_path_silent(row, tree, Wanted::Type) {
      Resolved::Def(def) => {
        let ty = self.resolve_def_silent_in_coerce(def, &[], false)?;
        Some((Some(def), self.builder.intern_nullness(ty, false)))
      }
      Resolved::NonZero(NonZeroAlias {
        non_zero,
        primitive,
      }) => {
        let prim_ty = self.builder.intern_named(primitive, &[], false);
        let ty = self.builder.intern_named(non_zero, &[prim_ty], false);
        Some((None, ty))
      }
      Resolved::Param(index) => {
        let (env_ty, owner) = env?;
        if tree.owner != Some(owner) || !self.is_named(env_ty, owner) {
          return None;
        }
        let arg = self.builder.ty_args(env_ty).get(index as usize).copied()?;
        Some((None, self.builder.intern_nullness(arg, false)))
      }
      Resolved::Module(_) | Resolved::Unresolved => None,
    }
  }

  /// Matches a resolved type `t_ty` against flattened union `flat_idx` (`union_ty`) for U3 Step 1
  /// (exact ascription, intermediate union, leaf member, or object implementing an interface
  /// member when `leans`), charging one step per candidate scanned when `charged` is true.
  pub(super) fn match_typed_against_union(
    &mut self,
    t_ty: TyId,
    union_ty: TyId,
    flat_idx: usize,
    leans: bool,
    charged: bool,
  ) -> Result<TypedTarget, Stop> {
    if self.same_nullable(t_ty, union_ty) {
      return Ok(TypedTarget::ExactSelf);
    }
    let sub_len = self.unions.flattened[flat_idx].sub_unions.len();
    for i in 0..sub_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let sub = self.unions.flattened[flat_idx].sub_unions[i];
      if self.same_nullable(t_ty, sub.ty) {
        return Ok(TypedTarget::SubUnion(sub));
      }
    }
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      if self.same_nullable(t_ty, leaf.ty) {
        return Ok(TypedTarget::Leaf(leaf));
      }
    }
    if leans {
      let mut matched: Vec<(FlatMember, DefId, TyId, TyId)> = Vec::new();
      for i in 0..leaf_len {
        if charged && !self.charge(1) {
          return Err(Stop::Steps);
        }
        let leaf = self.unions.flattened[flat_idx].leaves[i];
        if matches!(
          self.builder.ty_shape(leaf.ty),
          Some(Shape::Named(d)) if self.builder.def_kind(d) == Some(DefKind::Interface)
        ) && let Some((obj_def, nullable_impl, non_null_impl)) =
          self.check_interface_impl(t_ty, leaf.ty)
        {
          matched.push((leaf, obj_def, nullable_impl, non_null_impl));
        }
      }
      match matched.len() {
        0 => {}
        1 => {
          let (leaf, obj_def, nullable_impl, non_null_impl) = matched[0];
          return Ok(TypedTarget::Interface {
            leaf,
            obj_def,
            nullable_impl,
            non_null_impl,
          });
        }
        _ => {
          return Ok(TypedTarget::AmbiguousInterfaces(
            matched.into_iter().map(|(leaf, ..)| leaf.ty).collect(),
          ));
        }
      }
    }
    Ok(TypedTarget::NoMatch)
  }

  /// Matches a bare object body `{ … }` against closed union `target_union` (U3 Step 2 exact
  /// objects, then Step 3 custom scalars outside a block), charging per leaf examined.
  pub(super) fn match_object_against_union(
    &mut self,
    target_union: TyId,
    in_block: bool,
    leans: bool,
    charged: bool,
    library: bool,
  ) -> Result<UnionObjectMatch, Stop> {
    let Some(flat_idx) = self.flat_union(target_union, charged, library)? else {
      return Ok(UnionObjectMatch::NoMatch {
        flat_idx: usize::MAX,
        union_ty: target_union,
      });
    };
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    let mut objs: Vec<(FlatMember, DefId)> = Vec::new();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      if let Some(Shape::Named(d)) = self.builder.ty_shape(leaf.ty)
        && let Some(Base::Object(obj_def)) = self.base(d, leaf.ty, leans)
      {
        objs.push((leaf, obj_def));
      }
    }
    match objs.len() {
      1 => {
        let (leaf, obj_def) = objs[0];
        let steps = self.unions.flattened[flat_idx].path(leaf);
        return Ok(UnionObjectMatch::Object {
          steps,
          obj_def,
          obj_ty: self.non_null_of_nullable(leaf.ty),
        });
      }
      n if n > 1 => {
        let tied = objs.into_iter().map(|(leaf, _)| leaf.ty).collect();
        return Ok(UnionObjectMatch::Ambiguous {
          union_ty: target_union,
          tied,
        });
      }
      _ => {}
    }
    if !in_block {
      let kept = self.kept_scalar_leaves(flat_idx, charged)?;
      match kept.len() {
        1 => {
          let leaf = kept[0];
          let steps = self.unions.flattened[flat_idx].path(leaf);
          return Ok(UnionObjectMatch::Kept {
            steps,
            leaf_ty: self.non_null_of_nullable(leaf.ty),
          });
        }
        n if n > 1 => {
          let tied = kept.into_iter().map(|leaf| leaf.ty).collect();
          return Ok(UnionObjectMatch::Ambiguous {
            union_ty: target_union,
            tied,
          });
        }
        _ => {}
      }
    }
    Ok(UnionObjectMatch::NoMatch {
      flat_idx,
      union_ty: target_union,
    })
  }

  /// Finds every enum leaf of `flat_idx` declaring value `name_sym`, charging per leaf scanned.
  fn find_bare_enum_leaves(
    &mut self,
    flat_idx: usize,
    name_sym: Sym,
    charged: bool,
  ) -> Result<Vec<(FlatMember, DefId)>, Stop> {
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    let mut out: Vec<(FlatMember, DefId)> = Vec::new();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      if let Some(Shape::Named(enum_def)) = self.builder.ty_shape(leaf.ty)
        && self.builder.def_kind(enum_def) == Some(DefKind::Enum)
        && self.members.contains_key(&(enum_def, name_sym))
      {
        out.push((leaf, enum_def));
      }
    }
    Ok(out)
  }

  /// Finds the leaf of `flat_idx` naming enum `enum_def`, charging per leaf scanned.
  fn find_enum_leaf(
    &mut self,
    flat_idx: usize,
    enum_def: DefId,
    charged: bool,
  ) -> Result<Option<FlatMember>, Stop> {
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      if matches!(self.builder.ty_shape(leaf.ty), Some(Shape::Named(d)) if d == enum_def) {
        return Ok(Some(leaf));
      }
    }
    Ok(None)
  }

  /// Finds the Step-2 exact sub-union or leaf match for a constant of type `const_ty`, charging
  /// per candidate examined.
  fn find_const_ty_member(
    &mut self,
    flat_idx: usize,
    const_ty: TyId,
    charged: bool,
  ) -> Result<Option<FlatMember>, Stop> {
    let sub_len = self.unions.flattened[flat_idx].sub_unions.len();
    for i in 0..sub_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let sub = self.unions.flattened[flat_idx].sub_unions[i];
      if self.same_nullable(const_ty, sub.ty) {
        return Ok(Some(sub));
      }
    }
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      if self.same_nullable(const_ty, leaf.ty) {
        return Ok(Some(leaf));
      }
    }
    Ok(None)
  }

  /// Finds all leaves of `flat_idx` fitting operator expression scan `scan`, charging per leaf.
  fn match_expr_leaves(
    &mut self,
    flat_idx: usize,
    scan: ExprUnionScan,
    leans: bool,
    charged: bool,
  ) -> Result<Vec<FlatMember>, Stop> {
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    let mut out: Vec<FlatMember> = Vec::new();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      if self.expr_scan_fits_leaf(scan, leaf.ty, leans) {
        out.push(leaf);
      }
    }
    Ok(out)
  }

  /// Finds all aggregate (`List`, `Set`, or `Map`) leaves of `flat_idx` matching `raw_kind`,
  /// charging per leaf scanned.
  pub(super) fn aggregate_candidate_leaves(
    &mut self,
    flat_idx: usize,
    raw_kind: RawKind,
    leans: bool,
    charged: bool,
  ) -> Result<Vec<FlatMember>, Stop> {
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    let mut out: Vec<FlatMember> = Vec::new();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      let matches = match raw_kind {
        RawKind::List => matches!(self.builder.ty_shape(leaf.ty), Some(Shape::List(_))),
        RawKind::Set => matches!(
          self.builder.ty_shape(leaf.ty),
          Some(Shape::Named(d)) if matches!(self.base(d, leaf.ty, leans), Some(Base::Set(_)))
        ),
        RawKind::Map => matches!(
          self.builder.ty_shape(leaf.ty),
          Some(Shape::Named(d)) if matches!(self.base(d, leaf.ty, leans), Some(Base::Map(_)))
        ),
        _ => false,
      };
      if matches {
        out.push(leaf);
      }
    }
    Ok(out)
  }

  /// Iterative AND/OR trial checking whether `root_node` fits `root_member_ty` during U3 aggregate
  /// (list/set/map) matching. Never recurses (even for nested lists of unions), charges
  /// `max_value_steps`, never wraps lone values into lists (U1), never disambiguates by numeric
  /// range or object field names (§4.7:960), never uses `char_from_string` (2N11), and never
  /// matches custom scalar literals inside a block (RN2).
  #[allow(
    clippy::too_many_arguments,
    reason = "trial helper needs node, target type, tree, env, leans, allow_coerce, and charged flags"
  )]
  pub(super) fn node_fits_member(
    &mut self,
    root_node: u32,
    root_member_ty: TyId,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
    leans: bool,
    allow_coerce: bool,
    charged: bool,
  ) -> Result<bool, Stop> {
    enum TrialFrame {
      /// All pairs in `pending` must succeed (conjunction).
      All(Vec<(u32, TyId)>),
      /// At least one leaf in `flat_idx` must succeed for `node` (disjunction, O(1) allocation).
      AnyLeaf {
        node: u32,
        flat_idx: usize,
        next: usize,
      },
    }

    let library = tree.source < self.supplied;
    let mut frames: Vec<TrialFrame> = vec![TrialFrame::All(vec![(root_node, root_member_ty)])];
    let mut last_ok = true;

    loop {
      let Some(top) = frames.last_mut() else {
        return Ok(last_ok);
      };
      let next_pair = match top {
        TrialFrame::All(pending) => {
          if !last_ok {
            frames.pop();
            continue;
          }
          match pending.pop() {
            Some(pair) => pair,
            None => {
              frames.pop();
              last_ok = true;
              continue;
            }
          }
        }
        TrialFrame::AnyLeaf {
          node,
          flat_idx,
          next,
        } => {
          if last_ok {
            frames.pop();
            continue;
          }
          let leaf = self.unions.flattened[*flat_idx].leaves.get(*next).copied();
          match leaf {
            Some(leaf) => {
              *next = next.saturating_add(1);
              last_ok = true;
              let leaf_node = *node;
              let nn = self.non_null_of_nullable(leaf.ty);
              (leaf_node, nn)
            }
            None => {
              frames.pop();
              last_ok = false;
              continue;
            }
          }
        }
      };

      let (node, ty) = next_pair;
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
        last_ok = false;
        continue;
      };
      match raw.kind {
        RawKind::Refused => {
          last_ok = true;
          continue;
        }
        RawKind::Null => {
          last_ok = !self.builder.ty_non_null(ty);
          continue;
        }
        _ => {}
      }

      // Nested union element (e.g. `[Inner]` where `union Inner = i32 | string`).
      if let Some(Shape::Named(u_def)) = self.builder.ty_shape(ty)
        && self.builder.def_kind(u_def) == Some(DefKind::Union)
      {
        let Some(sub_flat_idx) = self.flat_union(ty, charged, library)? else {
          last_ok = false;
          continue;
        };
        match raw.kind {
          RawKind::Typed(raw_type) => {
            let Some(t_ty) = self.resolve_raw_type_silent(raw_type, tree, env, library)? else {
              last_ok = false;
              continue;
            };
            match self.match_typed_against_union(t_ty, ty, sub_flat_idx, leans, charged)? {
              TypedTarget::ExactSelf => {
                frames.push(TrialFrame::All(vec![(node.saturating_add(1), ty)]));
                continue;
              }
              TypedTarget::SubUnion(sub) => {
                let nn = self.non_null_of_nullable(sub.ty);
                frames.push(TrialFrame::All(vec![(node.saturating_add(1), nn)]));
                continue;
              }
              TypedTarget::Leaf(leaf) => {
                let nn = self.non_null_of_nullable(leaf.ty);
                frames.push(TrialFrame::All(vec![(node.saturating_add(1), nn)]));
                continue;
              }
              TypedTarget::Interface { non_null_impl, .. } => {
                frames.push(TrialFrame::All(vec![(
                  node.saturating_add(1),
                  non_null_impl,
                )]));
                continue;
              }
              TypedTarget::AmbiguousInterfaces(_) | TypedTarget::NoMatch => {
                last_ok = false;
                continue;
              }
            }
          }
          RawKind::TypedObject(idx) => {
            let Some(RawTypedObject { ty: raw_type, .. }) =
              self.raw.typed_objects.get(idx as usize).copied()
            else {
              last_ok = false;
              continue;
            };
            let Some(t_ty) = self.resolve_raw_type_silent(raw_type, tree, env, library)? else {
              last_ok = false;
              continue;
            };
            last_ok =
              match self.match_typed_against_union(t_ty, ty, sub_flat_idx, leans, charged)? {
                TypedTarget::Leaf(leaf) => {
                  let nn = self.non_null_of_nullable(leaf.ty);
                  if let Some(Shape::Named(d)) = self.builder.ty_shape(nn) {
                    match self.base(d, nn, leans) {
                      Some(Base::Object(_)) => true,
                      Some(Base::Kept) => self.kept_block_node(node).is_none(),
                      _ => false,
                    }
                  } else {
                    false
                  }
                }
                TypedTarget::Interface { .. } => true,
                TypedTarget::ExactSelf => matches!(
                  self.match_object_against_union(
                    ty,
                    self.kept_block_node(node).is_some(),
                    leans,
                    charged,
                    library
                  )?,
                  UnionObjectMatch::Object { .. } | UnionObjectMatch::Kept { .. }
                ),
                TypedTarget::SubUnion(sub) => matches!(
                  self.match_object_against_union(
                    sub.ty,
                    self.kept_block_node(node).is_some(),
                    leans,
                    charged,
                    library
                  )?,
                  UnionObjectMatch::Object { .. } | UnionObjectMatch::Kept { .. }
                ),
                TypedTarget::AmbiguousInterfaces(_) | TypedTarget::NoMatch => false,
              };
            continue;
          }
          RawKind::Path(row) => {
            if self.constants.is_some() {
              match self.lookup_constant(row, tree) {
                ConstantLookup::Found(const_def) => {
                  if self
                    .constant_enum_collision(row, ty, charged, library)?
                    .is_some()
                  {
                    last_ok = false;
                    continue;
                  }
                  if let Some(const_ty) = self.constant_type(const_def)
                    && (self.same_nullable(const_ty, ty)
                      || self
                        .find_const_ty_member(sub_flat_idx, const_ty, charged)?
                        .is_some())
                  {
                    last_ok = true;
                    continue;
                  }
                  frames.push(TrialFrame::AnyLeaf {
                    node,
                    flat_idx: sub_flat_idx,
                    next: 0,
                  });
                  last_ok = false;
                  continue;
                }
                ConstantLookup::Ambiguous(_) => {
                  last_ok = false;
                  continue;
                }
                ConstantLookup::NotConstant => {}
              }
            }
            let Some(path) = self.raw.paths.get(row as usize).copied() else {
              last_ok = false;
              continue;
            };
            if path.written.is_none() {
              last_ok = false;
              continue;
            }
            let (is_bare, first_sym, last_sym) = {
              let segs = self.raw.path_segments(path);
              let Some(&(first, _)) = segs.first() else {
                last_ok = false;
                continue;
              };
              let Some(&(last, _)) = segs.last() else {
                last_ok = false;
                continue;
              };
              (
                matches!(path.root, Root::Relative) && segs.len() == 1,
                first,
                last,
              )
            };
            if is_bare {
              let enum_matches = self.find_bare_enum_leaves(sub_flat_idx, first_sym, charged)?;
              if leans
                && let Some((_, target_ty)) = self.resolve_union_member_path_silent(row, tree, env)
              {
                let target =
                  self.match_typed_against_union(target_ty, ty, sub_flat_idx, true, charged)?;
                match target {
                  TypedTarget::SubUnion(_)
                  | TypedTarget::Leaf(_)
                  | TypedTarget::Interface { .. } => {
                    // Reject bare member vs enum tie (§4.7:938); otherwise accept member-default
                    // path (D8 and emission enforce `missing-default` when the chosen member lacks
                    // a default).
                    last_ok = enum_matches.is_empty();
                    continue;
                  }
                  TypedTarget::AmbiguousInterfaces(_) => {
                    last_ok = false;
                    continue;
                  }
                  TypedTarget::ExactSelf | TypedTarget::NoMatch => {}
                }
              }
              if enum_matches.len() == 1 {
                last_ok = true;
                continue;
              }
              if enum_matches.len() > 1 {
                last_ok = false;
                continue;
              }
              if allow_coerce && self.kept_block_node(node).is_none() {
                let kept = self.kept_scalar_leaves(sub_flat_idx, charged)?;
                last_ok = kept.len() == 1;
              } else {
                last_ok = false;
              }
              continue;
            }
            // Qualified path against nested union: qualified enum value or leaning member path.
            if let Some(enum_def) = self.resolve_prefix_enum_silent(path, tree)
              && self
                .find_enum_leaf(sub_flat_idx, enum_def, charged)?
                .is_some()
              && self.members.contains_key(&(enum_def, last_sym))
            {
              last_ok = true;
              continue;
            }
            if leans
              && let Some((_, target_ty)) = self.resolve_union_member_path_silent(row, tree, env)
            {
              last_ok = matches!(
                self.match_typed_against_union(target_ty, ty, sub_flat_idx, true, charged)?,
                TypedTarget::SubUnion(_) | TypedTarget::Leaf(_) | TypedTarget::Interface { .. }
              );
            } else {
              last_ok = false;
            }
            continue;
          }
          _ => {}
        }
        frames.push(TrialFrame::AnyLeaf {
          node,
          flat_idx: sub_flat_idx,
          next: 0,
        });
        last_ok = false;
        continue;
      }

      // Typed form against a non-union target type.
      match raw.kind {
        RawKind::Typed(raw_type) => {
          let Some(t_ty) = self.resolve_raw_type_silent(raw_type, tree, env, library)? else {
            last_ok = false;
            continue;
          };
          if self.same_nullable(t_ty, ty) {
            let inner = node.saturating_add(1);
            if self.builder.ty_non_null(t_ty) && matches!(self.kind(inner), RawKind::Null) {
              last_ok = false;
              continue;
            }
            frames.push(TrialFrame::All(vec![(inner, ty)]));
            continue;
          }
          if leans
            && let Some(Shape::Named(iface_def)) = self.builder.ty_shape(ty)
            && self.builder.def_kind(iface_def) == Some(DefKind::Interface)
            && let Some((_, _, non_null_impl)) = self.check_interface_impl(t_ty, ty)
          {
            frames.push(TrialFrame::All(vec![(
              node.saturating_add(1),
              non_null_impl,
            )]));
            continue;
          }
          last_ok = false;
          continue;
        }
        RawKind::TypedObject(idx) => {
          let Some(RawTypedObject { ty: raw_type, .. }) =
            self.raw.typed_objects.get(idx as usize).copied()
          else {
            last_ok = false;
            continue;
          };
          let Some(t_ty) = self.resolve_raw_type_silent(raw_type, tree, env, library)? else {
            last_ok = false;
            continue;
          };
          if self.same_nullable(t_ty, ty) {
            last_ok = if let Some(Shape::Named(d)) = self.builder.ty_shape(ty) {
              match self.base(d, ty, leans) {
                Some(Base::Object(_)) => true,
                Some(Base::Kept) => self.kept_block_node(node).is_none(),
                _ => false,
              }
            } else {
              false
            };
            continue;
          }
          last_ok = if leans
            && let Some(Shape::Named(iface_def)) = self.builder.ty_shape(ty)
            && self.builder.def_kind(iface_def) == Some(DefKind::Interface)
          {
            self.check_interface_impl(t_ty, ty).is_some()
          } else {
            false
          };
          continue;
        }
        _ => {}
      }

      // Constant reference inside an aggregate element.
      if let RawKind::Path(row) = raw.kind
        && let ConstantLookup::Found(const_def) = self.lookup_constant(row, tree)
      {
        let Some(const_ty) = self.constant_type(const_def) else {
          last_ok = false;
          continue;
        };
        if self.same_nullable(const_ty, ty) {
          last_ok = true;
          continue;
        }
        if !allow_coerce {
          last_ok = false;
          continue;
        }
        let root_val = self.constants.as_ref().and_then(|c| {
          let idx = c.index_of(const_def)?;
          match c.entries[idx].state {
            ConstState::Ready(v)
              if !matches!(c.vals[v as usize].kind, ConstValKind::Unresolved) =>
            {
              Some(v)
            }
            _ => None,
          }
        });
        let Some(root_val) = root_val else {
          last_ok = false;
          continue;
        };
        let row_limit = charged.then(|| (self.values.max(), u32::MAX));
        let plan = self
          .plan_const_copy_with_mode(
            root_val,
            ty,
            tree.source,
            row_limit,
            charged,
            true,
            leans,
            true,
          )
          .map_err(|stop| match stop {
            PlanStop::Budget(_) => Stop::Steps,
            PlanStop::Built(limit) => Stop::Built(limit),
          })?;
        last_ok = plan.fits;
        continue;
      }

      // Operator application inside an aggregate element (RN7).
      if matches!(raw.kind, RawKind::Unary(_) | RawKind::Binary(_)) {
        let scan = self.scan_expr_for_union(node, tree, env, charged)?;
        last_ok = self.expr_scan_fits_leaf(scan, ty, leans);
        continue;
      }

      match self.builder.ty_shape(ty) {
        Some(Shape::List(elem)) => {
          if !matches!(raw.kind, RawKind::List) {
            last_ok = false;
            continue;
          }
          let mut pending: Vec<(u32, TyId)> = Vec::new();
          let mut child = node.saturating_add(1);
          while child < raw.after {
            pending.push((child, elem));
            let next = self
              .raw
              .nodes
              .get(child as usize)
              .map_or(raw.after, |n: &RawNode| n.after);
            if next <= child {
              break;
            }
            child = next;
          }
          if !pending.is_empty() {
            frames.push(TrialFrame::All(pending));
          }
          last_ok = true;
        }
        Some(Shape::Named(def)) => match self.base(def, ty, leans) {
          Some(Base::Set(elem)) => {
            if !matches!(raw.kind, RawKind::Set) {
              last_ok = false;
              continue;
            }
            let mut pending: Vec<(u32, TyId)> = Vec::new();
            let mut child = node.saturating_add(1);
            while child < raw.after {
              pending.push((child, elem));
              let next = self
                .raw
                .nodes
                .get(child as usize)
                .map_or(raw.after, |n: &RawNode| n.after);
              if next <= child {
                break;
              }
              child = next;
            }
            if !pending.is_empty() {
              frames.push(TrialFrame::All(pending));
            }
            last_ok = true;
          }
          Some(Base::Map(types)) => {
            if !matches!(raw.kind, RawKind::Map) {
              last_ok = false;
              continue;
            }
            let mut pending: Vec<(u32, TyId)> = Vec::new();
            let mut child = node.saturating_add(1);
            let mut idx: usize = 0;
            while child < raw.after {
              let child_ty = if idx.is_multiple_of(2) {
                types.key
              } else {
                types.value
              };
              pending.push((child, child_ty));
              idx += 1;
              let next = self
                .raw
                .nodes
                .get(child as usize)
                .map_or(raw.after, |n: &RawNode| n.after);
              if next <= child {
                break;
              }
              child = next;
            }
            if !idx.is_multiple_of(2) {
              let _ = pending.pop();
            }
            if !pending.is_empty() {
              frames.push(TrialFrame::All(pending));
            }
            last_ok = true;
          }
          Some(Base::Object(_)) => {
            last_ok = matches!(raw.kind, RawKind::Object(_));
          }
          Some(Base::Interface) => {
            last_ok = if leans
              && let RawKind::Path(row) = raw.kind
              && let Some((_, target_ty)) = self.resolve_union_member_path_silent(row, tree, env)
            {
              self.check_interface_impl(target_ty, ty).is_some()
            } else {
              false
            };
          }
          Some(base) => {
            last_ok = self.scalar_or_path_fits_base(node, raw.kind, base, tree, allow_coerce);
          }
          None => last_ok = false,
        },
        _ => last_ok = false,
      }
    }
  }

  /// Whether an operator scan result `scan` fits a leaf type `leaf_ty` at Step 2 (restricting
  /// candidates to operator-compatible scalar types).
  fn expr_scan_fits_leaf(&self, scan: ExprUnionScan, leaf_ty: TyId, leans: bool) -> bool {
    let Some(Shape::Named(def)) = self.builder.ty_shape(leaf_ty) else {
      return false;
    };
    let Some(base) = self.base(def, leaf_ty, leans) else {
      return false;
    };
    if super::expr::ExprTarget::from_base(base).is_none() {
      return false;
    }
    match scan {
      ExprUnionScan::Suffixed(suff_ty) => self.same_nullable(suff_ty, leaf_ty),
      ExprUnionScan::Category(cat) => matches!(
        (cat, base),
        (ExprCat::Int, Base::Int(_))
          | (ExprCat::Float, Base::Float(_))
          | (ExprCat::Bool, Base::Bool)
      ),
      ExprUnionScan::Disagree { .. } | ExprUnionScan::MixedOrNone => false,
    }
  }

  /// Whether a scalar or non-constant path node fits `base` at Step 2 (`!allow_coerce`) or Step 3
  /// (`allow_coerce`), obeying U3 tables, RN2 (no custom scalar literal inside a block), 2N11 (no
  /// `char_from_string` in unions), and §4.7:960 (no numeric range disambiguation).
  fn scalar_or_path_fits_base(
    &mut self,
    node: u32,
    kind: RawKind,
    base: Base,
    tree: RawTree,
    allow_coerce: bool,
  ) -> bool {
    match (base, kind) {
      // Exact matches (Step 2)
      (Base::Bool, RawKind::Boolean(_)) => true,
      (Base::Char, RawKind::Char(_)) => true,
      (Base::String, RawKind::String) => true,
      (Base::Bytes, RawKind::Bytes) => true,
      (Base::Id, RawKind::Id) => true,
      (Base::Int(range), RawKind::Int(IntSpelling { suffix_len, .. })) => {
        if suffix_len > 0 {
          // Suffixed integer fits ONLY its exact primitive type (never `NonZero`).
          !range.non_zero
            && self.int_suffix(node, tree.source, suffix_len)
              == Some(IntPrimitive::new(range.signed, range.width))
        } else {
          // Unsuffixed integer fits EVERY integer primitive and `NonZero` of one (no range check).
          true
        }
      }
      (Base::Float(FloatBase { single }), RawKind::Float(FloatSpelling { suffix, .. })) => {
        match suffix {
          Some(FloatSuffixKind::F32) => single,
          Some(FloatSuffixKind::F64) => !single,
          None => true,
        }
      }
      (Base::Enum(enum_def), RawKind::Path(row)) => {
        let Some(path) = self.raw.paths.get(row as usize).copied() else {
          return false;
        };
        if path.written.is_none() {
          return false;
        }
        let segments = self.raw.path_segments(path);
        let Some(&(last, _)) = segments.last() else {
          return false;
        };
        if matches!(path.root, Root::Relative) && segments.len() == 1 {
          self.members.contains_key(&(enum_def, last))
        } else if segments.len() >= 2 {
          self.resolve_prefix_enum_silent(path, tree) == Some(enum_def)
            && self.members.contains_key(&(enum_def, last))
        } else {
          false
        }
      }
      // Coercion matches (Step 3 only)
      (Base::Float(_), RawKind::Int(IntSpelling { suffix_len: 0, .. })) if allow_coerce => true,
      (Base::Id, RawKind::Int(IntSpelling { suffix_len: 0, .. }) | RawKind::String)
        if allow_coerce =>
      {
        true
      }
      (Base::Bytes, RawKind::String) if allow_coerce => true,
      // RN2: custom scalar takes any literal outside a block, and none inside one.
      (Base::Kept, _) if allow_coerce && self.kept_block_node(node).is_none() => true,
      _ => false,
    }
  }

  /// Checks whether `base` fits `node` at Step 2 (exact) or Step 3 (coerced), for non-aggregate,
  /// non-path, non-expr, non-typed leaf nodes, charging one step per leaf scanned.
  #[allow(
    clippy::too_many_arguments,
    reason = "simple leaf matcher needs node, kind, flat_idx, tree, leans, allow_coerce, and charged flags"
  )]
  fn leaf_matches_simple(
    &mut self,
    node: u32,
    kind: RawKind,
    flat_idx: usize,
    tree: RawTree,
    leans: bool,
    allow_coerce: bool,
    charged: bool,
  ) -> Result<Vec<FlatMember>, Stop> {
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    let mut out: Vec<FlatMember> = Vec::new();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      let Some(Shape::Named(def)) = self.builder.ty_shape(leaf.ty) else {
        continue;
      };
      let Some(base) = self.base(def, leaf.ty, leans) else {
        continue;
      };
      let fits = match (base, kind) {
        (Base::Object(_), RawKind::Object(_)) => !allow_coerce,
        _ => self.scalar_or_path_fits_base(node, kind, base, tree, allow_coerce),
      };
      if fits {
        out.push(leaf);
      }
    }
    Ok(out)
  }

  /// Coerces `making` against closed union type `union_ty` during `make()`, BEFORE pushing any
  /// `ValueRow`.
  pub(super) fn make_union(&mut self, making: Making, union_ty: TyId) {
    let Making {
      node,
      tree,
      mode,
      typed: outer_typed,
      typed_span,
      null_forbid,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;

    // Lowering already refused this node.
    if matches!(raw.kind, RawKind::Refused) {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      return;
    }

    // Step 0: `null`.
    if matches!(raw.kind, RawKind::Null) {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      if self.builder.ty_non_null(union_ty) {
        self.refuse(
          Refused {
            node,
            why: Why::Null,
          },
          tree,
          Some(union_ty),
          mode,
        );
      } else {
        match null_forbid {
          NullForbid::Allow => self.builder.set_null(id),
          NullForbid::NonNull => {
            self.refuse(
              Refused {
                node,
                why: Why::Null,
              },
              tree,
              Some(union_ty),
              mode,
            );
          }
          NullForbid::OneOf(def) => {
            self.refuse(
              Refused {
                node,
                why: Why::OneOfNull(def),
              },
              tree,
              Some(union_ty),
              mode,
            );
          }
        }
      }
      return;
    }

    // Flatten union (charging steps if written in supplied package).
    let flat_idx = match self.flat_union(union_ty, mode.written() && !library, library) {
      Ok(Some(idx)) => idx,
      Ok(None) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.literal(id, node, tree);
        self.path(id, raw.kind);
        return;
      }
      Err(stop) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          let message = self.stopped(stop, "checking this union value takes");
          self.limit(at, stop, message);
        }
        return;
      }
    };

    match raw.kind {
      RawKind::Typed(raw_type) => {
        self.make_union_typed(making, union_ty, flat_idx, raw_type);
      }
      RawKind::TypedObject(idx) => {
        self.make_union_typed_object(making, union_ty, flat_idx, idx);
      }
      RawKind::Path(row) => {
        self.make_union_path(making, union_ty, flat_idx, row);
      }
      RawKind::Unary(_) | RawKind::Binary(_) => {
        self.make_union_expr(making, union_ty, flat_idx);
      }
      RawKind::List | RawKind::Set | RawKind::Map => {
        self.make_union_aggregate(making, union_ty, flat_idx);
      }
      _ => {
        self.make_union_simple(making, union_ty, flat_idx);
      }
    }
  }

  /// Pushes a chain of `Variant` rows for `steps` (and an optional trailing interface `Variant`
  /// for `iface_impl`) in pre-order, attaching `outer_typed` to the outermost row and optional
  /// `second_typed` to the second row (or returning it for the inner value if there is only one
  /// `Variant` row).
  #[allow(
    clippy::too_many_arguments,
    reason = "variant chain builder needs location, mode, node, outer union type, steps, optional interface impl, and optional TypeExprIds"
  )]
  fn push_variant_chain(
    &mut self,
    at: Location,
    mode: Mode,
    node: u32,
    union_ty: TyId,
    steps: &[VariantStep],
    iface_impl: Option<TyId>,
    outer_typed: Option<TypeExprId>,
    mut second_typed: Option<TypeExprId>,
    has_inner: bool,
  ) -> Option<TypeExprId> {
    let total = steps
      .len()
      .saturating_add(usize::from(iface_impl.is_some()));
    let mut pending_outer = outer_typed;
    let mut cur_ty = union_ty;
    for (pos, &step) in steps.iter().enumerate() {
      let is_last = pos + 1 == total;
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, cur_ty);
      if let Some(te) = pending_outer.take() {
        self.builder.set_value_typed(id, te);
      } else if pos > 0
        && let Some(te) = second_typed.take()
      {
        self.builder.set_value_typed(id, te);
      }
      if pos == 0 && !has_inner {
        self.path(id, self.kind(node));
      }
      if is_last && !has_inner {
        self
          .builder
          .set_variant(id, step.member_ty, Some(step.index), None);
      } else {
        let from = self.items.len();
        self.stack.push(Task::CloseVariant(CloseVariantTask {
          variant: id,
          member: step.member_ty,
          index: Some(step.index),
          from,
        }));
      }
      cur_ty = self.non_null_of_nullable(step.member_ty);
    }
    if let Some(nullable_impl) = iface_impl {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, cur_ty);
      if let Some(te) = pending_outer.take() {
        self.builder.set_value_typed(id, te);
      } else if !steps.is_empty()
        && let Some(te) = second_typed.take()
      {
        self.builder.set_value_typed(id, te);
      }
      if !has_inner {
        self.builder.set_variant(id, nullable_impl, None, None);
      } else {
        let from = self.items.len();
        self.stack.push(Task::CloseVariant(CloseVariantTask {
          variant: id,
          member: nullable_impl,
          index: None,
          from,
        }));
      }
    }
    second_typed
  }

  /// Handles `RawKind::Typed(raw_type)` (`T(v)`) against closed union `union_ty` during `make()`.
  fn make_union_typed(&mut self, making: Making, union_ty: TyId, flat_idx: usize, raw_type: u32) {
    let Making {
      node,
      tree,
      mode,
      env,
      typed: outer_typed,
      typed_span,
      null_forbid,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;
    let inner = node.saturating_add(1);

    let (my_te, resolved_ty) = if mode.written() && outer_typed.is_none() {
      match self.materialize_raw_type(raw_type, tree, None) {
        Some((te, rty)) => (Some(te), rty),
        None => (None, None),
      }
    } else {
      match self.resolve_raw_type_silent(raw_type, tree, env, library) {
        Ok(Some(rty)) => (None, Some(rty)),
        Ok(None) => {
          if mode.written() {
            self.report_raw_type_errors(raw_type, tree);
          }
          (None, None)
        }
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "this typed value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      }
    };
    let row_te = outer_typed.or(my_te);

    let Some(t_ty) = resolved_ty else {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      return;
    };
    if !self.builder.ty_closed(t_ty) {
      if mode.written() && outer_typed.is_some() {
        let _ = self.judge_raw_type_unretained(raw_type, tree, None);
      }
      self.tree_saw_open_typed = true;
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      self.literal(id, node, tree);
      return;
    }

    let charged = mode.written() && !library;
    let target =
      match self.match_typed_against_union(t_ty, union_ty, flat_idx, mode.leans(), charged) {
        Ok(target) => target,
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = row_te {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      };
    match target {
      TypedTarget::ExactSelf => {
        if mode.written() && outer_typed.is_some() {
          let _ = self.judge_raw_type_unretained(raw_type, tree, None);
        }
        let next_forbid =
          if self.builder.ty_non_null(t_ty) && matches!(null_forbid, NullForbid::Allow) {
            NullForbid::NonNull
          } else {
            null_forbid
          };
        self.stack.push(Task::Make(Making {
          node: inner,
          ty: Some(union_ty),
          tree,
          mode,
          env,
          typed: row_te,
          typed_span: Some(span),
          null_forbid: next_forbid,
        }));
      }
      TypedTarget::SubUnion(target) | TypedTarget::Leaf(target) => {
        let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(target);
        let extra = dense(steps.len().saturating_sub(1));
        if extra > 0
          && mode.written()
          && !library
          && let Err(budget) = self.charge_rows(extra)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = row_te {
            self.builder.set_value_typed(id, te);
          }
          self.lone_limit(at, budget);
          return;
        }
        let second_te = if outer_typed.is_some() && mode.written() {
          self
            .materialize_raw_type(raw_type, tree, None)
            .map(|(te, _)| te)
        } else {
          None
        };
        let inner_te = self.push_variant_chain(
          at, mode, node, union_ty, &steps, None, row_te, second_te, true,
        );
        let target_nn = self.non_null_of_nullable(target.ty);
        self.stack.push(Task::Make(Making {
          node: inner,
          ty: Some(target_nn),
          tree,
          mode,
          env,
          typed: inner_te,
          typed_span: None,
          null_forbid: NullForbid::Allow,
        }));
      }
      TypedTarget::Interface {
        leaf,
        nullable_impl,
        non_null_impl,
        ..
      } => {
        let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
        // `steps.len() + 1` variant rows; lowering paid 1 for `Typed` and 1 for `inner`.
        let extra = dense(steps.len());
        if extra > 0
          && mode.written()
          && !library
          && let Err(budget) = self.charge_rows(extra)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = row_te {
            self.builder.set_value_typed(id, te);
          }
          self.lone_limit(at, budget);
          return;
        }
        let second_te = if outer_typed.is_some() && mode.written() {
          self
            .materialize_raw_type(raw_type, tree, None)
            .map(|(te, _)| te)
        } else {
          None
        };
        let inner_te = self.push_variant_chain(
          at,
          mode,
          node,
          union_ty,
          &steps,
          Some(nullable_impl),
          row_te,
          second_te,
          true,
        );
        self.stack.push(Task::Make(Making {
          node: inner,
          ty: Some(non_null_impl),
          tree,
          mode,
          env,
          typed: inner_te,
          typed_span: None,
          null_forbid: NullForbid::Allow,
        }));
      }
      TypedTarget::AmbiguousInterfaces(ifaces) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = row_te {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          self.report_ambiguous_union(at, node, union_ty, &ifaces, mode, None);
        }
      }
      TypedTarget::NoMatch => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = row_te {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          self.report_union_typed_mismatch(at, t_ty, union_ty, flat_idx, mode);
        }
      }
    }
  }

  /// Handles `RawKind::TypedObject(idx)` (`T { … }`) against closed union `union_ty` during
  /// `make()`.
  fn make_union_typed_object(&mut self, making: Making, union_ty: TyId, flat_idx: usize, idx: u32) {
    let Making {
      node,
      tree,
      mode,
      env,
      typed: outer_typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let Some(RawTypedObject {
      ty: raw_type,
      fields: first,
    }) = self.raw.typed_objects.get(idx as usize).copied()
    else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;

    // DC26 head probe when written.
    if mode.written() && outer_typed.is_none() {
      let probe = self.probe_typed_object_head(raw_type, tree);
      match probe {
        HeadProbe::Constant | HeadProbe::Module => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          let help = self.dc26_union_help(raw_type, tree, flat_idx, &probe);
          let head_text = self
            .raw
            .raw_types
            .get(raw_type as usize)
            .map_or(&[][..], |rt: &RawType| self.raw.text(source, rt.span));
          let kind_word = match probe {
            HeadProbe::Constant => "constant",
            HeadProbe::Module => "module",
            _ => "item",
          };
          if let Mode::Written(site) = mode {
            let (code, label) = site.refusal();
            self.reporter.report(
              Diagnostic::builder(code, at)
                .message(format!(
                  "`{}` names a {kind_word}, not a type, so it cannot head a typed object",
                  Excerpt(head_text)
                ))
                .primary_label(label)
                .help(help)
                .build(),
            );
          }
          return;
        }
        HeadProbe::Unresolved => {
          let help = self.dc26_union_help(raw_type, tree, flat_idx, &probe);
          let te = self
            .materialize_raw_type(raw_type, tree, Some(&help))
            .map(|(te, _)| te);
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = te {
            self.builder.set_value_typed(id, te);
          }
          return;
        }
        HeadProbe::Type => {}
      }
    }

    let (my_te, resolved_ty) = if mode.written() && outer_typed.is_none() {
      match self.materialize_raw_type(raw_type, tree, None) {
        Some((te, rty)) => (Some(te), rty),
        None => (None, None),
      }
    } else {
      match self.resolve_raw_type_silent(raw_type, tree, env, library) {
        Ok(Some(rty)) => (None, Some(rty)),
        Ok(None) => {
          if mode.written() {
            self.report_raw_type_errors(raw_type, tree);
          }
          (None, None)
        }
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "this typed object takes");
            self.limit(at, stop, message);
          }
          return;
        }
      }
    };
    let row_te = outer_typed.or(my_te);

    let Some(t_ty) = resolved_ty else {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      return;
    };
    if !self.builder.ty_closed(t_ty) {
      if mode.written() && outer_typed.is_some() {
        let _ = self.judge_raw_type_unretained(raw_type, tree, None);
      }
      self.tree_saw_open_typed = true;
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = row_te {
        self.builder.set_value_typed(id, te);
      }
      self.literal(id, node, tree);
      return;
    }

    let charged = mode.written() && !library;
    let target =
      match self.match_typed_against_union(t_ty, union_ty, flat_idx, mode.leans(), charged) {
        Ok(target) => target,
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = row_te {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      };
    match target {
      TypedTarget::Leaf(leaf) => {
        let leaf_nn = self.non_null_of_nullable(leaf.ty);
        let Some(Shape::Named(leaf_def)) = self.builder.ty_shape(leaf_nn) else {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = row_te {
            self.builder.set_value_typed(id, te);
          }
          self.refuse(
            Refused {
              node,
              why: Why::Kind,
            },
            tree,
            Some(leaf_nn),
            mode,
          );
          return;
        };
        match self.base(leaf_def, leaf_nn, mode.leans()) {
          Some(Base::Object(obj_def)) => {
            let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
            let extra = dense(steps.len());
            if extra > 0
              && mode.written()
              && !library
              && let Err(budget) = self.charge_rows(extra)
            {
              let id = self.push(at, mode, node);
              self.builder.set_value_ty(id, union_ty);
              if let Some(te) = row_te {
                self.builder.set_value_typed(id, te);
              }
              self.lone_limit(at, budget);
              return;
            }
            let second_te = if outer_typed.is_some() && mode.written() {
              self
                .materialize_raw_type(raw_type, tree, None)
                .map(|(te, _)| te)
            } else {
              None
            };
            let inner_te = self.push_variant_chain(
              at, mode, node, union_ty, &steps, None, row_te, second_te, true,
            );
            let inner_id = self.push(Location::new(source, raw.span), mode, node);
            self.builder.set_value_ty(inner_id, leaf_nn);
            if let Some(te) = inner_te {
              self.builder.set_value_typed(inner_id, te);
            }
            self.object(
              inner_id,
              Making {
                node,
                ty: Some(leaf_nn),
                tree,
                mode,
                env,
                typed: None,
                typed_span: None,
                null_forbid: NullForbid::Allow,
              },
              obj_def,
              first,
            );
          }
          Some(Base::Kept) => {
            if let Some(block_node) = self.kept_block_node(node) {
              let id = self.push(at, mode, node);
              self.builder.set_value_ty(id, union_ty);
              if let Some(te) = row_te {
                self.builder.set_value_typed(id, te);
              }
              self.refuse(
                Refused {
                  node: block_node,
                  why: Why::BlockForKept,
                },
                tree,
                Some(leaf_nn),
                mode,
              );
              return;
            }
            let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
            let extra = dense(steps.len());
            if extra > 0
              && mode.written()
              && !library
              && let Err(budget) = self.charge_rows(extra)
            {
              let id = self.push(at, mode, node);
              self.builder.set_value_ty(id, union_ty);
              if let Some(te) = row_te {
                self.builder.set_value_typed(id, te);
              }
              self.lone_limit(at, budget);
              return;
            }
            let second_te = if outer_typed.is_some() && mode.written() {
              self
                .materialize_raw_type(raw_type, tree, None)
                .map(|(te, _)| te)
            } else {
              None
            };
            let inner_te = self.push_variant_chain(
              at, mode, node, union_ty, &steps, None, row_te, second_te, true,
            );
            let inner_id = self.push(Location::new(source, raw.span), mode, node);
            self.builder.set_value_ty(inner_id, leaf_nn);
            if let Some(te) = inner_te {
              self.builder.set_value_typed(inner_id, te);
            }
            self.literal(inner_id, node, tree);
          }
          _ => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = row_te {
              self.builder.set_value_typed(id, te);
            }
            self.refuse(
              Refused {
                node,
                why: Why::Kind,
              },
              tree,
              Some(leaf_nn),
              mode,
            );
          }
        }
      }
      TypedTarget::Interface {
        leaf,
        obj_def,
        nullable_impl,
        non_null_impl,
      } => {
        let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
        let extra = dense(steps.len().saturating_add(1));
        if mode.written()
          && !library
          && let Err(budget) = self.charge_rows(extra)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = row_te {
            self.builder.set_value_typed(id, te);
          }
          self.lone_limit(at, budget);
          return;
        }
        let second_te = if outer_typed.is_some() && mode.written() {
          self
            .materialize_raw_type(raw_type, tree, None)
            .map(|(te, _)| te)
        } else {
          None
        };
        let inner_te = self.push_variant_chain(
          at,
          mode,
          node,
          union_ty,
          &steps,
          Some(nullable_impl),
          row_te,
          second_te,
          true,
        );
        let inner_id = self.push(Location::new(source, raw.span), mode, node);
        self.builder.set_value_ty(inner_id, non_null_impl);
        if let Some(te) = inner_te {
          self.builder.set_value_typed(inner_id, te);
        }
        self.object(
          inner_id,
          Making {
            node,
            ty: Some(non_null_impl),
            tree,
            mode,
            env,
            typed: None,
            typed_span: None,
            null_forbid: NullForbid::Allow,
          },
          obj_def,
          first,
        );
      }
      TypedTarget::ExactSelf | TypedTarget::SubUnion(_) => {
        let (mut steps, target_union) = match target {
          TypedTarget::ExactSelf => (Vec::new(), union_ty),
          TypedTarget::SubUnion(sub) => (self.unions.flattened[flat_idx].path(sub), sub.ty),
          _ => unreachable!(),
        };
        let matched = match self.match_object_against_union(
          target_union,
          self.kept_block_node(node).is_some(),
          mode.leans(),
          charged,
          library,
        ) {
          Ok(matched) => matched,
          Err(stop) => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = row_te {
              self.builder.set_value_typed(id, te);
            }
            if mode.written() {
              let message = self.stopped(stop, "checking this union value takes");
              self.limit(at, stop, message);
            }
            return;
          }
        };
        match matched {
          UnionObjectMatch::Object {
            steps: inner_steps,
            obj_def,
            obj_ty,
          } => {
            steps.extend(inner_steps);
            let extra = dense(steps.len());
            if extra > 0
              && mode.written()
              && !library
              && let Err(budget) = self.charge_rows(extra)
            {
              let id = self.push(at, mode, node);
              self.builder.set_value_ty(id, union_ty);
              if let Some(te) = row_te {
                self.builder.set_value_typed(id, te);
              }
              self.lone_limit(at, budget);
              return;
            }
            let second_te = if outer_typed.is_some() && mode.written() {
              self
                .materialize_raw_type(raw_type, tree, None)
                .map(|(te, _)| te)
            } else {
              None
            };
            let inner_te = self.push_variant_chain(
              at, mode, node, union_ty, &steps, None, row_te, second_te, true,
            );
            let inner_id = self.push(Location::new(source, raw.span), mode, node);
            self.builder.set_value_ty(inner_id, obj_ty);
            if let Some(te) = inner_te {
              self.builder.set_value_typed(inner_id, te);
            }
            self.object(
              inner_id,
              Making {
                node,
                ty: Some(obj_ty),
                tree,
                mode,
                env,
                typed: None,
                typed_span: None,
                null_forbid: NullForbid::Allow,
              },
              obj_def,
              first,
            );
          }
          UnionObjectMatch::Kept {
            steps: inner_steps,
            leaf_ty,
          } => {
            steps.extend(inner_steps);
            let extra = dense(steps.len());
            if extra > 0
              && mode.written()
              && !library
              && let Err(budget) = self.charge_rows(extra)
            {
              let id = self.push(at, mode, node);
              self.builder.set_value_ty(id, union_ty);
              if let Some(te) = row_te {
                self.builder.set_value_typed(id, te);
              }
              self.lone_limit(at, budget);
              return;
            }
            let second_te = if outer_typed.is_some() && mode.written() {
              self
                .materialize_raw_type(raw_type, tree, None)
                .map(|(te, _)| te)
            } else {
              None
            };
            let inner_te = self.push_variant_chain(
              at, mode, node, union_ty, &steps, None, row_te, second_te, true,
            );
            let inner_id = self.push(Location::new(source, raw.span), mode, node);
            self.builder.set_value_ty(inner_id, leaf_ty);
            if let Some(te) = inner_te {
              self.builder.set_value_typed(inner_id, te);
            }
            self.literal(inner_id, node, tree);
          }
          UnionObjectMatch::Ambiguous {
            union_ty: target_u,
            tied,
          } => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = row_te {
              self.builder.set_value_typed(id, te);
            }
            if mode.written() {
              self.report_ambiguous_union(at, node, target_u, &tied, mode, None);
            }
          }
          UnionObjectMatch::NoMatch {
            flat_idx: target_flat,
            union_ty: target_u,
          } => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = row_te {
              self.builder.set_value_typed(id, te);
            }
            if target_flat != usize::MAX {
              self.report_union_no_match(at, node, target_u, target_flat, mode, None);
            } else {
              self.refuse(
                Refused {
                  node,
                  why: Why::Kind,
                },
                tree,
                Some(target_u),
                mode,
              );
            }
          }
        }
      }
      TypedTarget::AmbiguousInterfaces(ifaces) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = row_te {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          self.report_ambiguous_union(at, node, union_ty, &ifaces, mode, None);
        }
      }
      TypedTarget::NoMatch => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = row_te {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          self.report_union_typed_mismatch(at, t_ty, union_ty, flat_idx, mode);
        }
      }
    }
  }

  /// DC26 help when a `TypedObject` against a union has a non-type head, checking enum members of
  /// the union for a bare enum-value collision hint.
  fn dc26_union_help(
    &self,
    root_rt: u32,
    tree: RawTree,
    flat_idx: usize,
    probe: &HeadProbe,
  ) -> String {
    if matches!(probe, HeadProbe::Unresolved)
      && let Some(raw_ty) = self.raw.raw_types.get(root_rt as usize).copied()
      && let RawTypeKind::Path(path_row) = raw_ty.kind
      && let Some(path) = self.raw.paths.get(path_row as usize).copied()
      && matches!(path.root, Root::Relative)
      && let &[(sym, _)] = self.raw.path_segments(path)
    {
      for leaf in &self.unions.flattened[flat_idx].leaves {
        if let Some(Shape::Named(enum_def)) = self.builder.ty_shape(leaf.ty)
          && self.builder.def_kind(enum_def) == Some(DefKind::Enum)
          && self.members.contains_key(&(enum_def, sym))
        {
          return self.dc26_help(root_rt, tree, Some(leaf.ty), probe);
        }
      }
    }
    self.dc26_help(root_rt, tree, None, probe)
  }

  /// Handles `RawKind::Path(row)` against closed union `union_ty` during `make()` (constants,
  /// `constant-enum-collision`, leaning member paths `= A`, enum values, and Step 3 custom scalar
  /// fallback).
  fn make_union_path(&mut self, making: Making, union_ty: TyId, flat_idx: usize, row: u32) {
    let Making {
      node,
      tree,
      mode,
      env,
      typed: outer_typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;
    let leans = mode.leans();

    // 1. Check constant lookup FIRST (C2, U3 Step 2/3).
    if self.constants.is_some() {
      match self.lookup_constant(row, tree) {
        ConstantLookup::Found(const_def) => {
          self.make_union_constant(making, union_ty, flat_idx, row, const_def);
          return;
        }
        ConstantLookup::Ambiguous(ambig) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.report_ambiguous_constant_once(row, ambig);
          return;
        }
        ConstantLookup::NotConstant => {}
      }
    }

    let Some(path) = self.raw.paths.get(row as usize).copied() else {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.report_union_no_match(at, node, union_ty, flat_idx, mode, None);
      return;
    };
    if path.written.is_none() {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.path(id, raw.kind);
      return;
    }
    let (seg_len, bare_sym) = {
      let segments = self.raw.path_segments(path);
      let len = segments.len();
      let bare = (matches!(path.root, Root::Relative) && len == 1).then(|| segments[0].0);
      (len, bare)
    };

    let charged = mode.written() && !library;
    if let Some(name_sym) = bare_sym {
      let enum_matches = match self.find_bare_enum_leaves(flat_idx, name_sym, charged) {
        Ok(matches) => matches,
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      };

      // Check member path (for leaning positions, and for `!leans` helpful refusal message).
      let member_resolved = self.resolve_union_member_path_silent(row, tree, env);
      let member_target = match member_resolved {
        Some((bare_def, target_ty)) => {
          match self.match_typed_against_union(target_ty, union_ty, flat_idx, leans, charged) {
            Ok(target) => Some((bare_def, target_ty, target)),
            Err(stop) => {
              let id = self.push(at, mode, node);
              self.builder.set_value_ty(id, union_ty);
              if let Some(te) = outer_typed {
                self.builder.set_value_typed(id, te);
              }
              self.path(id, raw.kind);
              if mode.written() {
                let message = self.stopped(stop, "checking this union value takes");
                self.limit(at, stop, message);
              }
              return;
            }
          }
        }
        None => None,
      };
      let is_valid_member = member_target.as_ref().is_some_and(|(_, _, t)| {
        matches!(
          t,
          TypedTarget::SubUnion(_)
            | TypedTarget::Leaf(_)
            | TypedTarget::Interface { .. }
            | TypedTarget::AmbiguousInterfaces(_)
        )
      });

      if leans && is_valid_member {
        if !enum_matches.is_empty() {
          // §4.7:938 tie between bare member path and member enum value.
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          if mode.written() {
            let Some((_, target_ty, _)) = member_target else {
              return;
            };
            let first_enum = enum_matches[0].1;
            let mut tied: Vec<TyId> = vec![target_ty];
            for &(leaf, _) in &enum_matches {
              tied.push(leaf.ty);
            }
            self.report_ambiguous_union(
              at,
              node,
              union_ty,
              &tied,
              mode,
              Some((target_ty, first_enum, name_sym)),
            );
          }
          return;
        }
        if let Some((bare_def, target_ty, target)) = member_target {
          self.make_union_member_default_path(
            making, union_ty, flat_idx, bare_def, target_ty, target,
          );
          return;
        }
      }

      if enum_matches.len() == 1 {
        let (leaf, enum_def) = enum_matches[0];
        let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
        let extra = dense(steps.len());
        if extra > 0
          && mode.written()
          && !library
          && let Err(budget) = self.charge_rows(extra)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.lone_limit(at, budget);
          return;
        }
        let _ = self.push_variant_chain(
          at,
          mode,
          node,
          union_ty,
          &steps,
          None,
          outer_typed,
          None,
          true,
        );
        let leaf_nn = self.non_null_of_nullable(leaf.ty);
        let inner_id = self.push(Location::new(source, raw.span), mode, node);
        self.builder.set_value_ty(inner_id, leaf_nn);
        self.path(inner_id, raw.kind);
        match self.leaf(Some(inner_id), node, tree, Base::Enum(enum_def), env, false) {
          Ok(ident) => {
            if let Some(last) = self.idents.last_mut() {
              last.ident = ident;
            }
          }
          Err(refused) => self.refuse(refused, tree, Some(leaf_nn), mode),
        }
        return;
      }

      if enum_matches.len() > 1 {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.path(id, raw.kind);
        if mode.written() {
          let tied: Vec<TyId> = enum_matches.iter().map(|&(leaf, _)| leaf.ty).collect();
          self.report_ambiguous_union(at, node, union_ty, &tied, mode, None);
        }
        return;
      }

      // Neither enum nor (in leaning position) member matched at Step 2: try Step 3 custom scalar
      // outside a block (RN2).
      if self.kept_block_node(node).is_none() {
        let kept = match self.kept_scalar_leaves(flat_idx, charged) {
          Ok(kept) => kept,
          Err(stop) => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = outer_typed {
              self.builder.set_value_typed(id, te);
            }
            self.path(id, raw.kind);
            if mode.written() {
              let message = self.stopped(stop, "checking this union value takes");
              self.limit(at, stop, message);
            }
            return;
          }
        };
        if kept.len() == 1 {
          self.emit_simple_leaf(making, union_ty, flat_idx, kept[0]);
          return;
        }
        if kept.len() > 1 {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          if mode.written() {
            let tied: Vec<TyId> = kept.iter().map(|leaf| leaf.ty).collect();
            self.report_ambiguous_union(at, node, union_ty, &tied, mode, None);
          }
          return;
        }
      }

      // No match at all: check if `!leans` wrote a member type's name for §4.5:797 help.
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.path(id, raw.kind);
      let member_hint_ty = if !leans && is_valid_member {
        member_resolved.map(|(_, t)| t)
      } else {
        None
      };
      self.report_union_no_match(at, node, union_ty, flat_idx, mode, member_hint_ty);
      return;
    }

    // Qualified or rooted path (`Enum::VAL` or `pkg::A`).
    if let Some(enum_def) = self.resolve_prefix_enum_silent(path, tree) {
      let leaf = match self.find_enum_leaf(flat_idx, enum_def, charged) {
        Ok(leaf) => leaf,
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      };
      if let Some(leaf) = leaf {
        let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
        let extra = dense(steps.len());
        if extra > 0
          && mode.written()
          && !library
          && let Err(budget) = self.charge_rows(extra)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.lone_limit(at, budget);
          return;
        }
        let _ = self.push_variant_chain(
          at,
          mode,
          node,
          union_ty,
          &steps,
          None,
          outer_typed,
          None,
          true,
        );
        let leaf_nn = self.non_null_of_nullable(leaf.ty);
        let inner_id = self.push(Location::new(source, raw.span), mode, node);
        self.builder.set_value_ty(inner_id, leaf_nn);
        self.path(inner_id, raw.kind);
        match self.leaf(Some(inner_id), node, tree, Base::Enum(enum_def), env, false) {
          Ok(ident) => {
            if let Some(last) = self.idents.last_mut() {
              last.ident = ident;
            }
          }
          Err(refused) => self.refuse(refused, tree, Some(leaf_nn), mode),
        }
        return;
      }
    }

    // Qualified member path in a leaning position (e.g. `~::pkg::A`).
    let member_resolved = self.resolve_union_member_path_silent(row, tree, env);
    let member_target = match member_resolved {
      Some((bare_def, target_ty)) => {
        match self.match_typed_against_union(target_ty, union_ty, flat_idx, leans, charged) {
          Ok(target) => Some((bare_def, target_ty, target)),
          Err(stop) => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = outer_typed {
              self.builder.set_value_typed(id, te);
            }
            self.path(id, raw.kind);
            if mode.written() {
              let message = self.stopped(stop, "checking this union value takes");
              self.limit(at, stop, message);
            }
            return;
          }
        }
      }
      None => None,
    };
    let is_valid_member = member_target.as_ref().is_some_and(|(_, _, t)| {
      matches!(
        t,
        TypedTarget::SubUnion(_)
          | TypedTarget::Leaf(_)
          | TypedTarget::Interface { .. }
          | TypedTarget::AmbiguousInterfaces(_)
      )
    });
    if leans
      && is_valid_member
      && let Some((bare_def, target_ty, target)) = member_target
    {
      self.make_union_member_default_path(making, union_ty, flat_idx, bare_def, target_ty, target);
      return;
    }

    // Unresolved qualified prefix: let `self.prefix` report the resolver error once and stay silent.
    let id = self.push(at, mode, node);
    self.builder.set_value_ty(id, union_ty);
    if let Some(te) = outer_typed {
      self.builder.set_value_typed(id, te);
    }
    self.path(id, raw.kind);
    if mode.written()
      && seg_len >= 2
      && matches!(self.prefix(row, path, tree), Resolved::Unresolved)
    {
      return;
    }
    let member_hint_ty = if !leans && is_valid_member {
      member_resolved.map(|(_, t)| t)
    } else {
      None
    };
    self.report_union_no_match(at, node, union_ty, flat_idx, mode, member_hint_ty);
  }

  /// Emits a bare member default path (`= A`, `= Inner`, or `= Impl`) against closed union
  /// `union_ty` in a leaning position during `make()`, checking D8 `missing-default`.
  fn make_union_member_default_path(
    &mut self,
    making: Making,
    union_ty: TyId,
    flat_idx: usize,
    bare_def: Option<DefId>,
    target_ty: TyId,
    target: TypedTarget,
  ) {
    let Making {
      node,
      tree,
      mode,
      typed: outer_typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;

    if mode.written()
      && let Some(def) = bare_def
      && self.instantiate_bare_in_coerce(def, at).is_none()
    {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.path(id, raw.kind);
      return;
    }

    match target {
      TypedTarget::SubUnion(member) | TypedTarget::Leaf(member) => {
        let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(member);
        let extra = dense(steps.len().saturating_sub(1));
        if extra > 0
          && mode.written()
          && !library
          && let Err(budget) = self.charge_rows(extra)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.lone_limit(at, budget);
          return;
        }
        let non_null_target = self.non_null_of_nullable(target_ty);
        if mode.written() {
          match self.node_has_default(DefaultNode::Ty(non_null_target), !library, library) {
            Ok(true) => {}
            Ok(false) => {
              if let Some(Shape::Named(def)) = self.builder.ty_shape(non_null_target) {
                self.report_missing_default_at_path(at, def, DefaultNode::Ty(non_null_target));
              }
            }
            Err(stop) => {
              let id = self.push(at, mode, node);
              self.builder.set_value_ty(id, union_ty);
              if let Some(te) = outer_typed {
                self.builder.set_value_typed(id, te);
              }
              self.path(id, raw.kind);
              let message = self.stopped(stop, "this default takes");
              self.limit(at, stop, message);
              return;
            }
          }
        }
        let _ = self.push_variant_chain(
          at,
          mode,
          node,
          union_ty,
          &steps,
          None,
          outer_typed,
          None,
          false,
        );
      }
      TypedTarget::Interface {
        leaf,
        obj_def,
        nullable_impl,
        non_null_impl,
      } => {
        let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
        // `steps.len() + 1` variant rows, 1 paid by lowering.
        let extra = dense(steps.len());
        if extra > 0
          && mode.written()
          && !library
          && let Err(budget) = self.charge_rows(extra)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.lone_limit(at, budget);
          return;
        }
        if mode.written() {
          match self.node_has_default(DefaultNode::Ty(non_null_impl), !library, library) {
            Ok(true) => {}
            Ok(false) => {
              self.report_missing_default_at_path(at, obj_def, DefaultNode::Ty(non_null_impl));
            }
            Err(stop) => {
              let id = self.push(at, mode, node);
              self.builder.set_value_ty(id, union_ty);
              if let Some(te) = outer_typed {
                self.builder.set_value_typed(id, te);
              }
              self.path(id, raw.kind);
              let message = self.stopped(stop, "this default takes");
              self.limit(at, stop, message);
              return;
            }
          }
        }
        let _ = self.push_variant_chain(
          at,
          mode,
          node,
          union_ty,
          &steps,
          Some(nullable_impl),
          outer_typed,
          None,
          false,
        );
      }
      TypedTarget::AmbiguousInterfaces(ifaces) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.path(id, raw.kind);
        if mode.written() {
          self.report_ambiguous_union(at, node, union_ty, &ifaces, mode, None);
        }
      }
      TypedTarget::ExactSelf | TypedTarget::NoMatch => {}
    }
  }

  /// Handles a constant path `const_def` against closed union `union_ty` during `make()`.
  fn make_union_constant(
    &mut self,
    making: Making,
    union_ty: TyId,
    flat_idx: usize,
    row: u32,
    const_def: DefId,
  ) {
    let Making {
      node,
      tree,
      mode,
      typed: outer_typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;
    let const_expr =
      crate::graphqlx::model::Expr::Constant(crate::graphqlx::model::ConstantUse::new(const_def));

    let charge_try = mode.written() && !library;

    // 1. Check union half of `constant-enum-collision` BEFORE state/matching.
    match self.constant_enum_collision(row, union_ty, charge_try, library) {
      Ok(Some((enum_def, enum_member, written_sym))) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.path(id, raw.kind);
        self.builder.set_value_expr(id, const_expr);
        if mode.written() {
          self.report_constant_enum_collision(at, const_def, enum_def, enum_member, written_sym);
        }
        return;
      }
      Ok(None) => {}
      Err(stop) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.path(id, raw.kind);
        self.builder.set_value_expr(id, const_expr);
        if mode.written() {
          let message = self.stopped(stop, "checking this union value takes");
          self.limit(at, stop, message);
        }
        return;
      }
    }

    // 2. Check constant state.
    let (const_ty, root_val) = {
      let Some(constants) = self.constants.as_ref() else {
        return;
      };
      let Some(idx) = constants.index_of(const_def) else {
        return;
      };
      let cty = constants.entries[idx].ty;
      let val = match constants.entries[idx].state {
        ConstState::Ready(v)
          if !matches!(constants.vals[v as usize].kind, ConstValKind::Unresolved) =>
        {
          Some(v)
        }
        _ => None,
      };
      (cty, val)
    };
    let (Some(const_ty), Some(root_val)) = (const_ty, root_val) else {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.path(id, raw.kind);
      self.builder.set_value_expr(id, const_expr);
      return;
    };

    // 3. Exact match to `union_ty` itself: copy directly without extra `Variant` wrapper.
    if self.same_nullable(const_ty, union_ty) {
      self.make_constant_use(
        Making {
          ty: Some(union_ty),
          ..making
        },
        row,
        const_def,
      );
      return;
    }

    // 4. Step 2: exact type match against sub-union or leaf.
    let step2_match = match self.find_const_ty_member(flat_idx, const_ty, charge_try) {
      Ok(m) => m,
      Err(stop) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.path(id, raw.kind);
        self.builder.set_value_expr(id, const_expr);
        if mode.written() {
          let message = self.stopped(stop, "checking this union value takes");
          self.limit(at, stop, message);
        }
        return;
      }
    };
    let chosen: Option<FlatMember> = if let Some(m) = step2_match {
      Some(m)
    } else {
      // 5. Step 3: coerce constant by value against each leaf (§4.4, §4.7:957, 2M4, 2N11).
      let leaf_len = self.unions.flattened[flat_idx].leaves.len();
      let mut fits: Vec<FlatMember> = Vec::new();
      for i in 0..leaf_len {
        if charge_try && !self.charge(1) {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          let message = self.stopped(Stop::Steps, "checking this union value takes");
          self.limit(at, Stop::Steps, message);
          return;
        }
        let leaf = self.unions.flattened[flat_idx].leaves[i];
        let leaf_nn = self.non_null_of_nullable(leaf.ty);
        let row_limit = charge_try.then(|| {
          (
            self.values.left().saturating_add(1),
            self.raw.budget.left().saturating_add(1),
          )
        });
        match self.plan_const_copy_with_mode(
          root_val,
          leaf_nn,
          source,
          row_limit,
          charge_try,
          true,
          mode.leans(),
          true,
        ) {
          Ok(plan) if plan.fits => fits.push(leaf),
          Ok(_) => {}
          Err(stop) => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = outer_typed {
              self.builder.set_value_typed(id, te);
            }
            self.path(id, raw.kind);
            self.builder.set_value_expr(id, const_expr);
            if mode.written() {
              match stop {
                PlanStop::Budget(budget) => self.report_const_copy_limit(at, budget),
                PlanStop::Built(limit) => {
                  let s = Stop::Built(limit);
                  let message = self.stopped(s, "this constant's value takes");
                  self.limit(at, s, message);
                }
              }
            }
            return;
          }
        }
      }
      match fits.len() {
        1 => Some(fits[0]),
        0 => None,
        _ => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          if mode.written() {
            let tied: Vec<TyId> = fits.iter().map(|leaf| leaf.ty).collect();
            self.report_ambiguous_union(at, node, union_ty, &tied, mode, None);
          }
          return;
        }
      }
    };

    let Some(target) = chosen else {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.path(id, raw.kind);
      self.builder.set_value_expr(id, const_expr);
      self.report_union_no_match(at, node, union_ty, flat_idx, mode, None);
      return;
    };

    let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(target);
    let target_nn = self.non_null_of_nullable(target.ty);
    // Plan constant copy before emitting any Variant row so combined budget failures stay atomic.
    let enforce_written_budget = mode.written() && !library;
    let row_limit = enforce_written_budget.then(|| {
      (
        self.values.left().saturating_add(1),
        self.raw.budget.left().saturating_add(1),
      )
    });
    let plan = match self.plan_const_copy_with_mode(
      root_val,
      target_nn,
      source,
      row_limit,
      enforce_written_budget,
      false,
      mode.leans(),
      true,
    ) {
      Ok(plan) => plan,
      Err(stop) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.path(id, raw.kind);
        self.builder.set_value_expr(id, const_expr);
        if mode.written() {
          match stop {
            PlanStop::Budget(budget) => self.report_const_copy_limit(at, budget),
            PlanStop::Built(limit) => {
              let s = Stop::Built(limit);
              let message = self.stopped(s, "this constant's value takes");
              self.limit(at, s, message);
            }
          }
        }
        return;
      }
    };
    if mode.written() && !library {
      let variant_rows = dense(steps.len());
      let const_extra = plan.total_rows.saturating_sub(1);
      let combined_extra = variant_rows.saturating_add(const_extra);
      if combined_extra > 0 {
        if self.values.left() < combined_extra {
          let _ = self.charge_rows(combined_extra);
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          self.report_const_copy_limit(at, super::Budget::Steps);
          return;
        }
        if self.raw.budget.left() < combined_extra {
          let _ = self.charge_rows(combined_extra);
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          self.report_const_copy_limit(at, super::Budget::Values);
          return;
        }
        if variant_rows > 0
          && let Err(budget) = self.charge_rows(variant_rows)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.path(id, raw.kind);
          self.builder.set_value_expr(id, const_expr);
          self.report_const_copy_limit(at, budget);
          return;
        }
      }
    }
    let _ = self.push_variant_chain(
      at,
      mode,
      node,
      union_ty,
      &steps,
      None,
      outer_typed,
      None,
      true,
    );
    self.make_constant_use_in_union(
      Making {
        ty: Some(target_nn),
        typed: None,
        typed_span: None,
        null_forbid: NullForbid::Allow,
        ..making
      },
      row,
      const_def,
    );
  }

  /// Handles `RawKind::Unary(_)` / `RawKind::Binary(_)` against closed union `union_ty` during
  /// `make()` (U3, RN7, DC18, DC31, 2S4).
  fn make_union_expr(&mut self, making: Making, union_ty: TyId, flat_idx: usize) {
    let Making {
      node,
      tree,
      mode,
      env,
      typed: outer_typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;
    let scan = match self.scan_expr_for_union(node, tree, env, mode.written() && !library) {
      Ok(scan) => scan,
      Err(stop) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          let message = self.stopped(stop, "checking this expression takes");
          self.limit(at, stop, message);
        }
        return;
      }
    };

    if let ExprUnionScan::Disagree {
      first_ty,
      first_node,
      second_ty,
      second_node,
    } = scan
    {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      if mode.written() {
        self.report_expr_suffix_disagree(tree.source, first_ty, first_node, second_ty, second_node);
      }
      return;
    }

    let charged = mode.written() && !library;
    let matches = match self.match_expr_leaves(flat_idx, scan, mode.leans(), charged) {
      Ok(matches) => matches,
      Err(stop) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          let message = self.stopped(stop, "checking this union value takes");
          self.limit(at, stop, message);
        }
        return;
      }
    };

    let selected = if matches.len() == 1 {
      let leaf = matches[0];
      let leaf_nn = self.non_null_of_nullable(leaf.ty);
      if let Some(Shape::Named(leaf_def)) = self.builder.ty_shape(leaf_nn)
        && let Some(base) = self.base(leaf_def, leaf_nn, mode.leans())
        && super::expr::ExprTarget::from_base(base).is_some()
      {
        Some((leaf, leaf_nn, base))
      } else {
        None
      }
    } else {
      None
    };

    if let Some((leaf, leaf_nn, base)) = selected {
      let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
      let extra = dense(steps.len());
      if extra > 0
        && mode.written()
        && !library
        && let Err(budget) = self.charge_rows(extra)
      {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.lone_limit(at, budget);
        return;
      }
      let _ = self.push_variant_chain(
        at,
        mode,
        node,
        union_ty,
        &steps,
        None,
        outer_typed,
        None,
        true,
      );
      let inner_id = self.push(Location::new(source, raw.span), mode, node);
      self.builder.set_value_ty(inner_id, leaf_nn);
      self.make_expr(
        inner_id,
        Making {
          ty: Some(leaf_nn),
          typed: None,
          typed_span: None,
          null_forbid: NullForbid::Allow,
          ..making
        },
        base,
      );
    } else if matches.len() > 1 {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      if mode.written() {
        let tied: Vec<TyId> = matches.iter().map(|leaf| leaf.ty).collect();
        self.report_ambiguous_union(at, node, union_ty, &tied, mode, None);
      }
    } else {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.report_union_no_match(at, node, union_ty, flat_idx, mode, None);
    }
  }

  /// Handles `RawKind::List`, `RawKind::Set`, or `RawKind::Map` against closed union `union_ty`
  /// during `make()`.
  fn make_union_aggregate(&mut self, making: Making, union_ty: TyId, flat_idx: usize) {
    let Making {
      node,
      tree,
      mode,
      env,
      typed: outer_typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;
    let leans = mode.leans();
    let charge_try = mode.written() && !library;

    let candidates = match self.aggregate_candidate_leaves(flat_idx, raw.kind, leans, charge_try) {
      Ok(candidates) => candidates,
      Err(stop) => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          let message = self.stopped(stop, "checking this union value takes");
          self.limit(at, stop, message);
        }
        return;
      }
    };

    // Step 2: exact element-by-element match.
    let mut matches: Vec<FlatMember> = Vec::new();
    for leaf in &candidates {
      let leaf_nn = self.non_null_of_nullable(leaf.ty);
      match self.node_fits_member(node, leaf_nn, tree, env, leans, false, charge_try) {
        Ok(true) => matches.push(*leaf),
        Ok(false) => {}
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      }
    }

    // Step 3: coerced element-by-element match, plus custom scalar outside a block (RN2).
    if matches.is_empty() {
      for leaf in &candidates {
        let leaf_nn = self.non_null_of_nullable(leaf.ty);
        match self.node_fits_member(node, leaf_nn, tree, env, leans, true, charge_try) {
          Ok(true) => matches.push(*leaf),
          Ok(false) => {}
          Err(stop) => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = outer_typed {
              self.builder.set_value_typed(id, te);
            }
            if mode.written() {
              let message = self.stopped(stop, "checking this union value takes");
              self.limit(at, stop, message);
            }
            return;
          }
        }
      }
      if self.kept_block_node(node).is_none() {
        match self.kept_scalar_leaves(flat_idx, charge_try) {
          Ok(kept) => matches.extend(kept),
          Err(stop) => {
            let id = self.push(at, mode, node);
            self.builder.set_value_ty(id, union_ty);
            if let Some(te) = outer_typed {
              self.builder.set_value_typed(id, te);
            }
            if mode.written() {
              let message = self.stopped(stop, "checking this union value takes");
              self.limit(at, stop, message);
            }
            return;
          }
        }
      }
    }

    match matches.len() {
      1 => {
        let leaf = matches[0];
        let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
        let extra = dense(steps.len());
        if extra > 0
          && mode.written()
          && !library
          && let Err(budget) = self.charge_rows(extra)
        {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          self.lone_limit(at, budget);
          return;
        }
        let _ = self.push_variant_chain(
          at,
          mode,
          node,
          union_ty,
          &steps,
          None,
          outer_typed,
          None,
          true,
        );
        let leaf_nn = self.non_null_of_nullable(leaf.ty);
        self.stack.push(Task::Make(Making {
          node,
          ty: Some(leaf_nn),
          tree,
          mode,
          env,
          typed: None,
          typed_span: None,
          null_forbid: NullForbid::Allow,
        }));
      }
      0 => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.report_union_no_match(at, node, union_ty, flat_idx, mode, None);
      }
      _ => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          let tied: Vec<TyId> = matches.iter().map(|leaf| leaf.ty).collect();
          self.report_ambiguous_union(at, node, union_ty, &tied, mode, None);
        }
      }
    }
  }

  /// Handles scalars and bare object literals against closed union `union_ty` during `make()`.
  fn make_union_simple(&mut self, making: Making, union_ty: TyId, flat_idx: usize) {
    let Making {
      node,
      tree,
      mode,
      typed: outer_typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;
    let leans = mode.leans();

    let charged = mode.written() && !library;
    let mut matches =
      match self.leaf_matches_simple(node, raw.kind, flat_idx, tree, leans, false, charged) {
        Ok(matches) => matches,
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      };
    if matches.is_empty() {
      matches = match self.leaf_matches_simple(node, raw.kind, flat_idx, tree, leans, true, charged)
      {
        Ok(matches) => matches,
        Err(stop) => {
          let id = self.push(at, mode, node);
          self.builder.set_value_ty(id, union_ty);
          if let Some(te) = outer_typed {
            self.builder.set_value_typed(id, te);
          }
          if mode.written() {
            let message = self.stopped(stop, "checking this union value takes");
            self.limit(at, stop, message);
          }
          return;
        }
      };
    }

    match matches.len() {
      1 => self.emit_simple_leaf(making, union_ty, flat_idx, matches[0]),
      0 => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        self.report_union_no_match(at, node, union_ty, flat_idx, mode, None);
      }
      _ => {
        let id = self.push(at, mode, node);
        self.builder.set_value_ty(id, union_ty);
        if let Some(te) = outer_typed {
          self.builder.set_value_typed(id, te);
        }
        if mode.written() {
          let tied: Vec<TyId> = matches.iter().map(|leaf| leaf.ty).collect();
          self.report_ambiguous_union(at, node, union_ty, &tied, mode, None);
        }
      }
    }
  }

  /// Emits `Variant` rows for `leaf` followed by scheduling `node` against `non_null(leaf.ty)`.
  fn emit_simple_leaf(
    &mut self,
    making: Making,
    union_ty: TyId,
    flat_idx: usize,
    leaf: FlatMember,
  ) {
    let Making {
      node,
      tree,
      mode,
      env,
      typed: outer_typed,
      typed_span,
      ..
    } = making;
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return;
    };
    let source = tree.source;
    let span = typed_span.unwrap_or(raw.span);
    let at = Location::new(source, span);
    let library = source < self.supplied;
    let steps: Vec<VariantStep> = self.unions.flattened[flat_idx].path(leaf);
    let extra = dense(steps.len());
    if extra > 0
      && mode.written()
      && !library
      && let Err(budget) = self.charge_rows(extra)
    {
      let id = self.push(at, mode, node);
      self.builder.set_value_ty(id, union_ty);
      if let Some(te) = outer_typed {
        self.builder.set_value_typed(id, te);
      }
      self.lone_limit(at, budget);
      return;
    }
    let _ = self.push_variant_chain(
      at,
      mode,
      node,
      union_ty,
      &steps,
      None,
      outer_typed,
      None,
      true,
    );
    let leaf_nn = self.non_null_of_nullable(leaf.ty);
    self.stack.push(Task::Make(Making {
      node,
      ty: Some(leaf_nn),
      tree,
      mode,
      env,
      typed: None,
      typed_span: None,
      null_forbid: NullForbid::Allow,
    }));
  }

  /// Returns all custom-scalar (`Base::Kept`) leaf members of flattened union `flat_idx`,
  /// charging one step per leaf scanned.
  fn kept_scalar_leaves(
    &mut self,
    flat_idx: usize,
    charged: bool,
  ) -> Result<Vec<FlatMember>, Stop> {
    let leaf_len = self.unions.flattened[flat_idx].leaves.len();
    let mut out: Vec<FlatMember> = Vec::new();
    for i in 0..leaf_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let leaf = self.unions.flattened[flat_idx].leaves[i];
      if self.is_kept_scalar_ty(Some(leaf.ty)) {
        out.push(leaf);
      }
    }
    Ok(out)
  }

  /// Counts and judges `node` against closed union `union_ty` inside `count_node()` (before
  /// adding any rows), matching `make_union` row-for-row so `paid == copied` holds identically.
  #[allow(
    clippy::too_many_arguments,
    reason = "count_union mirrors count_node arguments plus union_ty and root_default"
  )]
  pub(super) fn count_union(
    &mut self,
    node: u32,
    union_ty: TyId,
    charged: bool,
    judged: bool,
    leans: bool,
    forbid_null: bool,
    root_default: Option<DefaultNode>,
  ) -> Result<(), Count> {
    let Some(frame) = self.frames.last().copied() else {
      return Ok(());
    };
    let Some(tree) = self.raw.trees.get(frame.tree as usize).copied() else {
      return Ok(());
    };
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return Ok(());
    };
    let library = !charged;

    if matches!(raw.kind, RawKind::Refused) {
      self.add_rows(1, charged)?;
      return Ok(());
    }
    if matches!(raw.kind, RawKind::Null) {
      self.add_rows(1, charged)?;
      if judged && (forbid_null || self.builder.ty_non_null(union_ty)) {
        self.misfit();
      }
      return Ok(());
    }

    let Some(flat_idx) = self
      .flat_union(union_ty, charged, library)
      .map_err(unbuilt_count)?
    else {
      self.add_rows(1, charged)?;
      return Ok(());
    };

    match raw.kind {
      RawKind::Typed(raw_type) => {
        let inner = node.saturating_add(1);
        let Some(t_ty) = self
          .resolve_raw_type_silent(raw_type, tree, frame.env, library)
          .map_err(unbuilt_count)?
        else {
          self.add_rows(1, charged)?;
          if judged {
            self.misfit();
          }
          return Ok(());
        };
        if !self.builder.ty_closed(t_ty) {
          self.add_rows(1, charged)?;
          return Ok(());
        }
        match self
          .match_typed_against_union(t_ty, union_ty, flat_idx, leans, charged)
          .map_err(unbuilt_count)?
        {
          TypedTarget::ExactSelf => {
            self.counting.push(super::Counted::Node(super::NodeCount {
              node: inner,
              ty: Some(union_ty),
              slot: None,
              paid: false,
              forbid_null: forbid_null || self.builder.ty_non_null(t_ty),
            }));
          }
          TypedTarget::SubUnion(target) | TypedTarget::Leaf(target) => {
            self.add_rows(target.path_len, charged)?;
            let target_nn = self.non_null_of_nullable(target.ty);
            self.counting.push(super::Counted::Node(super::NodeCount {
              node: inner,
              ty: Some(target_nn),
              slot: None,
              paid: false,
              forbid_null: false,
            }));
          }
          TypedTarget::Interface {
            leaf,
            non_null_impl,
            ..
          } => {
            self.add_rows(leaf.path_len.saturating_add(1), charged)?;
            self.counting.push(super::Counted::Node(super::NodeCount {
              node: inner,
              ty: Some(non_null_impl),
              slot: None,
              paid: false,
              forbid_null: false,
            }));
          }
          TypedTarget::AmbiguousInterfaces(_) | TypedTarget::NoMatch => {
            self.add_rows(1, charged)?;
            if judged {
              self.misfit();
            }
          }
        }
      }
      RawKind::TypedObject(idx) => {
        let Some(RawTypedObject {
          ty: raw_type,
          fields: first,
        }) = self.raw.typed_objects.get(idx as usize).copied()
        else {
          self.add_rows(1, charged)?;
          return Ok(());
        };
        let Some(t_ty) = self
          .resolve_raw_type_silent(raw_type, tree, frame.env, library)
          .map_err(unbuilt_count)?
        else {
          self.add_rows(1, charged)?;
          if judged {
            self.misfit();
          }
          return Ok(());
        };
        if !self.builder.ty_closed(t_ty) {
          self.add_rows(1, charged)?;
          return Ok(());
        }
        let pay = judged && charged;
        let target = self
          .match_typed_against_union(t_ty, union_ty, flat_idx, leans, charged)
          .map_err(unbuilt_count)?;
        match target {
          TypedTarget::Leaf(leaf) => {
            let leaf_nn = self.non_null_of_nullable(leaf.ty);
            if let Some(Shape::Named(leaf_def)) = self.builder.ty_shape(leaf_nn) {
              match self.base(leaf_def, leaf_nn, leans) {
                Some(Base::Object(obj_def)) => {
                  self.add_rows(leaf.path_len.saturating_add(1), charged)?;
                  return self.count_object_body(
                    node,
                    obj_def,
                    first,
                    Some(leaf_nn),
                    charged,
                    judged,
                    pay,
                    leans,
                    root_default,
                  );
                }
                Some(Base::Kept) => {
                  if self.kept_block_node(node).is_some() {
                    self.add_rows(1, charged)?;
                    if judged {
                      self.misfit();
                    }
                  } else {
                    self.add_rows(leaf.path_len.saturating_add(1), charged)?;
                  }
                  return Ok(());
                }
                _ => {}
              }
            }
            self.add_rows(1, charged)?;
            if judged {
              self.misfit();
            }
          }
          TypedTarget::Interface {
            leaf,
            obj_def,
            non_null_impl,
            ..
          } => {
            self.add_rows(leaf.path_len.saturating_add(2), charged)?;
            return self.count_object_body(
              node,
              obj_def,
              first,
              Some(non_null_impl),
              charged,
              judged,
              pay,
              true,
              root_default,
            );
          }
          TypedTarget::ExactSelf | TypedTarget::SubUnion(_) => {
            let (outer_len, target_union) = match target {
              TypedTarget::ExactSelf => (0u32, union_ty),
              TypedTarget::SubUnion(sub) => (sub.path_len, sub.ty),
              _ => unreachable!(),
            };
            match self
              .match_object_against_union(
                target_union,
                self.kept_block_node(node).is_some(),
                leans,
                charged,
                library,
              )
              .map_err(unbuilt_count)?
            {
              UnionObjectMatch::Object {
                steps,
                obj_def,
                obj_ty,
              } => {
                let variants = outer_len.saturating_add(dense(steps.len()));
                self.add_rows(variants.saturating_add(1), charged)?;
                return self.count_object_body(
                  node,
                  obj_def,
                  first,
                  Some(obj_ty),
                  charged,
                  judged,
                  pay,
                  leans,
                  root_default,
                );
              }
              UnionObjectMatch::Kept { steps, .. } => {
                let variants = outer_len.saturating_add(dense(steps.len()));
                self.add_rows(variants.saturating_add(1), charged)?;
                return Ok(());
              }
              UnionObjectMatch::Ambiguous { .. } | UnionObjectMatch::NoMatch { .. } => {
                self.add_rows(1, charged)?;
                if judged {
                  self.misfit();
                }
              }
            }
          }
          TypedTarget::AmbiguousInterfaces(_) | TypedTarget::NoMatch => {
            self.add_rows(1, charged)?;
            if judged {
              self.misfit();
            }
          }
        }
      }
      RawKind::Path(row) => {
        if self.constants.is_some() {
          match self.lookup_constant(row, tree) {
            ConstantLookup::Found(const_def) => {
              return self.count_union_constant(
                row,
                union_ty,
                flat_idx,
                tree,
                const_def,
                charged,
                judged,
                leans,
                forbid_null,
              );
            }
            ConstantLookup::Ambiguous(ambig) => {
              self.report_ambiguous_constant_once(row, ambig);
              self.add_rows(1, charged)?;
              return Ok(());
            }
            ConstantLookup::NotConstant => {}
          }
        }
        let Some(path) = self.raw.paths.get(row as usize).copied() else {
          self.add_rows(1, charged)?;
          if judged {
            self.misfit();
          }
          return Ok(());
        };
        if path.written.is_none() {
          self.add_rows(1, charged)?;
          return Ok(());
        }
        let (is_bare, first_sym) = {
          let segments = self.raw.path_segments(path);
          let bare = matches!(path.root, Root::Relative) && segments.len() == 1;
          let sym = segments.first().map(|&(s, _)| s);
          (bare, sym)
        };
        if is_bare && let Some(name_sym) = first_sym {
          let enum_matches = self
            .find_bare_enum_leaves(flat_idx, name_sym, charged)
            .map_err(unbuilt_count)?;
          let member_resolved = self.resolve_union_member_path_silent(row, tree, frame.env);
          let member_target = match member_resolved {
            Some((_, target_ty)) => Some((
              target_ty,
              self
                .match_typed_against_union(target_ty, union_ty, flat_idx, leans, charged)
                .map_err(unbuilt_count)?,
            )),
            None => None,
          };
          let is_valid_member = member_target.as_ref().is_some_and(|(_, t)| {
            matches!(
              t,
              TypedTarget::SubUnion(_)
                | TypedTarget::Leaf(_)
                | TypedTarget::Interface { .. }
                | TypedTarget::AmbiguousInterfaces(_)
            )
          });
          if leans && is_valid_member {
            if !enum_matches.is_empty() {
              self.add_rows(1, charged)?;
              if judged {
                self.misfit();
              }
              return Ok(());
            }
            if let Some((target_ty, target)) = member_target {
              return self.count_union_member_default_path(
                target_ty,
                target,
                charged,
                judged,
                root_default,
              );
            }
          }
          if enum_matches.len() == 1 {
            let (leaf, _) = enum_matches[0];
            self.add_rows(leaf.path_len.saturating_add(1), charged)?;
            return Ok(());
          }
          if enum_matches.len() > 1 {
            self.add_rows(1, charged)?;
            if judged {
              self.misfit();
            }
            return Ok(());
          }
          if self.kept_block_node(node).is_none() {
            let kept = self
              .kept_scalar_leaves(flat_idx, charged)
              .map_err(unbuilt_count)?;
            if kept.len() == 1 {
              self.add_rows(kept[0].path_len.saturating_add(1), charged)?;
              return Ok(());
            }
          }
          self.add_rows(1, charged)?;
          if judged {
            self.misfit();
          }
          return Ok(());
        }

        // Qualified path
        if let Some(enum_def) = self.resolve_prefix_enum_silent(path, tree)
          && let Some(leaf) = self
            .find_enum_leaf(flat_idx, enum_def, charged)
            .map_err(unbuilt_count)?
        {
          self.add_rows(leaf.path_len.saturating_add(1), charged)?;
          if judged {
            let leaf_nn = self.non_null_of_nullable(leaf.ty);
            self.judge_leaf(node, Some(leaf_nn), Base::Enum(enum_def), None)?;
          }
          return Ok(());
        }
        if leans
          && let Some((_, target_ty)) = self.resolve_union_member_path_silent(row, tree, frame.env)
        {
          let target = self
            .match_typed_against_union(target_ty, union_ty, flat_idx, true, charged)
            .map_err(unbuilt_count)?;
          if matches!(
            target,
            TypedTarget::SubUnion(_)
              | TypedTarget::Leaf(_)
              | TypedTarget::Interface { .. }
              | TypedTarget::AmbiguousInterfaces(_)
          ) {
            return self.count_union_member_default_path(
              target_ty,
              target,
              charged,
              judged,
              root_default,
            );
          }
        }
        self.add_rows(1, charged)?;
        if judged {
          self.misfit();
        }
      }
      RawKind::Unary(_) | RawKind::Binary(_) => {
        let scan = self
          .scan_expr_for_union(node, tree, frame.env, charged)
          .map_err(unbuilt_count)?;
        if matches!(scan, ExprUnionScan::Disagree { .. }) {
          self.add_rows(1, charged)?;
          if judged {
            self.misfit();
          }
          return Ok(());
        }
        let matches = self
          .match_expr_leaves(flat_idx, scan, leans, charged)
          .map_err(unbuilt_count)?;
        let selected = if matches.len() == 1 {
          let leaf = matches[0];
          let leaf_nn = self.non_null_of_nullable(leaf.ty);
          if let Some(Shape::Named(leaf_def)) = self.builder.ty_shape(leaf_nn)
            && let Some(base) = self.base(leaf_def, leaf_nn, leans)
            && super::expr::ExprTarget::from_base(base).is_some()
          {
            Some((leaf, leaf_nn, base))
          } else {
            None
          }
        } else {
          None
        };
        if let Some((leaf, leaf_nn, base)) = selected {
          self.add_rows(leaf.path_len.saturating_add(1), charged)?;
          self.count_expr(node, Some(leaf_nn), base, None, charged, judged)?;
        } else {
          self.add_rows(1, charged)?;
          if judged {
            self.misfit();
          }
        }
      }
      RawKind::List | RawKind::Set | RawKind::Map => {
        let candidates = self
          .aggregate_candidate_leaves(flat_idx, raw.kind, leans, charged)
          .map_err(unbuilt_count)?;
        let mut matches: Vec<FlatMember> = Vec::new();
        for leaf in &candidates {
          let leaf_nn = self.non_null_of_nullable(leaf.ty);
          if self
            .node_fits_member(node, leaf_nn, tree, frame.env, leans, false, charged)
            .map_err(unbuilt_count)?
          {
            matches.push(*leaf);
          }
        }
        if matches.is_empty() {
          for leaf in &candidates {
            let leaf_nn = self.non_null_of_nullable(leaf.ty);
            if self
              .node_fits_member(node, leaf_nn, tree, frame.env, leans, true, charged)
              .map_err(unbuilt_count)?
            {
              matches.push(*leaf);
            }
          }
          if self.kept_block_node(node).is_none() {
            matches.extend(
              self
                .kept_scalar_leaves(flat_idx, charged)
                .map_err(unbuilt_count)?,
            );
          }
        }
        if matches.len() == 1 {
          let leaf = matches[0];
          let leaf_nn = self.non_null_of_nullable(leaf.ty);
          self.add_rows(leaf.path_len, charged)?;
          self.counting.push(super::Counted::Node(super::NodeCount {
            node,
            ty: Some(leaf_nn),
            slot: None,
            paid: true,
            forbid_null: false,
          }));
        } else {
          self.add_rows(1, charged)?;
          if judged {
            self.misfit();
          }
        }
      }
      _ => {
        let mut matches = self
          .leaf_matches_simple(node, raw.kind, flat_idx, tree, leans, false, charged)
          .map_err(unbuilt_count)?;
        if matches.is_empty() {
          matches = self
            .leaf_matches_simple(node, raw.kind, flat_idx, tree, leans, true, charged)
            .map_err(unbuilt_count)?;
        }
        if matches.len() == 1 {
          let leaf = matches[0];
          let leaf_nn = self.non_null_of_nullable(leaf.ty);
          self.add_rows(leaf.path_len, charged)?;
          self.counting.push(super::Counted::Node(super::NodeCount {
            node,
            ty: Some(leaf_nn),
            slot: None,
            paid: true,
            forbid_null: false,
          }));
        } else {
          self.add_rows(1, charged)?;
          if judged {
            self.misfit();
          }
        }
      }
    }
    Ok(())
  }

  /// Counts a bare member default path (`= A`, `= Inner`, `= Impl`) inside `count_union`.
  fn count_union_member_default_path(
    &mut self,
    target_ty: TyId,
    target: TypedTarget,
    charged: bool,
    judged: bool,
    root_default: Option<DefaultNode>,
  ) -> Result<(), Count> {
    match target {
      TypedTarget::SubUnion(member) | TypedTarget::Leaf(member) => {
        self.add_rows(member.path_len, charged)?;
        if judged {
          let non_null_target = self.non_null_of_nullable(target_ty);
          let has = self
            .node_has_default(DefaultNode::Ty(non_null_target), charged, !charged)
            .map_err(unbuilt_count)?;
          if !has {
            if let Some(Shape::Named(def)) = self.builder.ty_shape(non_null_target)
              && let Some(frame) = self.frames.last_mut()
              && frame.missing_default.is_none()
            {
              frame.missing_default = Some(MissingDefaultHit {
                def,
                field: None,
                missing_node: DefaultNode::Ty(non_null_target),
                root_default,
              });
            }
            self.misfit();
          }
        }
      }
      TypedTarget::Interface {
        leaf,
        obj_def,
        non_null_impl,
        ..
      } => {
        self.add_rows(leaf.path_len.saturating_add(1), charged)?;
        if judged {
          let has = self
            .node_has_default(DefaultNode::Ty(non_null_impl), charged, !charged)
            .map_err(unbuilt_count)?;
          if !has {
            if let Some(frame) = self.frames.last_mut()
              && frame.missing_default.is_none()
            {
              frame.missing_default = Some(MissingDefaultHit {
                def: obj_def,
                field: None,
                missing_node: DefaultNode::Ty(non_null_impl),
                root_default,
              });
            }
            self.misfit();
          }
        }
      }
      TypedTarget::AmbiguousInterfaces(_) | TypedTarget::ExactSelf | TypedTarget::NoMatch => {
        self.add_rows(1, charged)?;
        if judged {
          self.misfit();
        }
      }
    }
    Ok(())
  }

  /// Counts a constant reference against closed union `union_ty` inside `count_union`.
  #[allow(
    clippy::too_many_arguments,
    reason = "count_union_constant mirrors count_constant_use arguments plus union_ty and flat_idx"
  )]
  fn count_union_constant(
    &mut self,
    row: u32,
    union_ty: TyId,
    flat_idx: usize,
    tree: RawTree,
    const_def: DefId,
    charged: bool,
    judged: bool,
    leans: bool,
    forbid_null: bool,
  ) -> Result<(), Count> {
    if self
      .constant_enum_collision(row, union_ty, charged, !charged)
      .map_err(unbuilt_count)?
      .is_some()
    {
      self.add_rows(1, charged)?;
      if judged {
        self.misfit();
      }
      return Ok(());
    }
    let (const_ty, root_val) = {
      let Some(constants) = self.constants.as_ref() else {
        self.add_rows(1, charged)?;
        return Ok(());
      };
      let Some(idx) = constants.index_of(const_def) else {
        self.add_rows(1, charged)?;
        return Ok(());
      };
      let cty = constants.entries[idx].ty;
      let val = match constants.entries[idx].state {
        ConstState::Ready(v)
          if !matches!(constants.vals[v as usize].kind, ConstValKind::Unresolved) =>
        {
          Some(v)
        }
        _ => None,
      };
      (cty, val)
    };
    let (Some(const_ty), Some(root_val)) = (const_ty, root_val) else {
      self.add_rows(1, charged)?;
      return Ok(());
    };
    if self.same_nullable(const_ty, union_ty) {
      return self.count_constant_use(
        row,
        union_ty,
        tree,
        const_def,
        None,
        charged,
        judged,
        leans,
        forbid_null,
      );
    }
    let step2_match = self
      .find_const_ty_member(flat_idx, const_ty, charged)
      .map_err(unbuilt_count)?;
    let row_limit = charged.then(|| (self.values.max(), u32::MAX));
    let chosen: Option<FlatMember> = if let Some(m) = step2_match {
      Some(m)
    } else {
      let leaf_len = self.unions.flattened[flat_idx].leaves.len();
      let mut fits: Vec<FlatMember> = Vec::new();
      for i in 0..leaf_len {
        if charged && !self.charge(1) {
          return Err(Count::Past);
        }
        let leaf = self.unions.flattened[flat_idx].leaves[i];
        let leaf_nn = self.non_null_of_nullable(leaf.ty);
        let plan = self
          .plan_const_copy_with_mode(
            root_val,
            leaf_nn,
            tree.source,
            row_limit,
            charged,
            true,
            leans,
            true,
          )
          .map_err(|stop| match stop {
            PlanStop::Budget(_) => Count::Past,
            PlanStop::Built(limit) => unbuilt_count(Stop::Built(limit)),
          })?;
        if plan.fits {
          fits.push(leaf);
        }
      }
      if fits.len() == 1 { Some(fits[0]) } else { None }
    };
    let Some(target) = chosen else {
      self.add_rows(1, charged)?;
      if judged {
        self.misfit();
      }
      return Ok(());
    };
    let target_nn = self.non_null_of_nullable(target.ty);
    let plan = self
      .plan_const_copy_with_mode(
        root_val,
        target_nn,
        tree.source,
        row_limit,
        judged && charged,
        judged,
        leans,
        true,
      )
      .map_err(|stop| match stop {
        PlanStop::Budget(_) => Count::Past,
        PlanStop::Built(limit) => unbuilt_count(Stop::Built(limit)),
      })?;
    self.add_rows(target.path_len.saturating_add(plan.total_rows), charged)?;
    if judged && !plan.fits {
      self.misfit();
    }
    Ok(())
  }

  /// Checks whether an already-evaluated `ConstValKind::Variant` belongs directly to `union_ty`
  /// or to one of its flattened intermediate sub-unions, charging per sub-union examined.
  #[allow(
    clippy::too_many_arguments,
    reason = "variant matcher needs union_ty, flat_idx, variant fields, charged, and library flags"
  )]
  pub(super) fn match_const_variant_to_union(
    &mut self,
    union_ty: TyId,
    flat_idx: usize,
    member: TyId,
    index: u32,
    inner: u32,
    charged: bool,
    library: bool,
  ) -> Result<ConstUnionPick, Stop> {
    if let Some(Shape::Named(u_def)) = self.builder.ty_shape(union_ty)
      && let Some(&m_te) = self.builder.def_union_members(u_def).get(index as usize)
      && let Some(m_raw_ty) = self.builder.occurrence(m_te).and_then(|occ| occ.ty)
    {
      let rebuilt = if self.builder.ty_closed(m_raw_ty) {
        Some(m_raw_ty)
      } else {
        self.rebuilt(m_raw_ty, union_ty, u_def, library)?
      };
      if rebuilt.is_some_and(|r| self.same_nullable(r, member)) {
        return Ok(ConstUnionPick::AlreadyVariant {
          member,
          index,
          inner,
        });
      }
    }
    let sub_len = self.unions.flattened[flat_idx].sub_unions.len();
    for i in 0..sub_len {
      if charged && !self.charge(1) {
        return Err(Stop::Steps);
      }
      let sub = self.unions.flattened[flat_idx].sub_unions[i];
      if let Some(Shape::Named(sub_def)) = self.builder.ty_shape(sub.ty)
        && let Some(&m_te) = self.builder.def_union_members(sub_def).get(index as usize)
        && let Some(m_raw_ty) = self.builder.occurrence(m_te).and_then(|occ| occ.ty)
      {
        let rebuilt = if self.builder.ty_closed(m_raw_ty) {
          Some(m_raw_ty)
        } else {
          self.rebuilt(m_raw_ty, sub.ty, sub_def, library)?
        };
        if rebuilt.is_some_and(|r| self.same_nullable(r, member)) {
          return Ok(ConstUnionPick::Wrapped {
            flat_idx,
            member: sub,
          });
        }
      }
    }
    Ok(ConstUnionPick::NoMatch)
  }

  /// Matches an evaluated [`ConstVal`](super::constant::ConstVal) `val_idx` against closed union
  /// `union_ty` for constant copying (`make_constant_use` and `eval_const_ref_to_val`), reading
  /// memoized picks populated iteratively by `plan_const_copy_with_mode` (zero recursion).
  pub(super) fn match_const_val_to_union(
    &mut self,
    val_idx: u32,
    union_ty: TyId,
    source: u32,
    charged: bool,
    leans: bool,
  ) -> Result<ConstUnionMatch, PlanStop> {
    let cur_cval = self.constants.as_ref().expect("constants").vals[val_idx as usize];
    let kind = cur_cval.kind;
    if matches!(kind, ConstValKind::Null | ConstValKind::Unresolved) {
      return Ok(ConstUnionMatch::NoMatch);
    }
    let Some(Shape::Named(u_def)) = self.builder.ty_shape(union_ty) else {
      return Ok(ConstUnionMatch::NoMatch);
    };
    let union_nullable = self.nullable(union_ty, u_def);
    if let ConstValKind::Variant {
      member,
      index,
      inner,
    } = kind
    {
      if cur_cval.ty == Some(NullableTy::Named(union_nullable)) {
        return Ok(ConstUnionMatch::AlreadyVariant {
          member,
          index,
          inner,
        });
      }
      let pick = match self
        .unions
        .const_union_picks
        .get(&(val_idx, union_nullable, leans))
        .copied()
      {
        Some(pick) => pick,
        None => {
          let library = source < self.supplied;
          let Some(flat_idx) =
            self
              .flat_union(union_nullable, charged, library)
              .map_err(|stop| match stop {
                Stop::Steps => PlanStop::Budget(Budget::Steps),
                Stop::Built(limit) => PlanStop::Built(limit),
              })?
          else {
            return Ok(ConstUnionMatch::NoMatch);
          };
          let pick = self
            .match_const_variant_to_union(
              union_nullable,
              flat_idx,
              member,
              index,
              inner,
              charged,
              library,
            )
            .map_err(|stop| match stop {
              Stop::Steps => PlanStop::Budget(Budget::Steps),
              Stop::Built(limit) => PlanStop::Built(limit),
            })?;
          self
            .unions
            .const_union_picks
            .insert((val_idx, union_nullable, leans), pick);
          pick
        }
      };
      return Ok(match pick {
        ConstUnionPick::AlreadyVariant {
          member,
          index,
          inner,
        } => ConstUnionMatch::AlreadyVariant {
          member,
          index,
          inner,
        },
        ConstUnionPick::Wrapped { flat_idx, member } => ConstUnionMatch::Wrapped {
          steps: self.unions.flattened[flat_idx].path(member),
          member_ty: member.ty,
        },
        ConstUnionPick::Ambiguous => ConstUnionMatch::Ambiguous,
        ConstUnionPick::NoMatch => ConstUnionMatch::NoMatch,
      });
    }
    let pick = match self
      .unions
      .const_union_picks
      .get(&(val_idx, union_nullable, leans))
      .copied()
    {
      Some(pick) => pick,
      None => {
        let _ = self.plan_const_copy_with_mode(
          val_idx,
          union_nullable,
          source,
          None,
          charged,
          true,
          leans,
          true,
        )?;
        self
          .unions
          .const_union_picks
          .get(&(val_idx, union_nullable, leans))
          .copied()
          .unwrap_or(ConstUnionPick::NoMatch)
      }
    };
    Ok(match pick {
      ConstUnionPick::AlreadyVariant {
        member,
        index,
        inner,
      } => ConstUnionMatch::AlreadyVariant {
        member,
        index,
        inner,
      },
      ConstUnionPick::Wrapped { flat_idx, member } => ConstUnionMatch::Wrapped {
        steps: self.unions.flattened[flat_idx].path(member),
        member_ty: member.ty,
      },
      ConstUnionPick::Ambiguous => ConstUnionMatch::Ambiguous,
      ConstUnionPick::NoMatch => ConstUnionMatch::NoMatch,
    })
  }

  /// Exact-type fast check for an evaluated [`ConstValKind`] against a union leaf.
  pub(super) fn const_val_exact_fits_leaf(
    &self,
    kind: ConstValKind,
    leaf_ty: TyId,
    leans: bool,
  ) -> bool {
    match (self.builder.ty_shape(leaf_ty), kind) {
      (Some(Shape::Named(def)), ConstValKind::Bool(_)) => {
        matches!(self.base(def, leaf_ty, leans), Some(Base::Bool))
      }
      (Some(Shape::Named(def)), ConstValKind::Char(_)) => {
        matches!(self.base(def, leaf_ty, leans), Some(Base::Char))
      }
      (Some(Shape::Named(def)), ConstValKind::String(_)) => {
        matches!(self.base(def, leaf_ty, leans), Some(Base::String))
      }
      (Some(Shape::Named(def)), ConstValKind::Bytes(_)) => {
        matches!(self.base(def, leaf_ty, leans), Some(Base::Bytes))
      }
      (Some(Shape::Named(def)), ConstValKind::Int { .. }) => {
        matches!(self.base(def, leaf_ty, leans), Some(Base::Int(_)))
      }
      (Some(Shape::Named(def)), ConstValKind::Float { .. }) => {
        matches!(self.base(def, leaf_ty, leans), Some(Base::Float(_)))
      }
      (Some(Shape::Named(def)), ConstValKind::Enum { def: edef, .. }) => def == edef,
      (Some(Shape::Named(_)), ConstValKind::Literal { ty: lty, .. }) => {
        self.same_nullable(lty, leaf_ty)
      }
      (Some(Shape::Named(def)), ConstValKind::Object { def: odef, .. }) => def == odef,
      _ => false,
    }
  }

  /// Helper for `coerce/constant.rs` pre-pass `eval_tree_to_const_val`: resolves which flattened
  /// member `node` selects in closed input union `union_ty`, charging the shared step budget and
  /// returning the selected variant chain and inner target.
  pub(super) fn pick_union_member_for_const_eval(
    &mut self,
    node: u32,
    union_ty: TyId,
    tree: RawTree,
    env: Option<(TyId, DefId)>,
    charged: bool,
  ) -> Result<Option<ConstEvalUnionPick>, PlanStop> {
    let map_stop = |stop: Stop| match stop {
      Stop::Steps => PlanStop::Budget(Budget::Steps),
      Stop::Built(limit) => PlanStop::Built(limit),
    };
    let Some(raw) = self.raw.nodes.get(node as usize).copied() else {
      return Ok(None);
    };
    let library = !charged;
    let Some(flat_idx) = self
      .flat_union(union_ty, charged, library)
      .map_err(map_stop)?
    else {
      return Ok(None);
    };
    match raw.kind {
      RawKind::Typed(raw_type) => {
        let Some(t_ty) = self
          .resolve_raw_type_silent(raw_type, tree, env, library)
          .map_err(map_stop)?
        else {
          return Ok(None);
        };
        let target = self
          .match_typed_against_union(t_ty, union_ty, flat_idx, false, charged)
          .map_err(map_stop)?;
        Ok(match target {
          TypedTarget::ExactSelf => Some(ConstEvalUnionPick {
            steps: Vec::new(),
            target_ty: union_ty,
            target: ConstEvalUnionTarget::TypedInner {
              node: node.saturating_add(1),
              forbid_null: self.builder.ty_non_null(t_ty),
            },
          }),
          TypedTarget::SubUnion(target) | TypedTarget::Leaf(target) => {
            let steps = self.unions.flattened[flat_idx].path(target);
            let nn = self.non_null_of_nullable(target.ty);
            Some(ConstEvalUnionPick {
              steps,
              target_ty: nn,
              target: ConstEvalUnionTarget::TypedInner {
                node: node.saturating_add(1),
                forbid_null: self.builder.ty_non_null(t_ty),
              },
            })
          }
          _ => None,
        })
      }
      RawKind::TypedObject(idx) => {
        let Some(RawTypedObject {
          ty: raw_type,
          fields: first,
        }) = self.raw.typed_objects.get(idx as usize).copied()
        else {
          return Ok(None);
        };
        let Some(t_ty) = self
          .resolve_raw_type_silent(raw_type, tree, env, library)
          .map_err(map_stop)?
        else {
          return Ok(None);
        };
        let target = self
          .match_typed_against_union(t_ty, union_ty, flat_idx, false, charged)
          .map_err(map_stop)?;
        match target {
          TypedTarget::Leaf(leaf) => {
            let nn = self.non_null_of_nullable(leaf.ty);
            let Some(Shape::Named(leaf_def)) = self.builder.ty_shape(nn) else {
              return Ok(None);
            };
            let steps = self.unions.flattened[flat_idx].path(leaf);
            Ok(match self.base(leaf_def, nn, false) {
              Some(Base::Object(obj_def)) => Some(ConstEvalUnionPick {
                steps,
                target_ty: nn,
                target: ConstEvalUnionTarget::TypedObject {
                  def: obj_def,
                  first,
                },
              }),
              Some(Base::Kept) if self.kept_block_node(node).is_none() => {
                Some(ConstEvalUnionPick {
                  steps,
                  target_ty: nn,
                  target: ConstEvalUnionTarget::KeptLiteral,
                })
              }
              _ => None,
            })
          }
          TypedTarget::ExactSelf => match self
            .match_object_against_union(
              union_ty,
              self.kept_block_node(node).is_some(),
              false,
              charged,
              library,
            )
            .map_err(map_stop)?
          {
            UnionObjectMatch::Object {
              steps,
              obj_def,
              obj_ty,
            } => Ok(Some(ConstEvalUnionPick {
              steps,
              target_ty: obj_ty,
              target: ConstEvalUnionTarget::TypedObject {
                def: obj_def,
                first,
              },
            })),
            UnionObjectMatch::Kept { steps, leaf_ty } => Ok(Some(ConstEvalUnionPick {
              steps,
              target_ty: leaf_ty,
              target: ConstEvalUnionTarget::KeptLiteral,
            })),
            UnionObjectMatch::Ambiguous { .. } | UnionObjectMatch::NoMatch { .. } => Ok(None),
          },
          TypedTarget::SubUnion(sub) => {
            let mut steps = self.unions.flattened[flat_idx].path(sub);
            match self
              .match_object_against_union(
                sub.ty,
                self.kept_block_node(node).is_some(),
                false,
                charged,
                library,
              )
              .map_err(map_stop)?
            {
              UnionObjectMatch::Object {
                steps: inner_steps,
                obj_def,
                obj_ty,
              } => {
                steps.extend(inner_steps);
                Ok(Some(ConstEvalUnionPick {
                  steps,
                  target_ty: obj_ty,
                  target: ConstEvalUnionTarget::TypedObject {
                    def: obj_def,
                    first,
                  },
                }))
              }
              UnionObjectMatch::Kept {
                steps: inner_steps,
                leaf_ty,
              } => {
                steps.extend(inner_steps);
                Ok(Some(ConstEvalUnionPick {
                  steps,
                  target_ty: leaf_ty,
                  target: ConstEvalUnionTarget::KeptLiteral,
                }))
              }
              UnionObjectMatch::Ambiguous { .. } | UnionObjectMatch::NoMatch { .. } => Ok(None),
            }
          }
          _ => Ok(None),
        }
      }
      RawKind::Path(row) => {
        if let ConstantLookup::Found(const_def) = self.lookup_constant(row, tree) {
          if self
            .constant_enum_collision(row, union_ty, charged, library)
            .map_err(map_stop)?
            .is_some()
          {
            return Ok(None);
          }
          let Some(const_ty) = self.constant_type(const_def) else {
            return Ok(None);
          };
          if self.same_nullable(const_ty, union_ty) {
            return Ok(Some(ConstEvalUnionPick {
              steps: Vec::new(),
              target_ty: union_ty,
              target: ConstEvalUnionTarget::Node,
            }));
          }
          if let Some(m) = self
            .find_const_ty_member(flat_idx, const_ty, charged)
            .map_err(map_stop)?
          {
            let steps = self.unions.flattened[flat_idx].path(m);
            return Ok(Some(ConstEvalUnionPick {
              steps,
              target_ty: self.non_null_of_nullable(m.ty),
              target: ConstEvalUnionTarget::Node,
            }));
          }
          let Some(root_val) = self.constants.as_ref().and_then(|c| {
            let idx = c.index_of(const_def)?;
            match c.entries[idx].state {
              ConstState::Ready(v)
                if !matches!(c.vals[v as usize].kind, ConstValKind::Unresolved) =>
              {
                Some(v)
              }
              _ => None,
            }
          }) else {
            return Ok(None);
          };
          let leaf_len = self.unions.flattened[flat_idx].leaves.len();
          let mut fits: Vec<FlatMember> = Vec::new();
          let row_limit = charged.then(|| (self.values.max(), u32::MAX));
          for i in 0..leaf_len {
            if charged && !self.charge(1) {
              return Err(PlanStop::Budget(Budget::Steps));
            }
            let leaf = self.unions.flattened[flat_idx].leaves[i];
            let nn = self.non_null_of_nullable(leaf.ty);
            let plan = self.plan_const_copy_with_mode(
              root_val,
              nn,
              tree.source,
              row_limit,
              charged,
              true,
              false,
              true,
            )?;
            if plan.fits {
              fits.push(leaf);
            }
          }
          if fits.len() == 1 {
            let steps = self.unions.flattened[flat_idx].path(fits[0]);
            return Ok(Some(ConstEvalUnionPick {
              steps,
              target_ty: self.non_null_of_nullable(fits[0].ty),
              target: ConstEvalUnionTarget::Node,
            }));
          }
          return Ok(None);
        }
        let Some(path) = self.raw.paths.get(row as usize).copied() else {
          return Ok(None);
        };
        if path.written.is_none() {
          return Ok(None);
        }
        let (is_bare, first_sym) = {
          let segments = self.raw.path_segments(path);
          (
            matches!(path.root, Root::Relative) && segments.len() == 1,
            segments.first().map(|&(s, _)| s),
          )
        };
        if is_bare && let Some(sym) = first_sym {
          let enums = self
            .find_bare_enum_leaves(flat_idx, sym, charged)
            .map_err(map_stop)?;
          if enums.len() == 1 {
            let (leaf, _) = enums[0];
            let steps = self.unions.flattened[flat_idx].path(leaf);
            return Ok(Some(ConstEvalUnionPick {
              steps,
              target_ty: self.non_null_of_nullable(leaf.ty),
              target: ConstEvalUnionTarget::Node,
            }));
          }
          if enums.is_empty() && self.kept_block_node(node).is_none() {
            let kept = self
              .kept_scalar_leaves(flat_idx, charged)
              .map_err(map_stop)?;
            if kept.len() == 1 {
              let steps = self.unions.flattened[flat_idx].path(kept[0]);
              return Ok(Some(ConstEvalUnionPick {
                steps,
                target_ty: self.non_null_of_nullable(kept[0].ty),
                target: ConstEvalUnionTarget::Node,
              }));
            }
          }
          return Ok(None);
        }
        if let Some(enum_def) = self.resolve_prefix_enum_silent(path, tree)
          && let Some(leaf) = self
            .find_enum_leaf(flat_idx, enum_def, charged)
            .map_err(map_stop)?
        {
          let steps = self.unions.flattened[flat_idx].path(leaf);
          return Ok(Some(ConstEvalUnionPick {
            steps,
            target_ty: self.non_null_of_nullable(leaf.ty),
            target: ConstEvalUnionTarget::Node,
          }));
        }
        Ok(None)
      }
      RawKind::Unary(_) | RawKind::Binary(_) => {
        let scan = self
          .scan_expr_for_union(node, tree, env, charged)
          .map_err(map_stop)?;
        let matches = self
          .match_expr_leaves(flat_idx, scan, false, charged)
          .map_err(map_stop)?;
        if matches.len() == 1 {
          let steps = self.unions.flattened[flat_idx].path(matches[0]);
          Ok(Some(ConstEvalUnionPick {
            steps,
            target_ty: self.non_null_of_nullable(matches[0].ty),
            target: ConstEvalUnionTarget::Node,
          }))
        } else {
          Ok(None)
        }
      }
      RawKind::List | RawKind::Set | RawKind::Map => {
        let candidates = self
          .aggregate_candidate_leaves(flat_idx, raw.kind, false, charged)
          .map_err(map_stop)?;
        let mut matches: Vec<FlatMember> = Vec::new();
        for leaf in &candidates {
          let nn = self.non_null_of_nullable(leaf.ty);
          if self
            .node_fits_member(node, nn, tree, env, false, false, charged)
            .map_err(map_stop)?
          {
            matches.push(*leaf);
          }
        }
        if matches.is_empty() {
          for leaf in &candidates {
            let nn = self.non_null_of_nullable(leaf.ty);
            if self
              .node_fits_member(node, nn, tree, env, false, true, charged)
              .map_err(map_stop)?
            {
              matches.push(*leaf);
            }
          }
          if self.kept_block_node(node).is_none() {
            matches.extend(
              self
                .kept_scalar_leaves(flat_idx, charged)
                .map_err(map_stop)?,
            );
          }
        }
        if matches.len() == 1 {
          let steps = self.unions.flattened[flat_idx].path(matches[0]);
          Ok(Some(ConstEvalUnionPick {
            steps,
            target_ty: self.non_null_of_nullable(matches[0].ty),
            target: ConstEvalUnionTarget::Node,
          }))
        } else {
          Ok(None)
        }
      }
      _ => {
        let mut matches = self
          .leaf_matches_simple(node, raw.kind, flat_idx, tree, false, false, charged)
          .map_err(map_stop)?;
        if matches.is_empty() {
          matches = self
            .leaf_matches_simple(node, raw.kind, flat_idx, tree, false, true, charged)
            .map_err(map_stop)?;
        }
        if matches.len() == 1 {
          let steps = self.unions.flattened[flat_idx].path(matches[0]);
          Ok(Some(ConstEvalUnionPick {
            steps,
            target_ty: self.non_null_of_nullable(matches[0].ty),
            target: ConstEvalUnionTarget::Node,
          }))
        } else {
          Ok(None)
        }
      }
    }
  }

  /// Helper for `coerce/defaults.rs` D8 walking: resolves what D8 child (`Target`) a node written
  /// against closed union `cur_ty` selects (bare member path `= A`, typed form `T(…)`, typed
  /// object `T { … }`, bare object `{ … }`, or list/set/map).
  pub(super) fn resolve_union_for_d8_path(
    &mut self,
    row: u32,
    cur_ty: TyId,
    raw_tree: RawTree,
    tree_env: Option<(TyId, DefId)>,
    charged: bool,
    library: bool,
  ) -> Result<Option<(Option<DefId>, TyId)>, Stop> {
    if !matches!(
      self.lookup_constant(row, raw_tree),
      ConstantLookup::NotConstant
    ) {
      return Ok(None);
    }
    let Some(flat_idx) = self.flat_union(cur_ty, charged, library)? else {
      return Ok(None);
    };
    let Some((_, target_ty)) = self.resolve_union_member_path_silent(row, raw_tree, tree_env)
    else {
      return Ok(None);
    };
    match self.match_typed_against_union(target_ty, cur_ty, flat_idx, true, charged)? {
      TypedTarget::SubUnion(_) | TypedTarget::Leaf(_) => {
        let nn = self.non_null_of_nullable(target_ty);
        let def = match self.builder.ty_shape(nn) {
          Some(Shape::Named(d)) => Some(d),
          _ => None,
        };
        Ok(Some((def, nn)))
      }
      TypedTarget::Interface {
        obj_def,
        non_null_impl,
        ..
      } => Ok(Some((Some(obj_def), non_null_impl))),
      _ => Ok(None),
    }
  }

  /// Helper for `coerce/defaults.rs` D8 walking on `Typed(raw_type)` against a closed union.
  pub(super) fn resolve_union_for_d8_typed(
    &mut self,
    t_ty: TyId,
    cur_ty: TyId,
    charged: bool,
    library: bool,
  ) -> Result<Option<TyId>, Stop> {
    let Some(flat_idx) = self.flat_union(cur_ty, charged, library)? else {
      return Ok(None);
    };
    match self.match_typed_against_union(t_ty, cur_ty, flat_idx, true, charged)? {
      TypedTarget::ExactSelf => Ok(Some(cur_ty)),
      TypedTarget::SubUnion(m) | TypedTarget::Leaf(m) => Ok(Some(self.non_null_of_nullable(m.ty))),
      TypedTarget::Interface { non_null_impl, .. } => Ok(Some(non_null_impl)),
      _ => Ok(None),
    }
  }

  /// Helper for `coerce/defaults.rs` D8 walking on `TypedObject` against a closed union.
  pub(super) fn resolve_union_for_d8_typed_object(
    &mut self,
    raw_idx: u32,
    t_ty: TyId,
    cur_ty: TyId,
    charged: bool,
    library: bool,
  ) -> Result<Option<(DefId, TyId)>, Stop> {
    let Some(flat_idx) = self.flat_union(cur_ty, charged, library)? else {
      return Ok(None);
    };
    match self.match_typed_against_union(t_ty, cur_ty, flat_idx, true, charged)? {
      TypedTarget::Leaf(leaf) => {
        let nn = self.non_null_of_nullable(leaf.ty);
        match self.builder.ty_shape(nn) {
          Some(Shape::Named(d))
            if matches!(
              self.builder.def_kind(d),
              Some(DefKind::Object | DefKind::InputObject)
            ) =>
          {
            Ok(Some((d, nn)))
          }
          _ => Ok(None),
        }
      }
      TypedTarget::Interface {
        obj_def,
        non_null_impl,
        ..
      } => Ok(Some((obj_def, non_null_impl))),
      TypedTarget::ExactSelf => match self.match_object_against_union(
        cur_ty,
        self.kept_block_node(raw_idx).is_some(),
        true,
        charged,
        library,
      )? {
        UnionObjectMatch::Object {
          obj_def, obj_ty, ..
        } => Ok(Some((obj_def, obj_ty))),
        _ => Ok(None),
      },
      TypedTarget::SubUnion(sub) => match self.match_object_against_union(
        sub.ty,
        self.kept_block_node(raw_idx).is_some(),
        true,
        charged,
        library,
      )? {
        UnionObjectMatch::Object {
          obj_def, obj_ty, ..
        } => Ok(Some((obj_def, obj_ty))),
        _ => Ok(None),
      },
      _ => Ok(None),
    }
  }

  /// Helper for `coerce/defaults.rs` D8 walking on bare `{ … }` or `[…]` / `set!{…}` / `map!{…}`
  /// against a closed union.
  pub(super) fn resolve_union_for_d8_bare(
    &mut self,
    raw_idx: u32,
    cur_ty: TyId,
    raw_tree: RawTree,
    tree_env: Option<(TyId, DefId)>,
    charged: bool,
    library: bool,
  ) -> Result<Option<TyId>, Stop> {
    let raw_kind = self.kind(raw_idx);
    let Some(flat_idx) = self.flat_union(cur_ty, charged, library)? else {
      return Ok(None);
    };
    match raw_kind {
      RawKind::Object(_) => match self.match_object_against_union(
        cur_ty,
        self.kept_block_node(raw_idx).is_some(),
        true,
        charged,
        library,
      )? {
        UnionObjectMatch::Object { obj_ty, .. } => Ok(Some(obj_ty)),
        _ => Ok(None),
      },
      RawKind::List | RawKind::Set | RawKind::Map => {
        let candidates = self.aggregate_candidate_leaves(flat_idx, raw_kind, true, charged)?;
        let mut matches: Vec<FlatMember> = Vec::new();
        for leaf in &candidates {
          let nn = self.non_null_of_nullable(leaf.ty);
          if self.node_fits_member(raw_idx, nn, raw_tree, tree_env, true, false, charged)? {
            matches.push(*leaf);
          }
        }
        if matches.is_empty() {
          for leaf in &candidates {
            let nn = self.non_null_of_nullable(leaf.ty);
            if self.node_fits_member(raw_idx, nn, raw_tree, tree_env, true, true, charged)? {
              matches.push(*leaf);
            }
          }
        }
        if matches.len() == 1 {
          return Ok(Some(self.non_null_of_nullable(matches[0].ty)));
        }
        Ok(None)
      }
      _ => Ok(None),
    }
  }

  /// Helper for `coerce/generic_defaults.rs` D10 exemption check on an open union type `cur_ty`:
  /// implements the four union cells of §4.5's table of exemptions iteratively.
  ///
  /// Returns `Some(None)` if `node` is immediately exempt, `Some(Some((next_node, next_ty)))` to
  /// continue checking `next_node` against `next_ty`, or `None` if `node` is NOT exempt.
  pub(super) fn check_open_union_d10(
    &mut self,
    node: u32,
    raw: RawNode,
    cur_ty: TyId,
    raw_tree: RawTree,
    leans: bool,
  ) -> Option<Option<(u32, TyId)>> {
    if matches!(raw.kind, RawKind::Null) && !self.builder.ty_non_null(cur_ty) {
      return Some(None);
    }
    // Collect flattened open members and sub-unions of `cur_ty` iteratively (stopping at cycles).
    let (open_leaves, open_subs, has_open_member) = self.flatten_open_union_for_d10(cur_ty);

    match raw.kind {
      RawKind::Path(row) if leans => {
        if !matches!(
          self.lookup_constant(row, raw_tree),
          ConstantLookup::NotConstant
        ) {
          return (!has_open_member).then_some(None);
        }
        match self.resolve_raw_path_silent(row, raw_tree, Wanted::Type) {
          Resolved::Param(index) => {
            let owner = raw_tree.owner?;
            let param_ty = self.builder.intern_param(owner, index, false);
            let matches_member = open_leaves.iter().any(|&m| self.same_nullable(m, param_ty));
            // `union Either<A, B> = A | B = A`: bare parameter member path writes nothing at `A`.
            matches_member.then_some(None)
          }
          Resolved::Def(target_def) => {
            let target_ty = self.resolve_def_silent_in_coerce(target_def, &[], false)?;
            if !self.builder.ty_closed(target_ty) {
              return None;
            }
            let matches_direct = open_leaves
              .iter()
              .chain(open_subs.iter())
              .any(|&m| self.same_nullable(m, target_ty));
            let matches_iface = !matches_direct
              && open_leaves.iter().any(|&m| {
                self.builder.ty_closed(m)
                  && matches!(
                    self.builder.ty_shape(m),
                    Some(Shape::Named(d)) if self.builder.def_kind(d) == Some(DefKind::Interface)
                  )
                  && self.check_interface_impl(target_ty, m).is_some()
              });
            (matches_direct || matches_iface).then_some(None)
          }
          _ => (!has_open_member).then_some(None),
        }
      }
      RawKind::Typed(raw_type) => {
        let t_ty = self.resolve_raw_type_silent_base(raw_type, raw_tree)?;
        // §4.5:875: a typed form whose type names a type parameter is not read into (not exempt).
        if !self.builder.ty_closed(t_ty) {
          return None;
        }
        let matches_member = open_leaves
          .iter()
          .chain(open_subs.iter())
          .any(|&m| self.same_nullable(m, t_ty))
          || (leans
            && open_leaves.iter().any(|&m| {
              self.builder.ty_closed(m)
                && matches!(
                  self.builder.ty_shape(m),
                  Some(Shape::Named(d)) if self.builder.def_kind(d) == Some(DefKind::Interface)
                )
                && self.check_interface_impl(t_ty, m).is_some()
            }));
        if matches_member {
          Some(Some((node.saturating_add(1), t_ty)))
        } else {
          None
        }
      }
      RawKind::TypedObject(idx) => {
        let RawTypedObject { ty: raw_type, .. } =
          self.raw.typed_objects.get(idx as usize).copied()?;
        let t_ty = self.resolve_raw_type_silent_base(raw_type, raw_tree)?;
        // `union Either<A, B> = A | B = const { A { x: 1 } }` -> `t_ty` is open -> NOT exempt.
        // `union Maybe<T> = T | Nothing = const { Nothing {} }` -> `t_ty` is closed -> EXEMPT
        // (unless an inner typed form inside the literal is open).
        if !self.builder.ty_closed(t_ty) {
          return None;
        }
        let matches_member = open_leaves
          .iter()
          .chain(open_subs.iter())
          .any(|&m| self.same_nullable(m, t_ty))
          || (leans
            && open_leaves.iter().any(|&m| {
              self.builder.ty_closed(m)
                && matches!(
                  self.builder.ty_shape(m),
                  Some(Shape::Named(d)) if self.builder.def_kind(d) == Some(DefKind::Interface)
                )
                && self.check_interface_impl(t_ty, m).is_some()
            }));
        if !matches_member {
          return None;
        }
        if self.raw.has_typed_forms && self.subtree_has_open_typed(node, raw.after, raw_tree) {
          return None;
        }
        Some(None)
      }
      _ => {
        // `union Maybe<T> = T | Nothing = 5`: has an open member and node names no member -> NOT
        // exempt.
        if has_open_member { None } else { Some(None) }
      }
    }
  }

  /// Iteratively flattens an open union `root_ty` for D10 exemption checking, substituting type
  /// arguments of intermediate generic unions without modifying `self.unions.flattened`.
  fn flatten_open_union_for_d10(&mut self, root_ty: TyId) -> (Vec<TyId>, Vec<TyId>, bool) {
    let mut leaves: Vec<TyId> = Vec::new();
    let mut subs: Vec<TyId> = Vec::new();
    let mut has_open = false;
    let mut seen_unions: BTreeSet<TyId> = BTreeSet::new();
    let Some(Shape::Named(root_def)) = self.builder.ty_shape(root_ty) else {
      return (leaves, subs, false);
    };
    if self.is_cyclic_union(root_def) {
      return (leaves, subs, false);
    }
    let root_null = self.builder.intern_nullness(root_ty, false);
    let mut stack: Vec<(TyId, DefId, bool)> = vec![(root_null, root_def, false)];
    seen_unions.insert(root_null);
    while let Some((cur_ty, cur_def, is_sub)) = stack.pop() {
      if is_sub {
        subs.push(cur_ty);
      }
      let cur_args: Vec<TyId> = self.builder.ty_args(cur_ty).to_vec();
      let members: Vec<TypeExprId> = self.builder.def_union_members(cur_def).to_vec();
      for member_te in members {
        let Some(m_ty) = self.builder.occurrence(member_te).and_then(|occ| occ.ty) else {
          continue;
        };
        let subst_ty = if !cur_args.is_empty() && !self.builder.ty_closed(m_ty) {
          match self.builder.ty_shape(m_ty) {
            Some(Shape::Param(TypeParamRef { def: pdef, index })) if pdef == cur_def => {
              cur_args.get(index as usize).copied().unwrap_or(m_ty)
            }
            _ => self
              .rebuilt(m_ty, cur_ty, cur_def, true)
              .ok()
              .flatten()
              .unwrap_or(m_ty),
          }
        } else {
          m_ty
        };
        if !self.builder.ty_closed(subst_ty) {
          has_open = true;
        }
        let m_null = self.builder.intern_nullness(subst_ty, false);
        if let Some(Shape::Named(sub_def)) = self.builder.ty_shape(m_null)
          && self.builder.def_kind(sub_def) == Some(DefKind::Union)
          && !self.is_cyclic_union(sub_def)
        {
          if seen_unions.insert(m_null) {
            stack.push((m_null, sub_def, true));
          }
        } else {
          leaves.push(m_null);
        }
      }
    }
    (leaves, subs, has_open)
  }

  /// Reports DC31 `smear::graphqlx::invalid-operand` when an operator expression against a union
  /// has suffixed operands of two distinct types.
  fn report_expr_suffix_disagree(
    &mut self,
    source: u32,
    first_ty: TyId,
    first_node: u32,
    second_ty: TyId,
    second_node: u32,
  ) {
    let first_span = self
      .raw
      .nodes
      .get(first_node as usize)
      .map(|n| n.span)
      .unwrap_or_default();
    let second_span = self
      .raw
      .nodes
      .get(second_node as usize)
      .map(|n| n.span)
      .unwrap_or_default();
    let first_name = self.expected_name(Some(first_ty));
    let second_name = self.expected_name(Some(second_ty));
    let kind = DiagnosticKind::InvalidOperand;
    self.reporter.report(
      Diagnostic::builder(kind.code(), Location::new(source, second_span))
        .severity(kind.severity())
        .message(format!(
          "this operand has type `{second_name}`, which conflicts with `{first_name}` in the same \
           expression"
        ))
        .primary_label(kind.title())
        .label(
          Location::new(source, first_span),
          format!("first typed operand `{first_name}` is here"),
        )
        .help(format!(
          "every typed operand in one expression must share one type; write both as \
           `{first_name}` or both as `{second_name}`"
        ))
        .build(),
    );
  }

  /// Reports `smear::graphqlx::ambiguous-union-value` at `at` with a hint tailored to the tied
  /// members (§4.7:959).
  fn report_ambiguous_union(
    &mut self,
    at: Location,
    node: u32,
    union_ty: TyId,
    tied: &[TyId],
    mode: Mode,
    member_enum_tie: Option<(TyId, DefId, Sym)>,
  ) {
    let Mode::Written(site) = mode else {
      return;
    };
    let union_name = self.expected_name(Some(union_ty));
    let list = self.format_member_list(tied);
    let help = self.ambiguous_union_hint(node, tied, site, member_enum_tie);
    let kind = DiagnosticKind::AmbiguousUnionValue;
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(format!(
          "this value matches more than one member of `{union_name}` ({list})"
        ))
        .primary_label(kind.title())
        .help(help)
        .build(),
    );
  }

  /// Builds the tailored hint for `ambiguous-union-value` per §4.7:959.
  fn ambiguous_union_hint(
    &self,
    node: u32,
    tied: &[TyId],
    site: Site,
    member_enum_tie: Option<(TyId, DefId, Sym)>,
  ) -> String {
    let in_block = self.raw.in_block(node);
    let raw_kind = self.kind(node);

    // 1. Bare member path vs member enum value (`= RED`).
    if let Some((member_ty, enum_def, val_sym)) = member_enum_tie {
      let enum_name = Excerpt(self.builder.def_name(enum_def));
      let val_name = Excerpt(self.builder.spelling(val_sym));
      let member_name = self.expected_name(Some(member_ty));
      return if matches!(site, Site::TypeDefault) {
        format!(
          "write `{enum_name}::{val_name}` for the enum value, or `const {{ {member_name} {{}} }}` \
           for `{member_name}`"
        )
      } else {
        format!(
          "write `{enum_name}::{val_name}` for the enum value, or `{member_name} {{}}` for \
           `{member_name}`"
        )
      };
    }

    let first_name = tied
      .first()
      .map(|&t| self.expected_name(Some(t)))
      .unwrap_or_else(|| String::from("T"));

    // 2. Two enum members sharing an unqualified value name.
    if matches!(raw_kind, RawKind::Path(_))
      && tied.iter().all(|&t| {
        matches!(
          self.builder.ty_shape(t),
          Some(Shape::Named(d)) if self.builder.def_kind(d) == Some(DefKind::Enum)
        )
      })
    {
      let val_text = if let RawKind::Path(row) = raw_kind
        && let Some(path) = self.raw.paths.get(row as usize).copied()
        && let Some(&(last, _)) = self.raw.path_segments(path).last()
      {
        format!("{}", Excerpt(self.builder.spelling(last)))
      } else {
        String::from("VALUE")
      };
      return format!(
        "qualify the enum value with its enum name, such as `{first_name}::{val_text}`"
      );
    }

    // 3. Object literal tied among object / input-object members.
    if matches!(raw_kind, RawKind::Object(_)) {
      return if matches!(site, Site::TypeDefault) {
        format!("write a typed object in a block, such as `const {{ {first_name} {{ … }} }}`")
      } else {
        format!("write a typed object naming the member, such as `{first_name} {{ … }}`")
      };
    }

    // 4. List literal tied among list members.
    if matches!(raw_kind, RawKind::List)
      && tied
        .iter()
        .all(|&t| matches!(self.builder.ty_shape(t), Some(Shape::List(_))))
    {
      return format!(
        "name the list type through a type alias (for example `type Items = {first_name}`) and \
         write `Items(…)`, or annotate the elements"
      );
    }

    // 5. Plain string tied among `id`, `bytes`, or custom scalars.
    if matches!(raw_kind, RawKind::String) {
      let has_id = tied
        .iter()
        .any(|&t| matches!(self.builder.ty_shape(t), Some(Shape::Named(d)) if Some(d) == self.builtins.id));
      let has_bytes = tied
        .iter()
        .any(|&t| matches!(self.builder.ty_shape(t), Some(Shape::Named(d)) if Some(d) == self.builtins.bytes));
      let has_kept = tied.iter().any(|&t| self.is_kept_scalar_ty(Some(t)));
      if has_id || has_bytes {
        if in_block {
          return String::from(
            "write `i\"…\"` for `id` or `b\"…\"` for `bytes` (or a typed form such as \
             `ID(\"…\")` or `bytes(\"…\")`)",
          );
        }
        if has_kept {
          return format!(
            "write `ID(\"…\")`, `bytes(\"…\")`, or `{first_name}(\"…\")` to choose the member"
          );
        }
        return String::from(
          "write `ID(\"…\")` for `id` or `bytes(\"…\")` for `bytes` (or `i\"…\"` / `b\"…\"` \
           inside a `const { … }` block)",
        );
      }
      if has_kept {
        return if in_block {
          String::from(
            "name a constant of the custom scalar's own type (literals inside a `const { … }` \
             block cannot be kept as a custom scalar)",
          )
        } else {
          format!("write a typed form naming the custom scalar, such as `{first_name}(\"…\")`")
        };
      }
    }

    // 6. Unsuffixed integer/float or operator expression tied among numeric members.
    if matches!(
      raw_kind,
      RawKind::Int(_) | RawKind::Float(_) | RawKind::Unary(_) | RawKind::Binary(_)
    ) {
      let first_prim = tied.iter().find_map(|&t| {
        if let Some(Shape::Named(d)) = self.builder.ty_shape(t)
          && self.primitive(d).is_some()
        {
          Some(self.expected_name(Some(t)))
        } else {
          None
        }
      });
      if let Some(prim_name) = first_prim {
        return format!(
          "add a type suffix (such as `…{prim_name}`) or wrap the value in `{first_name}(…)`"
        );
      }
    }

    // 7. Custom scalar tie.
    if tied.iter().any(|&t| self.is_kept_scalar_ty(Some(t))) {
      return if in_block {
        String::from(
          "name a constant of the custom scalar's own type (literals inside a `const { … }` \
           block cannot be kept as a custom scalar)",
        )
      } else {
        format!("write a typed form naming the member, such as `{first_name}(…)`")
      };
    }

    // 8. Interface tie (on `Typed` / `TypedObject` / `Path`).
    if tied.iter().all(|&t| {
      matches!(
        self.builder.ty_shape(t),
        Some(Shape::Named(d)) if self.builder.def_kind(d) == Some(DefKind::Interface)
      )
    }) {
      return if matches!(site, Site::TypeDefault) {
        format!("disambiguate the interface member with `const {{ {first_name}(…) }}`")
      } else {
        format!("disambiguate the interface member with `{first_name}(…)`")
      };
    }

    format!("disambiguate with a typed form naming the chosen member, such as `{first_name}(…)`")
  }

  /// Reports that a typed form `t_ty` is not a member of `union_ty`.
  fn report_union_typed_mismatch(
    &mut self,
    at: Location,
    t_ty: TyId,
    union_ty: TyId,
    flat_idx: usize,
    mode: Mode,
  ) {
    let Mode::Written(site) = mode else {
      return;
    };
    let (code, label) = site.refusal();
    let actual_name = self.expected_name(Some(t_ty));
    let union_name = self.expected_name(Some(union_ty));
    let member_tys: Vec<TyId> = self.unions.flattened[flat_idx]
      .leaves
      .iter()
      .map(|leaf| leaf.ty)
      .collect();
    let members_list = self.format_member_list(&member_tys);
    self.reporter.report(
      Diagnostic::builder(code, at)
        .message(format!(
          "`{actual_name}` is not a member of the union `{union_name}`"
        ))
        .primary_label(label)
        .help(format!(
          "expected a value fitting one of `{union_name}`'s members: {members_list}"
        ))
        .build(),
    );
  }

  /// Reports that a node fits no member of `union_ty`, listing its flattened members in help
  /// (or §4.5:797's member-path help when `member_hint_ty` is `Some`).
  fn report_union_no_match(
    &mut self,
    at: Location,
    _node: u32,
    union_ty: TyId,
    flat_idx: usize,
    mode: Mode,
    member_hint_ty: Option<TyId>,
  ) {
    let Mode::Written(site) = mode else {
      return;
    };
    let (code, label) = site.refusal();
    let union_name = self.expected_name(Some(union_ty));
    let help: Cow<'static, str> = if let Some(member_ty) = member_hint_ty {
      let member_name = self.expected_name(Some(member_ty));
      Cow::Owned(format!(
        "a member's path stands for its default only in a definition's own default or an output \
         field's default; write `{member_name} {{ … }}` or `{member_name}(…)` here"
      ))
    } else {
      let member_tys: Vec<TyId> = self.unions.flattened[flat_idx]
        .leaves
        .iter()
        .map(|leaf| leaf.ty)
        .collect();
      let members_list = self.format_member_list(&member_tys);
      Cow::Owned(format!(
        "expected a value fitting one of `{union_name}`'s members: {members_list}"
      ))
    };
    self.reporter.report(
      Diagnostic::builder(code, at)
        .message(format!(
          "this value does not fit any member of the union `{union_name}`"
        ))
        .primary_label(label)
        .help(help)
        .build(),
    );
  }

  /// Formats up to [`MAX_HELP_MEMBERS`] member types as `` `A`, `B`, … ``.
  fn format_member_list(&self, tys: &[TyId]) -> String {
    let mut out = String::new();
    let shown = tys.len().min(MAX_HELP_MEMBERS);
    for (idx, &ty) in tys.iter().take(shown).enumerate() {
      if idx > 0 {
        out.push_str(", ");
      }
      out.push('`');
      out.push_str(&self.expected_name(Some(ty)));
      out.push('`');
    }
    if tys.len() > MAX_HELP_MEMBERS {
      out.push_str(", …");
    }
    out
  }
}
