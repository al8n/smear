//! Lowering schema values and defaults to Rust expressions (design §8.2, §8.3; plan §1 rows 15,
//! 20, 21; PG4, PG6, PG8).

use std::{collections::BTreeMap, rc::Rc};

use proc_macro2::Span;
use smear_compiler::graphqlx::{
  Collection, DefId, Diagnostic, LiteralKind, MemberId, Model, ObjectEntry, TyId, TyKind, ValueId,
  ValueKind,
};
use syn::{
  AngleBracketedGenericArguments, Attribute, Block, Expr, ExprArray, ExprBlock, ExprCall,
  ExprMacro, ExprMethodCall, ExprPath, ExprTuple, GenericArgument, Ident, LitByteStr, Local,
  LocalInit, Macro, MacroDelimiter, Pat, PatIdent, Path, PathArguments, PathSegment, Stmt, Token,
  Type, TypePath,
  ext::IdentExt,
  parse_quote,
  punctuated::Punctuated,
  visit_mut::{self, VisitMut},
};
use tokora::diagnostic::Location;
use vitrina_codegen::Family;

use crate::{
  DiagnosticKind, GenCx, RustType, Shape, base,
  facts::{self, TypeKey, canonical},
  kinds::{ctor, is_deprecated},
  names::{Names, methods},
  rust_type::{FloatWidth, Leaf, Lower, MapKind, SetKind},
  tree::Heap,
};

pub(crate) mod number;

/// Maximum inline expression nesting depth before sub-expressions are hoisted into ordered `let`
/// bindings, keeping AST depth O(1) for `vitrina`, `syn`, `prettyplease`, and `Drop`.
const MAX_INLINE_DEPTH: usize = 16;

/// Maximum consecutive chained `.with_*` / `.maybe_with_*` calls on one receiver before hoisting
/// the receiver into a local `let` binding, keeping wide literals shallow and linear to construct.
const MAX_INLINE_CHAIN: usize = 16;

/// A lowered Rust expression and whether it may stand inside a `const fn` (design §8.2).
#[derive(Clone, Debug)]
pub(crate) struct Lowered {
  pub(crate) expr: Expr,
  pub(crate) constant: bool,
}

/// Lowers `value_id` at `at` iteratively with bounded expression depth (design §8.2, PG6).
///
/// Reports `smear::codegen::unlowered-value`, `smear::codegen::unresolved`, or
/// `smear::codegen::unsupported` and returns `None` when the value has no Rust expression.
pub(crate) fn lower(
  cx: &mut GenCx<'_, '_>,
  owner_def: DefId,
  value_id: ValueId,
  at: &RustType,
) -> Option<Lowered> {
  let root = match at.lower_rc() {
    Some(recipe) => recipe,
    None => {
      // PG6: an override type built with `RustType::new` or replaced via `set_ty` lowers as a
      // route's type, with `null` and `Some` following its `Shape`.
      opaque_recipe(at)
    }
  };
  lower_iterative(cx, owner_def, value_id, root)
}

/// Synthesizes the lowering recipe for an opaque `RustType` (`lower == None`, plan §1 row 15).
pub(crate) fn opaque_recipe(at: &RustType) -> Rc<Lower> {
  Rc::new(match at.shape() {
    Shape::Option { inner } => Lower::Option(
      Box::new(inner.clone()),
      Rc::new(Lower::Leaf(Leaf::Routed {
        key: canonical(inner),
        ty: Box::new(inner.clone()),
      })),
    ),
    _ => Lower::Leaf(Leaf::Routed {
      key: canonical(at.ty()),
      ty: Box::new(at.ty().clone()),
    }),
  })
}

/// Whether `kind` is `null`, either coerced (`ValueKind::Null`) or kept as written inside a
/// generic definition (`ValueKind::Literal(LiteralKind::Null)`, T4 population 2).
pub(crate) fn is_null_value(kind: ValueKind<'_>) -> bool {
  matches!(kind, ValueKind::Null)
    || matches!(kind, ValueKind::Literal(lit) if lit.kind() == LiteralKind::Null)
}

/// Substitutes instantiated generic arguments `(args, arg_tys)` of `owner` into a field's `Lower`
/// recipe (design §8.2, CG2), sharing the recipe in O(1) when no parameter substitution applies.
pub(crate) fn substitute_lower(
  names: &Names,
  recipe: &Rc<Lower>,
  owner: DefId,
  args: &[Rc<Lower>],
  arg_tys: &[Type],
) -> Rc<Lower> {
  if args.is_empty() || !recipe.mentions_param() {
    return Rc::clone(recipe);
  }
  let mut bindings: Vec<(String, Type, Type)> = Vec::with_capacity(args.len());
  for (idx, (arg_lower, arg_ty)) in args.iter().zip(arg_tys.iter()).enumerate() {
    if let Some(ident) = names.type_param(owner, idx as u32) {
      let non_null_ty = match arg_lower.as_ref() {
        Lower::Option(inner_ty, _) => (**inner_ty).clone(),
        _ => arg_ty.clone(),
      };
      bindings.push((ident.unraw().to_string(), arg_ty.clone(), non_null_ty));
    }
  }
  substitute_lower_inner(recipe, owner, args, &bindings)
}

fn substitute_lower_inner(
  recipe: &Rc<Lower>,
  owner: DefId,
  args: &[Rc<Lower>],
  bindings: &[(String, Type, Type)],
) -> Rc<Lower> {
  match recipe.as_ref() {
    Lower::Option(ty, inner) => Rc::new(Lower::Option(
      Box::new(substitute_type(ty, bindings)),
      substitute_lower_inner(inner, owner, args, bindings),
    )),
    Lower::Box(inner) => Rc::new(Lower::Box(substitute_lower_inner(
      inner, owner, args, bindings,
    ))),
    Lower::Vec(ty, elem) => Rc::new(Lower::Vec(
      Box::new(substitute_type(ty, bindings)),
      substitute_lower_inner(elem, owner, args, bindings),
    )),
    Lower::Leaf(leaf) => match leaf {
      Leaf::Param {
        def,
        index,
        non_null,
      } if *def == owner => {
        let Some(arg) = args.get(*index as usize) else {
          return Rc::clone(recipe);
        };
        if *non_null {
          match arg.as_ref() {
            Lower::Option(_, inner) => Rc::clone(inner),
            Lower::Leaf(Leaf::Param { def, index, .. }) => Rc::new(Lower::Leaf(Leaf::Param {
              def: *def,
              index: *index,
              non_null: true,
            })),
            _ => Rc::clone(arg),
          }
        } else {
          Rc::clone(arg)
        }
      }
      Leaf::Map {
        kind,
        key,
        value,
        key_ty,
        value_ty,
      } => Rc::new(Lower::Leaf(Leaf::Map {
        kind: *kind,
        key: substitute_lower_inner(key, owner, args, bindings),
        value: substitute_lower_inner(value, owner, args, bindings),
        key_ty: Box::new(substitute_type(key_ty, bindings)),
        value_ty: Box::new(substitute_type(value_ty, bindings)),
      })),
      Leaf::Set {
        kind,
        member,
        member_ty,
      } => Rc::new(Lower::Leaf(Leaf::Set {
        kind: *kind,
        member: substitute_lower_inner(member, owner, args, bindings),
        member_ty: Box::new(substitute_type(member_ty, bindings)),
      })),
      Leaf::Generated {
        def,
        args: nested_args,
        arg_tys: nested_tys,
      } => Rc::new(Lower::Leaf(Leaf::Generated {
        def: *def,
        args: nested_args
          .iter()
          .map(|a| substitute_lower_inner(a, owner, args, bindings))
          .collect(),
        arg_tys: nested_tys
          .iter()
          .map(|t| substitute_type(t, bindings))
          .collect(),
      })),
      Leaf::ExternGeneric {
        def,
        key,
        collection,
        holds_args,
        args: nested_args,
        arg_tys: nested_tys,
      } => Rc::new(Lower::Leaf(Leaf::ExternGeneric {
        def: *def,
        key: key.clone(),
        collection: *collection,
        holds_args: *holds_args,
        args: nested_args
          .iter()
          .map(|a| substitute_lower_inner(a, owner, args, bindings))
          .collect(),
        arg_tys: nested_tys
          .iter()
          .map(|t| substitute_type(t, bindings))
          .collect(),
      })),
      _ => Rc::clone(recipe),
    },
  }
}

struct TypeSubst<'a> {
  bindings: &'a [(String, Type, Type)],
}

impl VisitMut for TypeSubst<'_> {
  fn visit_type_mut(&mut self, ty: &mut Type) {
    if let Type::Path(tp) = ty
      && tp.qself.is_none()
      && tp.path.leading_colon.is_none()
    {
      let segs: Vec<_> = tp.path.segments.iter().collect();
      if segs.len() == 1 && segs[0].arguments.is_none() {
        let name = segs[0].ident.unraw().to_string();
        if let Some((_, arg_ty, _)) = self.bindings.iter().find(|(n, _, _)| *n == name) {
          *ty = arg_ty.clone();
          return;
        }
      } else if segs.len() == 2
        && segs[0].arguments.is_none()
        && segs[1].ident == "NonNull"
        && segs[1].arguments.is_none()
      {
        let name = segs[0].ident.unraw().to_string();
        if let Some((_, _, non_null_ty)) = self.bindings.iter().find(|(n, _, _)| *n == name) {
          *ty = non_null_ty.clone();
          return;
        }
      }
    }
    visit_mut::visit_type_mut(self, ty);
  }
}

fn substitute_type(ty: &Type, bindings: &[(String, Type, Type)]) -> Type {
  let mut out = ty.clone();
  TypeSubst { bindings }.visit_type_mut(&mut out);
  out
}

/// Rebuilds a `syn::Type` from a `Lower` recipe relative to the current `GenCx`'s emitting module,
/// preserving user-supplied Rust paths (`@repr`, `@extern`) while computing every generated item's
/// `super::…` path for `cx.module()`.
fn render_lower_type(cx: &GenCx<'_, '_>, lower: &Lower) -> Option<Type> {
  match lower {
    Lower::Option(_, inner) => {
      let inner_ty = render_lower_type(cx, inner)?;
      Some(path_to_type(
        parse_quote!(::core::option::Option),
        vec![inner_ty],
      ))
    }
    Lower::Box(inner) => {
      let box_path = cx.tables().tree().heap(Heap::Box)?;
      let inner_ty = render_lower_type(cx, inner)?;
      Some(path_to_type(box_path, vec![inner_ty]))
    }
    Lower::Vec(_, elem) => {
      let vec_path = cx.tables().tree().heap(Heap::Vec)?;
      let elem_ty = render_lower_type(cx, elem)?;
      Some(path_to_type(vec_path, vec![elem_ty]))
    }
    Lower::Leaf(leaf) => match leaf {
      Leaf::Bool => Some(parse_quote!(::core::primitive::bool)),
      Leaf::Char => Some(parse_quote!(::core::primitive::char)),
      Leaf::Float(FloatWidth::F32) => Some(parse_quote!(::core::primitive::f32)),
      Leaf::Float(FloatWidth::F64) => Some(parse_quote!(::core::primitive::f64)),
      Leaf::Int { signed, width } => {
        let name = format!("{}{}", if *signed { "i" } else { "u" }, width);
        let ident = Ident::new(&name, Span::call_site());
        Some(parse_quote!(::core::primitive::#ident))
      }
      Leaf::NonZero { signed, width } => {
        let name = format!("{}{}", if *signed { "i" } else { "u" }, width);
        let ident = Ident::new(&name, Span::call_site());
        Some(parse_quote!(::core::num::NonZero<::core::primitive::#ident>))
      }
      Leaf::String | Leaf::Id => Some(parse_quote!(::packvec::Utf8Bytes)),
      Leaf::Bytes => Some(parse_quote!(::packvec::Bytes)),
      Leaf::Map {
        kind, key, value, ..
      } => {
        let heap = match kind {
          MapKind::BTree => Heap::BTreeMap,
          MapKind::Hash => Heap::HashMap,
        };
        let path = cx.tables().tree().heap(heap)?;
        let k = render_lower_type(cx, key)?;
        let v = render_lower_type(cx, value)?;
        Some(path_to_type(path, vec![k, v]))
      }
      Leaf::Set { kind, member, .. } => {
        let heap = match kind {
          SetKind::BTree => Heap::BTreeSet,
          SetKind::Hash => Heap::HashSet,
        };
        let path = cx.tables().tree().heap(heap)?;
        let m = render_lower_type(cx, member)?;
        Some(path_to_type(path, vec![m]))
      }
      Leaf::Generated { def, args, .. } => {
        let path = cx.path_to(*def)?;
        let rendered: Option<Vec<Type>> =
          args.iter().map(|arg| render_lower_type(cx, arg)).collect();
        Some(path_to_type(path, rendered?))
      }
      Leaf::Param {
        def,
        index,
        non_null,
      } => {
        let ident = cx.tables().names().type_param(*def, *index)?.clone();
        if *non_null {
          Some(parse_quote!(#ident::NonNull))
        } else {
          Some(parse_quote!(#ident))
        }
      }
      Leaf::ExternGeneric { def, args, .. } => {
        let path = cx.tables().reprs().generic_path(*def)?.clone();
        let rendered: Option<Vec<Type>> =
          args.iter().map(|arg| render_lower_type(cx, arg)).collect();
        Some(path_to_type(path, rendered?))
      }
      Leaf::Routed { ty, .. } => Some((**ty).clone()),
    },
  }
}

/// Attaches `type_args` (if non-empty) to `path`'s last segment and wraps it in `Type::Path`.
fn path_to_type(mut path: Path, type_args: Vec<Type>) -> Type {
  if !type_args.is_empty()
    && let Some(last) = path.segments.last_mut()
  {
    last.arguments = PathArguments::AngleBracketed(AngleBracketedGenericArguments {
      colon2_token: None,
      lt_token: Default::default(),
      args: type_args.into_iter().map(GenericArgument::Type).collect(),
      gt_token: Default::default(),
    });
  }
  Type::Path(TypePath {
    attrs: Vec::new(),
    qself: None,
    path,
  })
}

/// Lowered intermediate expression with its `const`ness, AST nesting depth, and consecutive
/// builder chain length.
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

/// One chained builder call on an input object constructor.
enum BuilderStep {
  /// `.maybe_with_<field>(::core::option::Option::None)`.
  MaybeWithNone {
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

/// One pending builder step and its optional child value/recipe to lower.
struct BuilderOp {
  step: BuilderStep,
  child: Option<(ValueId, Rc<Lower>)>,
}

/// Payload for `Task::CallNew` (boxed to keep `Task` compact on the work stack).
struct CallNewTask {
  struct_path: Path,
  rendered_args: Vec<Type>,
  ctor_const: bool,
  param_count: usize,
}

/// Explicit work-stack item for iterative, constant-call-depth value lowering.
enum Task {
  Lower {
    value_id: ValueId,
    recipe: Rc<Lower>,
  },
  /// Lowers an omitted bare-parameter field through its instantiated `Lower` recipe (preserving
  /// outer `Box` wrappers from `@heap` around `Option::None`).
  LowerOmittedNull {
    value_id: ValueId,
    recipe: Rc<Lower>,
  },
  WrapSome,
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

/// Lowers `value_id` against `root_recipe` iteratively using an explicit work stack.
fn lower_iterative(
  cx: &mut GenCx<'_, '_>,
  owner_def: DefId,
  value_id: ValueId,
  root_recipe: Rc<Lower>,
) -> Option<Lowered> {
  let mut work: Vec<Task> = vec![Task::Lower {
    value_id,
    recipe: root_recipe,
  }];
  let mut results: Vec<ValueResult> = Vec::new();
  let mut flushed_len = 0usize;
  let mut hoist = HoistCtx::new();

  while let Some(task) = work.pop() {
    match task {
      Task::Lower { value_id, recipe } => {
        dispatch_lower(cx, owner_def, value_id, recipe, &mut work, &mut results)?;
      }
      Task::LowerOmittedNull { value_id, recipe } => match recipe.as_ref() {
        Lower::Option(_, _) => {
          results.push(ValueResult::new(option_none_expr(), true, 0));
        }
        Lower::Box(inner) => {
          let at = cx.model().value(value_id).location();
          let Some(box_path) = cx.tables().tree().heap(Heap::Box) else {
            report_unsupported(cx, at, "this tree's tier has no `Box` path");
            return None;
          };
          let inner = Rc::clone(inner);
          work.push(Task::WrapBox { box_path });
          work.push(Task::LowerOmittedNull {
            value_id,
            recipe: inner,
          });
        }
        _ => {
          report_unlowered_value(cx, value_id);
          return None;
        }
      },
      Task::WrapSome => {
        let raw = results.pop().expect("WrapSome child");
        flushed_len = flushed_len.min(results.len());
        let child = bound_single(&mut hoist, &mut results, &mut flushed_len, raw);
        let expr = expr_call(parse_quote!(::core::option::Option::Some), vec![child.expr]);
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
          ctor_const,
          param_count,
        } = *call;
        let start = results.len() - param_count;
        let mut children: Vec<ValueResult> = results.drain(start..).collect();
        flushed_len = flushed_len.min(results.len());
        bound_ordered_slice(&mut hoist, &mut results, &mut flushed_len, &mut children);

        let mut is_const = ctor_const;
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
        BuilderStep::MaybeWithNone {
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
          let call = expr_method_call(recv.expr, method, vec![option_none_expr()]);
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
  Some(Lowered {
    expr: hoist.finish(final_res.expr),
    constant: final_res.constant,
  })
}

/// Dispatches one `Task::Lower` step onto `work` or pushes an immediate leaf result onto `results`.
fn dispatch_lower(
  cx: &mut GenCx<'_, '_>,
  owner_def: DefId,
  value_id: ValueId,
  recipe: Rc<Lower>,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
) -> Option<()> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  if matches!(value.kind(), ValueKind::Unresolved) {
    cx.report_unresolved(at, "this value did not resolve");
    return None;
  }

  match recipe.as_ref() {
    Lower::Option(_, inner) => {
      if is_null_value(value.kind()) {
        results.push(ValueResult::new(option_none_expr(), true, 0));
        return Some(());
      }
      work.push(Task::WrapSome);
      work.push(Task::Lower {
        value_id,
        recipe: Rc::clone(inner),
      });
      Some(())
    }
    Lower::Box(inner) => {
      let Some(box_path) = cx.tables().tree().heap(Heap::Box) else {
        report_unsupported(cx, at, "this tree's tier has no `Box` path");
        return None;
      };
      work.push(Task::WrapBox { box_path });
      work.push(Task::Lower {
        value_id,
        recipe: Rc::clone(inner),
      });
      Some(())
    }
    Lower::Vec(_, elem_lower) => {
      let ValueKind::List(items) = value.kind() else {
        report_unlowered_value(cx, value_id);
        return None;
      };
      if items.is_empty() {
        let Some(vec_path) = cx.tables().tree().heap(Heap::Vec) else {
          report_unsupported(cx, at, "this tree's tier has no `Vec` path");
          return None;
        };
        let path = path_append_ident(vec_path, Ident::new("new", Span::call_site()));
        results.push(ValueResult::new(expr_call(path, Vec::new()), true, 1));
        return Some(());
      }
      let Some(vec_macro) = cx.tables().tree().heap(Heap::VecMacro) else {
        report_unsupported(cx, at, "this tree's tier has no `vec!` path");
        return None;
      };
      work.push(Task::VecNext {
        list_id: value_id,
        vec_macro,
        elem_recipe: Rc::clone(elem_lower),
        next_idx: 0,
        len: items.len(),
      });
      Some(())
    }
    Lower::Leaf(leaf) => dispatch_leaf(cx, owner_def, value_id, leaf, work, results),
  }
}

/// Dispatches one leaf lowering recipe onto `work` or pushes an immediate result onto `results`.
fn dispatch_leaf(
  cx: &mut GenCx<'_, '_>,
  owner_def: DefId,
  value_id: ValueId,
  leaf: &Leaf,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
) -> Option<()> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  // T4 population 3: a `Literal` kept at an unresolved type is `unresolved`, not `unlowered-value`.
  if matches!(value.kind(), ValueKind::Literal(_))
    && matches!(model.ty(value.ty()).kind(), TyKind::Unresolved)
  {
    cx.report_unresolved(at, "this value did not resolve");
    return None;
  }

  let push_leaf = |results: &mut Vec<ValueResult>, lowered: Lowered| {
    results.push(ValueResult::new(lowered.expr, lowered.constant, 1));
  };

  match leaf {
    Leaf::Bool => match value.kind() {
      ValueKind::Bool(flag) => {
        push_leaf(
          results,
          Lowered {
            expr: parse_quote!(#flag),
            constant: true,
          },
        );
        Some(())
      }
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::Char => match value.kind() {
      ValueKind::Char(ch) => {
        push_leaf(
          results,
          Lowered {
            expr: parse_quote!(#ch),
            constant: true,
          },
        );
        Some(())
      }
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::Int { signed, width } => match value.kind() {
      ValueKind::Int(int) => match number::lower_int(int, *signed, *width) {
        Some(expr) => {
          push_leaf(
            results,
            Lowered {
              expr,
              constant: true,
            },
          );
          Some(())
        }
        None => {
          report_primitive_range(cx, at);
          None
        }
      },
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::Float(width) => match value.kind() {
      ValueKind::Float(float) => match number::lower_float(float.to_f64(), *width) {
        Some(expr) => {
          push_leaf(
            results,
            Lowered {
              expr,
              constant: true,
            },
          );
          Some(())
        }
        None => {
          report_primitive_range(cx, at);
          None
        }
      },
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::NonZero { signed, width } => match value.kind() {
      ValueKind::Int(int) => match number::lower_non_zero(int, *signed, *width) {
        Some(expr) => {
          push_leaf(
            results,
            Lowered {
              expr,
              constant: true,
            },
          );
          Some(())
        }
        None => {
          report_primitive_range(cx, at);
          None
        }
      },
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::String => match value.kind() {
      ValueKind::String(text) => {
        push_leaf(
          results,
          Lowered {
            expr: parse_quote!(<::packvec::Utf8Bytes>::from_static(#text)),
            constant: true,
          },
        );
        Some(())
      }
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::Id => match value.kind() {
      ValueKind::String(text) => {
        push_leaf(
          results,
          Lowered {
            expr: parse_quote!(<::packvec::Utf8Bytes>::from_static(#text)),
            constant: true,
          },
        );
        Some(())
      }
      ValueKind::Int(int) => {
        let digits = int
          .to_i128()
          .map_or_else(|| int.text().to_owned(), |n| n.to_string());
        push_leaf(
          results,
          Lowered {
            expr: parse_quote!(<::packvec::Utf8Bytes>::from_static(#digits)),
            constant: true,
          },
        );
        Some(())
      }
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::Bytes => match value.kind() {
      ValueKind::Bytes(bytes) => {
        let lit = LitByteStr::new(bytes, Span::call_site());
        push_leaf(
          results,
          Lowered {
            expr: parse_quote!(<::packvec::Bytes>::from_static(#lit)),
            constant: true,
          },
        );
        Some(())
      }
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::Map {
      kind,
      key,
      value: val_lower,
      ..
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
    Leaf::Set { kind, member, .. } => dispatch_set(
      cx,
      value_id,
      Some(*kind),
      None,
      Rc::clone(member),
      work,
      results,
    ),
    Leaf::ExternGeneric {
      def,
      key,
      collection,
      args,
      ..
    } => match (collection, args.as_slice()) {
      (Some(Collection::Map), [key_lower, val_lower]) => dispatch_map(
        cx,
        value_id,
        facts::std_map_kind(key),
        cx.tables().reprs().generic_path(*def).cloned(),
        Rc::clone(key_lower),
        Rc::clone(val_lower),
        work,
        results,
      ),
      (Some(Collection::Set), [member]) => dispatch_set(
        cx,
        value_id,
        facts::std_set_kind(key),
        cx.tables().reprs().generic_path(*def).cloned(),
        Rc::clone(member),
        work,
        results,
      ),
      _ => {
        report_unlowered_value(cx, value_id);
        None
      }
    },
    Leaf::Generated { def, args, arg_tys } => {
      dispatch_generated(cx, owner_def, value_id, *def, args, arg_tys, work, results)
    }
    Leaf::Param { .. } => {
      report_unlowered_value(cx, value_id);
      None
    }
    Leaf::Routed { key, .. } => {
      let lowered = lower_routed(cx, value_id, key)?;
      push_leaf(results, lowered);
      Some(())
    }
  }
}

/// Dispatches a map literal (`BTreeMap`, `HashMap`, or extern `@map`).
#[allow(
  clippy::too_many_arguments,
  reason = "passes lowering context, effective map kind, optional routed path, and iterative stacks"
)]
fn dispatch_map(
  cx: &mut GenCx<'_, '_>,
  value_id: ValueId,
  kind: Option<MapKind>,
  routed_path: Option<Path>,
  key_lower: Rc<Lower>,
  val_lower: Rc<Lower>,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
) -> Option<()> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();
  let ValueKind::Map(entries) = value.kind() else {
    report_unlowered_value(cx, value_id);
    return None;
  };
  if entries.is_empty() {
    if kind == Some(MapKind::BTree) {
      let Some(path) = routed_path.or_else(|| cx.tables().tree().heap(Heap::BTreeMap)) else {
        report_unsupported(cx, at, "this tree's tier has no `BTreeMap` path");
        return None;
      };
      let new_path = path_append_ident(path, Ident::new("new", Span::call_site()));
      results.push(ValueResult::new(expr_call(new_path, Vec::new()), true, 1));
      return Some(());
    }
    results.push(ValueResult::new(
      parse_quote!(::core::default::Default::default()),
      false,
      1,
    ));
    return Some(());
  }

  work.push(Task::MapNext {
    map_id: value_id,
    key_recipe: key_lower,
    val_recipe: val_lower,
    next_idx: 0,
    len: entries.len(),
  });
  Some(())
}

/// Dispatches a set literal (`BTreeSet`, `HashSet`, or extern `@set`).
#[allow(
  clippy::too_many_arguments,
  reason = "passes lowering context, effective set kind, optional routed path, and iterative stacks"
)]
fn dispatch_set(
  cx: &mut GenCx<'_, '_>,
  value_id: ValueId,
  kind: Option<SetKind>,
  routed_path: Option<Path>,
  member_lower: Rc<Lower>,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
) -> Option<()> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();
  let ValueKind::Set(items) = value.kind() else {
    report_unlowered_value(cx, value_id);
    return None;
  };
  if items.is_empty() {
    if kind == Some(SetKind::BTree) {
      let Some(path) = routed_path.or_else(|| cx.tables().tree().heap(Heap::BTreeSet)) else {
        report_unsupported(cx, at, "this tree's tier has no `BTreeSet` path");
        return None;
      };
      let new_path = path_append_ident(path, Ident::new("new", Span::call_site()));
      results.push(ValueResult::new(expr_call(new_path, Vec::new()), true, 1));
      return Some(());
    }
    results.push(ValueResult::new(
      parse_quote!(::core::default::Default::default()),
      false,
      1,
    ));
    return Some(());
  }

  work.push(Task::SetNext {
    set_id: value_id,
    member_recipe: member_lower,
    next_idx: 0,
    len: items.len(),
  });
  Some(())
}

/// Dispatches a value of a generated item: unit enum, `@oneOf` value enum, or input object struct.
#[allow(
  clippy::too_many_arguments,
  reason = "passes lowering context, enclosing owner def, value id, target def, generic args, and stacks"
)]
fn dispatch_generated(
  cx: &mut GenCx<'_, '_>,
  owner_def: DefId,
  value_id: ValueId,
  def_id: DefId,
  args: &[Rc<Lower>],
  arg_tys: &[Type],
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
) -> Option<()> {
  let model = cx.model();
  let value = model.value(value_id);
  match value.kind() {
    ValueKind::Enum(enum_ref) => {
      let enum_path = cx.path_to(enum_ref.def())?;
      let variant = cx.tables().variant_name(enum_ref.value()).cloned()?;
      let mut expr = expr_path(path_append_ident(enum_path, variant));
      let mut depth = 1usize;
      if is_deprecated(model, model.member(enum_ref.value())) {
        expr = expr_allow_deprecated(expr);
        depth += 1;
      }
      results.push(ValueResult::new(expr, true, depth));
      Some(())
    }
    ValueKind::Object(entries) => {
      let def = model.def(def_id);
      if base::is_one_of(model, cx.sources(), def) {
        dispatch_one_of(cx, def_id, args, arg_tys, entries, value_id, work)
      } else {
        dispatch_input_object(
          cx, owner_def, def_id, args, arg_tys, entries, value_id, work,
        )
      }
    }
    _ => {
      report_unlowered_value(cx, value_id);
      None
    }
  }
}

/// Dispatches a `@oneOf` input object value to its single variant constructor, rebuilding any
/// generic type arguments relative to the current emitting module.
fn dispatch_one_of(
  cx: &mut GenCx<'_, '_>,
  def_id: DefId,
  args: &[Rc<Lower>],
  arg_tys: &[Type],
  entries: &[ObjectEntry],
  value_id: ValueId,
  work: &mut Vec<Task>,
) -> Option<()> {
  let [entry] = entries else {
    report_unlowered_value(cx, value_id);
    return None;
  };
  let enum_path = cx.path_to(def_id)?;
  let rendered_args: Vec<Type> = args
    .iter()
    .map(|arg| render_lower_type(cx, arg))
    .collect::<Option<Vec<_>>>()?;
  let variant = cx.tables().variant_name(entry.field()).cloned()?;
  let field_rt = cx.field_type(entry.field()).cloned()?;
  let recipe = match field_rt.lower_rc() {
    Some(base_recipe) => substitute_lower(cx.tables().names(), &base_recipe, def_id, args, arg_tys),
    None => opaque_recipe(&field_rt),
  };
  let deprecated = is_deprecated(cx.model(), cx.model().member(entry.field()));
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
  Some(())
}

/// Dispatches a regular input object value to `Path::new(…)` plus builder steps (design §8.2;
/// plan §1 row 21, Review Focus 3, PG4, CG2), rebuilding generic type arguments relative to the
/// current emitting module and never descending into filled entries `new` already initializes.
#[allow(
  clippy::too_many_arguments,
  reason = "passes lowering context, owner def, target def, generic args, object entries, and work stack"
)]
fn dispatch_input_object(
  cx: &mut GenCx<'_, '_>,
  owner_def: DefId,
  def_id: DefId,
  args: &[Rc<Lower>],
  arg_tys: &[Type],
  entries: &[ObjectEntry],
  value_id: ValueId,
  work: &mut Vec<Task>,
) -> Option<()> {
  if cx.tables().ctors().is_cyclic_call(owner_def, def_id) {
    report_cyclic_default(cx, value_id, def_id);
    return None;
  }

  let model = cx.model();
  let struct_path = cx.path_to(def_id)?;
  let rendered_args: Vec<Type> = args
    .iter()
    .map(|arg| render_lower_type(cx, arg))
    .collect::<Option<Vec<_>>>()?;

  let new_params = cx.tables().ctors().new_params(def_id);
  let ctor_const = cx.tables().ctors().is_const(def_id);
  let mut new_tasks: Vec<Task> = Vec::with_capacity(new_params.len());
  if !new_params.is_empty() {
    let mut by_field: BTreeMap<MemberId, ObjectEntry> = BTreeMap::new();
    for &entry in entries {
      by_field.insert(entry.field(), entry);
    }
    for &field_id in new_params {
      let field_rt = cx.field_type(field_id).cloned()?;
      let recipe = match field_rt.lower_rc() {
        Some(base_recipe) => {
          substitute_lower(cx.tables().names(), &base_recipe, def_id, args, arg_tys)
        }
        None => opaque_recipe(&field_rt),
      };
      let Some(entry) = by_field.get(&field_id) else {
        // CG2: a parameter written bare `T` with no entry lowers null through its instantiated
        // recipe (yielding `Option::None`, or `Box::new(Option::None)` under `@heap`).
        if ctor::is_bare_param(model, field_id) {
          new_tasks.push(Task::LowerOmittedNull { value_id, recipe });
          continue;
        }
        report_unlowered_value(cx, value_id);
        return None;
      };
      new_tasks.push(Task::Lower {
        value_id: entry.value(),
        recipe,
      });
    }
  }

  let mut builder_ops: Vec<BuilderOp> = Vec::new();
  for &entry in entries {
    let field_id = entry.field();
    if ctor::is_new_param(model, cx.tables().rust_attrs(), field_id) {
      continue;
    }
    let written = entry.name().is_some();
    let has_rust_default = cx.tables().rust_attrs().default(field_id).is_some();
    // Plan §1 row 21 / Review Focus 3: a filled entry whose field `new` already starts at the
    // schema's own default is never descended into.
    if !written && !has_rust_default {
      continue;
    }

    let field_rt = cx.field_type(field_id).cloned()?;
    let field_ident = cx.tables().member_name(field_id).cloned()?;
    let plan = cx.tables().claims().plan(field_id).cloned()?;
    let stem = methods::field_stem(&field_ident);
    let val = model.value(entry.value());
    let val_at = val.location();
    let deprecated = is_deprecated(model, model.member(field_id));

    if is_null_value(val.kind()) {
      if !plan.has(Family::MaybeWith) {
        report_dropped_builder(cx, val_at, &format!("maybe_with_{stem}"));
        return None;
      }
      let name = methods::field_method_name(&stem, Family::MaybeWith, None)?;
      builder_ops.push(BuilderOp {
        step: BuilderStep::MaybeWithNone {
          method: Ident::new(&name, Span::call_site()),
          is_const: plan.is_const(Family::MaybeWith),
          deprecated,
        },
        child: None,
      });
    } else {
      if !plan.has(Family::With) {
        report_dropped_builder(cx, val_at, &format!("with_{stem}"));
        return None;
      }
      let base_recipe = match field_rt.lower_rc() {
        Some(r) => substitute_lower(cx.tables().names(), &r, def_id, args, arg_tys),
        None => opaque_recipe(&field_rt),
      };
      let unwrapped = match base_recipe.as_ref() {
        Lower::Option(_, inner) => Rc::clone(inner),
        _ => Rc::clone(&base_recipe),
      };
      let name = methods::field_method_name(&stem, Family::With, None)?;
      builder_ops.push(BuilderOp {
        step: BuilderStep::WithVal {
          method: Ident::new(&name, Span::call_site()),
          is_const: plan.is_const(Family::With),
          deprecated,
        },
        child: Some((entry.value(), unwrapped)),
      });
    }
  }

  // Push tasks in reverse Rust evaluation order so `new` args evaluate first, then `new(...)`,
  // then each builder argument followed immediately by its `.with_*`/`.maybe_with_*` call.
  for op in builder_ops.into_iter().rev() {
    work.push(Task::ApplyBuilder(op.step));
    if let Some((child_val, child_recipe)) = op.child {
      work.push(Task::Lower {
        value_id: child_val,
        recipe: child_recipe,
      });
    }
  }
  let param_count = new_tasks.len();
  work.push(Task::CallNew(Box::new(CallNewTask {
    struct_path,
    rendered_args,
    ctor_const,
    param_count,
  })));
  for task in new_tasks.into_iter().rev() {
    work.push(task);
  }
  Some(())
}

/// Lowers a value at a routed type (`@repr` at position, `@repr(for:)`, non-generic `@extern`, or
/// an opaque `RustType` override).
fn lower_routed(cx: &mut GenCx<'_, '_>, value_id: ValueId, key: &TypeKey) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let at = value.location();

  // PG8: primitive leaves run their range / finiteness check even when reached via a route.
  if let Some(prim) = routed_primitive(key) {
    return match (prim, value.kind()) {
      (RoutedPrim::Bool, ValueKind::Bool(flag)) => Some(Lowered {
        expr: parse_quote!(#flag),
        constant: true,
      }),
      (RoutedPrim::Char, ValueKind::Char(ch)) => Some(Lowered {
        expr: parse_quote!(#ch),
        constant: true,
      }),
      (RoutedPrim::Int { signed, width }, ValueKind::Int(int)) => {
        match number::lower_int(int, signed, width) {
          Some(expr) => Some(Lowered {
            expr,
            constant: true,
          }),
          None => report_primitive_range(cx, at),
        }
      }
      (RoutedPrim::Float(width), ValueKind::Float(float)) => {
        match number::lower_float(float.to_f64(), width) {
          Some(expr) => Some(Lowered {
            expr,
            constant: true,
          }),
          None => report_primitive_range(cx, at),
        }
      }
      _ => report_unlowered_value(cx, value_id),
    };
  }

  // Recorded literal constructor (design §8.2: e.g. `String::from` for `@repr(for: string, …)`).
  if let Some(info) = cx.tables().facts().get(key)
    && let Some(ctor_path) = info.literal()
    && let Some(text) = routed_literal_text(model, value.kind())
  {
    let expr = if info.is_literal_const() {
      parse_quote!(const { #ctor_path(#text) })
    } else {
      parse_quote!(#ctor_path(#text))
    };
    return Some(Lowered {
      expr,
      constant: info.is_literal_const(),
    });
  }

  // Opaque overrides targeting `String` on a tier without `String` report PG7 unsupported rather
  // than falling back to a higher tier's `String::from`.
  if key.as_str() == "alloc :: string :: String"
    && cx.tables().tree().heap(Heap::String).is_none()
    && routed_literal_text(model, value.kind()).is_some()
  {
    report_unsupported(cx, at, "this tree's tier has no `String` path");
    return None;
  }

  report_unlowered_value(cx, value_id)
}

/// Canonical fixed-width primitive identified from a routed [`TypeKey`].
#[derive(Clone, Copy)]
pub(crate) enum RoutedPrim {
  Bool,
  Char,
  Int { signed: bool, width: u32 },
  Float(FloatWidth),
}

/// Matches a canonical [`TypeKey`] against Rust's fixed-width primitives (PG8).
pub(crate) fn routed_primitive(key: &TypeKey) -> Option<RoutedPrim> {
  Some(match key.as_str() {
    "core :: primitive :: bool" => RoutedPrim::Bool,
    "core :: primitive :: char" => RoutedPrim::Char,
    "core :: primitive :: i8" => RoutedPrim::Int {
      signed: true,
      width: 8,
    },
    "core :: primitive :: i16" => RoutedPrim::Int {
      signed: true,
      width: 16,
    },
    "core :: primitive :: i32" => RoutedPrim::Int {
      signed: true,
      width: 32,
    },
    "core :: primitive :: i64" => RoutedPrim::Int {
      signed: true,
      width: 64,
    },
    "core :: primitive :: i128" => RoutedPrim::Int {
      signed: true,
      width: 128,
    },
    "core :: primitive :: u8" => RoutedPrim::Int {
      signed: false,
      width: 8,
    },
    "core :: primitive :: u16" => RoutedPrim::Int {
      signed: false,
      width: 16,
    },
    "core :: primitive :: u32" => RoutedPrim::Int {
      signed: false,
      width: 32,
    },
    "core :: primitive :: u64" => RoutedPrim::Int {
      signed: false,
      width: 64,
    },
    "core :: primitive :: u128" => RoutedPrim::Int {
      signed: false,
      width: 128,
    },
    "core :: primitive :: f32" => RoutedPrim::Float(FloatWidth::F32),
    "core :: primitive :: f64" => RoutedPrim::Float(FloatWidth::F64),
    _ => return None,
  })
}

/// Extracts the single text passed to a routed type's literal constructor (design §8.2, T11).
///
/// Custom scalar `ValueKind::Literal` values wait for Part 2 (`smear-lexer` string decoding).
pub(crate) fn routed_literal_text(model: &Model, kind: ValueKind<'_>) -> Option<String> {
  match kind {
    ValueKind::String(text) => Some(text.to_owned()),
    ValueKind::Bool(flag) => Some(if flag { "true" } else { "false" }.to_owned()),
    ValueKind::Char(ch) => Some(ch.to_string()),
    ValueKind::Int(int) => Some(int.text().to_owned()),
    ValueKind::Float(float) => Some(float.text().to_owned()),
    ValueKind::Enum(enum_ref) => Some(model.member(enum_ref.value()).name().to_owned()),
    _ => None,
  }
}

/// Direct AST constructors avoiding `parse_quote!` reparsing of arbitrarily large child expressions.
fn option_none_expr() -> Expr {
  parse_quote!(::core::option::Option::None)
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

/// Wraps an expression touching a deprecated member without reparsing `expr` (design §8.2, T9).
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

/// Reports `smear::codegen::unlowered-value` for a primitive out-of-range or non-finite value.
fn report_primitive_range(cx: &mut GenCx<'_, '_>, at: Location) -> Option<Lowered> {
  let kind = DiagnosticKind::UnloweredValue;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message("this value does not fit the target Rust primitive")
      .help("adjust the default value, change the Rust type, or supply `@rust(default: \"…\")`")
      .build(),
  );
  None
}

/// Reports `smear::codegen::unlowered-value` when lowering a field default would recursively call
/// `callee::new` from inside its own constructor cycle.
fn report_cyclic_default(cx: &mut GenCx<'_, '_>, value_id: ValueId, callee: DefId) {
  let model = cx.model();
  let at = model.value(value_id).location();
  let name = cx
    .rust_name(callee)
    .map_or_else(|| model.def(callee).name().to_owned(), ToString::to_string);
  let kind = DiagnosticKind::UnloweredValue;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "this default would recursively call `{name}::new` from inside its own constructor"
      ))
      .help(
        "break the constructor cycle by supplying `@rust(default: \"…\")` on a field in the cycle, \
         or change the default so it does not invoke the cycle",
      )
      .build(),
  );
}

/// Reports `smear::codegen::unlowered-value` when an input object literal needs a builder that
/// Stage 10 dropped due to a method-name collision.
fn report_dropped_builder(cx: &mut GenCx<'_, '_>, at: Location, method: &str) {
  let kind = DiagnosticKind::UnloweredValue;
  cx.report(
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
  );
}

/// Whether `root_ty` names any type parameter anywhere inside it (T4 population 2).
fn ty_mentions_param(model: &Model, root_ty: TyId) -> bool {
  let mut stack = vec![root_ty];
  while let Some(ty_id) = stack.pop() {
    match model.ty(ty_id).kind() {
      TyKind::Param(_) => return true,
      TyKind::List(elem) => stack.push(elem),
      TyKind::Named(named) => stack.extend(named.args().iter().copied()),
      _ => {}
    }
  }
  false
}

/// Reports `smear::codegen::unlowered-value` with help matched to the value's population.
fn report_unlowered_value(cx: &mut GenCx<'_, '_>, value_id: ValueId) -> Option<Lowered> {
  let model = cx.model();
  let value = model.value(value_id);
  let kind = DiagnosticKind::UnloweredValue;
  let (message, help) = match value.kind() {
    ValueKind::Literal(_) if ty_mentions_param(model, value.ty()) => (
      "this default inside a generic definition has no single Rust expression for every type \
       argument",
      "supply the field's default with `@rust(default: \"…\")` using an expression valid for \
       every type argument",
    ),
    ValueKind::Literal(_) => (
      "this literal has no Rust expression in this release",
      "record a literal constructor with `@rust(literal: \"…\")` beside the scalar's `@extern` \
       (Part 2), or supply the field's default with `@rust(default: \"…\")`",
    ),
    _ => (
      "this value has no Rust expression at its Rust type",
      "supply the field's default with `@rust(default: \"…\")`",
    ),
  };
  cx.report(
    Diagnostic::builder(kind.code(), value.location())
      .severity(kind.severity())
      .message(message)
      .help(help)
      .build(),
  );
  None
}

/// Reports `smear::codegen::unsupported` at `at`.
fn report_unsupported(cx: &mut GenCx<'_, '_>, at: Location, message: &'static str) {
  let kind = DiagnosticKind::Unsupported;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .build(),
  );
}

#[cfg(test)]
mod tests;
