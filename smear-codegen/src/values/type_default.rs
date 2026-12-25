//! A type's own default as Rust: what the language fixes, what a definition writes, and what an
//! object's fields make of it.

use std::rc::Rc;

use smear_compiler::graphqlx::{
  Collection, Def, DefId, DefKind, Diagnostic, Literal, LiteralKind, Model, Origin, Primitive,
  TyId, TyKind, TypeExprId, ValueId, ValueKind,
};
use syn::parse_quote;
use tokora::diagnostic::Location;

use super::{
  Lowered, Refused, Task, ValueResult, bytes, constructed, empty_collection, empty_vec, lower_task,
  number, option_none_expr, presence_expr, unsupported, utf8,
};
use crate::{
  DiagnosticKind, GenCx, RustType,
  rust_type::{Leaf, Lower, MapKind, SetKind},
  tree::Heap,
  types::route::{Route, RoutedPrim},
};

/// The default of a type that stands where a value is left out.
pub(super) struct Leaned {
  /// The schema's type. Its head alone is read: the arguments are the recipe's.
  ty: TyId,
  /// The Rust type.
  recipe: Rc<Lower>,
  /// Who asks: where a refusal with no written value of its own stands.
  asked: Location,
}

/// The default of the schema's type `ty`, as an expression of the Rust type `at`. `ty` has one:
/// smear's `Ty::has_default` says so. A refusal with no written value of its own stands at `asked`,
/// the place of whoever asks: a field, or a literal that leaves one out.
pub(crate) fn type_default(
  cx: &GenCx<'_, '_>,
  ty: TyId,
  at: &RustType,
  asked: Location,
) -> Result<Lowered, Refused> {
  lower_task(cx, leaned(cx, ty, Rc::clone(at.lower()), asked)?)
}

/// The default that the language fixes for `ty`: null, an empty collection, `false`, `0`, `""`. No
/// schema writes it. `None` for a type with a written default, an object, and a Rust type that has no
/// way to state it.
pub(crate) fn fixed_default(cx: &GenCx<'_, '_>, ty: TyId, at: &RustType) -> Option<Lowered> {
  if !is_fixed(cx.model(), ty) {
    return None;
  }
  type_default(cx, ty, at, Location::entire(0)).ok()
}

/// The default `value` that `def` writes, an enum, an interface or a union, as an expression of the item this
/// run writes for it: of the value enum of its instance `at`, for an interface.
pub(crate) fn own_default(
  cx: &GenCx<'_, '_>,
  def: Def<'_>,
  at: u32,
  value: ValueId,
) -> Result<Lowered, Refused> {
  let (id, args) = (def.id(), Vec::new());
  let leaf = if def.kind() == DefKind::Interface {
    Leaf::Interface {
      def: id,
      args,
      instance: Some(at),
    }
  } else {
    Leaf::Generated { def: id, args }
  };
  let recipe = Rc::new(Lower::Leaf(leaf));
  lower_task(
    cx,
    Task::Lower {
      value_id: value,
      recipe,
    },
  )
}

/// Whether the language fixes the default of `ty`, when it has one.
pub(crate) fn is_fixed(model: &Model, ty: TyId) -> bool {
  let ty = model.ty(ty);
  !ty.non_null()
    || match ty.kind() {
      TyKind::List(_) => true,
      TyKind::Named(named) => is_fixed_named(model.def(named.def())),
      _ => false,
    }
}

/// The same for a value of `def` that is no null.
fn is_fixed_named(def: Def<'_>) -> bool {
  def.kind() == DefKind::Scalar && (def.collection().is_some() || def.origin() == Origin::BuiltIn)
}

/// The task that lowers the default of `ty` at `recipe`. A nullable type's is null, which a Rust type
/// of a hook's own may have no place for.
pub(super) fn leaned(
  cx: &GenCx<'_, '_>,
  ty: TyId,
  recipe: Rc<Lower>,
  asked: Location,
) -> Result<Task, Refused> {
  let model = cx.model();
  let mut held = recipe.as_ref();
  while let Lower::Box(inner) = held {
    held = inner;
  }
  let takes_null = matches!(held, Lower::Option(_) | Lower::Presence(_));
  if !takes_null && !model.ty(ty).non_null() {
    return Err(refused(cx, head(model, ty), asked));
  }
  Ok(Task::Default(Leaned { ty, recipe, asked }))
}

/// The task that lowers the default of the type `ty` itself, whatever null `ty` allows: what a value
/// that names a type alone, `= Circle`, stands for.
pub(super) fn named(ty: TyId, recipe: Rc<Lower>, asked: Location) -> Task {
  Task::Default(Leaned { ty, recipe, asked })
}

/// The member of the union `def` that `literal`, its own default kept as it is written, names alone: by
/// a type parameter, or by the one name that the member is written with. What names nothing but an enum's
/// value is none.
pub(super) fn named_member(
  model: &Model,
  def: Def<'_>,
  literal: Literal<'_>,
) -> Option<TypeExprId> {
  if literal.kind() != LiteralKind::Enum {
    return None;
  }
  let mut members = def.union_members().iter().copied();
  members.find(|&member| {
    #[cfg(test)]
    crate::steps::tick();
    let written = model.type_expr(member);
    let path = written.path();
    let name = path.as_ref().and_then(|path| match path.segments() {
      &[name] => Some(model.name(name)),
      _ => None,
    });
    written.written_args().is_empty() && name == Some(literal.text().trim())
  })
}

/// The object of the instance `at` of the interface `def` that `literal`, the default of an interface with
/// type parameters kept as it is written, names alone: one of the interface's own module.
pub(super) fn named_object(
  cx: &GenCx<'_, '_>,
  def: Def<'_>,
  at: u32,
  literal: Literal<'_>,
) -> Option<DefId> {
  if literal.kind() != LiteralKind::Enum {
    return None;
  }
  let model = cx.model();
  let instances = cx.tables().interfaces().instances(def.id());
  let mut objects = instances.get(at as usize)?.implementors.iter();
  let found = objects.find(|&&(object, _)| {
    #[cfg(test)]
    crate::steps::tick();
    let object = model.def(object);
    object.name() == literal.text().trim() && object.module() == def.module()
  });
  found.map(|&(object, _)| object)
}

/// Whether the default that the interface `def` writes is a value of its instance `at`: it names an object
/// that lists it so.
pub(crate) fn writes_default(cx: &GenCx<'_, '_>, def: Def<'_>, at: u32) -> bool {
  let model = cx.model();
  let chosen = match def.default().map(|value| model.value(value).kind()) {
    Some(ValueKind::Variant(chosen)) => chosen,
    Some(ValueKind::Literal(literal)) if def.type_params().next().is_some() => {
      return named_object(cx, def, at, literal).is_some();
    }
    // Lowering it reports what it is.
    found => return found.is_some() && def.type_params().next().is_none(),
  };
  let TyKind::Named(named) = model.ty(chosen.member()).kind() else {
    return false;
  };
  let interfaces = cx.tables().interfaces();
  interfaces.implementor(def.id(), at, named.def()).is_some()
}

/// The definition that `ty` names.
fn head(model: &Model, ty: TyId) -> Option<DefId> {
  match model.ty(ty).kind() {
    TyKind::Named(named) => Some(named.def()),
    _ => None,
  }
}

/// Dispatches one `Task::Default` onto `work`, or pushes its expression onto `results`.
pub(super) fn dispatch(
  cx: &GenCx<'_, '_>,
  leaned: Leaned,
  work: &mut Vec<Task>,
  results: &mut Vec<ValueResult>,
) -> Result<(), Refused> {
  let Leaned { ty, recipe, asked } = leaned;
  let model = cx.model();
  let named = head(model, ty);
  let written = |def: DefId| match model.def(def).default() {
    Some(value_id) => Ok(Task::Left {
      value_id,
      recipe: Rc::clone(&recipe),
    }),
    None => Err(refused(cx, Some(def), asked)),
  };
  let result = match recipe.as_ref() {
    Lower::Option(_) => ValueResult::new(option_none_expr(), true, 0),
    // Only a hook gives a parameter this type: a field the literal leaves out is absent.
    Lower::Presence(_) => ValueResult::new(presence_expr(cx, "Absent"), true, 0),
    Lower::Box(inner) => {
      let Some(box_path) = cx.tables().tree().heap(Heap::Box) else {
        return Err(unsupported(asked, "this tree's tier has no `Box` path"));
      };
      work.push(Task::WrapBox { box_path });
      work.push(self::named(ty, Rc::clone(inner), asked));
      return Ok(());
    }
    Lower::Vec(_) => empty_vec(cx, asked)?,
    Lower::Leaf(leaf) => match leaf {
      Leaf::Bool => ValueResult::new(parse_quote!(false), true, 1),
      Leaf::Char => ValueResult::new(parse_quote!('\0'), true, 1),
      Leaf::Int { signed, width } => match number::zero(*signed, *width) {
        Some(zero) => ValueResult::new(zero, true, 1),
        None => return Err(refused(cx, named, asked)),
      },
      Leaf::Float(width) => match number::lower_float(0.0, *width) {
        Some(zero) => ValueResult::new(zero, true, 1),
        None => return Err(refused(cx, named, asked)),
      },
      Leaf::String => utf8(""),
      Leaf::Bytes => bytes(&[]),
      Leaf::Map { kind, .. } => {
        let heap = (*kind == MapKind::BTree).then_some(Heap::BTreeMap);
        empty_collection(cx, heap, None, asked)?
      }
      Leaf::Set { kind, .. } => {
        let heap = (*kind == SetKind::BTree).then_some(Heap::BTreeSet);
        empty_collection(cx, heap, None, asked)?
      }
      Leaf::ExternGeneric {
        def,
        route,
        collection,
        ..
      } => {
        let heap = match collection {
          Some(Collection::Map) => {
            (route.map_kind() == Some(MapKind::BTree)).then_some(Heap::BTreeMap)
          }
          Some(Collection::Set) => {
            (route.set_kind() == Some(SetKind::BTree)).then_some(Heap::BTreeSet)
          }
          _ => {
            work.push(written(*def)?);
            return Ok(());
          }
        };
        empty_collection(cx, heap, route.path().cloned(), asked)?
      }
      Leaf::Generated { def, .. } => match model.def(*def).kind() {
        // Its fields written out would double at each level of a chain.
        DefKind::Object | DefKind::InputObject => {
          if !cx.tables().defaultable().has(*def) {
            return Err(refused(cx, Some(*def), asked));
          }
          default_call(cx, &recipe)?
        }
        DefKind::Union if cx.tables().defaultable().has(*def) => default_call(cx, &recipe)?,
        _ => {
          work.push(written(*def)?);
          return Ok(());
        }
      },
      // So would the literal an interface writes, which leaves fields out as another does.
      Leaf::Interface {
        def,
        instance: Some(at),
        ..
      } if cx.tables().defaultable().has_at(*def, *at) => default_call(cx, &recipe)?,
      Leaf::Interface { def, .. } => {
        work.push(written(*def)?);
        return Ok(());
      }
      Leaf::Routed(route) => {
        let Some(def) = named else {
          return Err(refused(cx, None, asked));
        };
        if !is_fixed_named(model.def(def)) {
          work.push(written(def)?);
          return Ok(());
        }
        routed(cx, route, model.def(def)).ok_or_else(|| refused(cx, Some(def), asked))?
      }
      // The language gives these none.
      Leaf::Id | Leaf::NonZero { .. } | Leaf::Param { .. } => {
        return Err(refused(cx, named, asked));
      }
    },
  };
  results.push(result);
  Ok(())
}

/// The call of the `Default` that the generated item `recipe` implements.
fn default_call(cx: &GenCx<'_, '_>, recipe: &Lower) -> Result<ValueResult, Refused> {
  let ty = cx.render().ty(recipe).ok_or(Refused::Missing)?;
  let call = parse_quote!(<#ty as ::core::default::Default>::default());
  Ok(ValueResult::new(call, false, 1))
}

/// The default of the built-in scalar `def` at `route`: the primitive's, and otherwise what the
/// constructor recorded for the Rust type makes of the value's text.
fn routed(cx: &GenCx<'_, '_>, route: &Route, def: Def<'_>) -> Option<ValueResult> {
  let primitive = def.intrinsic();
  if let Some(rust) = route.primitive() {
    let expr = match (rust, primitive?) {
      (RoutedPrim::Bool, Primitive::Bool) => parse_quote!(false),
      (RoutedPrim::Char, Primitive::Char) => parse_quote!('\0'),
      (RoutedPrim::Int { signed, width }, Primitive::Int(_)) => number::zero(signed, width)?,
      (RoutedPrim::Float(width), Primitive::F32 | Primitive::F64) => {
        number::lower_float(0.0, width)?
      }
      _ => return None,
    };
    return Some(ValueResult::new(expr, true, 1));
  }
  let text = match primitive {
    Some(Primitive::Bool) => "false",
    Some(Primitive::Char) => "\0",
    Some(Primitive::Int(_)) => "0",
    Some(Primitive::F32 | Primitive::F64) => "0.0",
    _ if def.id() == cx.model().builtins().string() => "",
    _ => return None,
  };
  constructed(text, route.info(cx.tables().facts()))
}

/// `smear::codegen::unlowered-value` at `asked`: the default of `def` is the schema's, and this tree
/// has no expression of it there.
fn refused(cx: &GenCx<'_, '_>, def: Option<DefId>, asked: Location) -> Refused {
  let name = def.map_or_else(
    || String::from("a type"),
    |def| format!("`{}`", cx.model().def(def).name()),
  );
  let help = if cx.options().default_impls() {
    "give the field a default of its own"
  } else {
    "give the field a default of its own, or turn on `CodegenOptions::with_default_impls`"
  };
  let kind = DiagnosticKind::UnloweredValue;
  Refused::report(
    Diagnostic::builder(kind.code(), asked)
      .severity(kind.severity())
      .message(format!(
        "what is left out here is the default of {name}, which has no Rust expression in this tree"
      ))
      .help(help)
      .build(),
  )
}
