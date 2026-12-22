//! How the schema reads each layer of a member's type.
//!
//! In a generated file the schema's `bytes` and its `[u8!]!` can both be a `Vec<u8>`, and a codec
//! or a query library treats them differently. The Rust type cannot tell them apart and the schema
//! can, so it is read here, from the schema alone: no route, held type or [`RustType`] is asked.
//!
//! [`RustType`]: crate::RustType

use smear_compiler::graphqlx::{Collection, DefId, MemberId, Model, TyId, TyKind};

use crate::{
  driver::Tables,
  types::size,
  walk::{Disposition, Kind},
};

/// How the schema reads a member's type, from the outside in.
///
/// It is the schema's reading, whatever Rust type holds the member: `bytes` is
/// [`Bytes`](Self::Bytes) where a route makes it a `Vec<u8>`, and `[u8!]!` is a
/// [`List`](Self::List) where the layout owner makes it an array.
#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Layer {
  /// It may be null, and is this when it is not.
  Nullable(Box<Self>),
  /// A list, `[T]`, of this.
  List(Box<Self>),
  /// A set, a scalar that `@set` marks, of this.
  Set(Box<Self>),
  /// A map, a scalar that `@map` marks.
  Map {
    /// Its key.
    key: Box<Self>,
    /// Its value.
    value: Box<Self>,
  },
  /// One value of bytes: the built-in `bytes`.
  Bytes,
  /// A type parameter of the member's definition: what its argument is.
  Param {
    /// Whether it is written `T!`.
    non_null: bool,
  },
  /// One value of any other kind.
  Value,
}

/// How the schema reads `member`'s type; `None` when it has none, did not resolve, or writes out
/// more types than a position may.
pub(crate) fn of(model: &Model, tables: &Tables, member: MemberId) -> Option<Layer> {
  let view = model.member(member);
  let ty = model.type_expr(view.ty()?).ty();
  // A short schema can ask for a type of any size, and this walk writes it out.
  if size::excess(model, ty).is_some() {
    return None;
  }
  if tables.rust_attrs().presence(member) {
    return Some(Layer::Nullable(Box::new(present(model, ty)?)));
  }
  // The one field of a `@oneOf` that is written has a value.
  if is_one_of(tables, view.owner()) {
    return present(model, ty);
  }
  read(model, ty)
}

fn is_one_of(tables: &Tables, def: DefId) -> bool {
  matches!(
    tables.disposition(def),
    Disposition::Emit(Kind::InputObject { one_of: true })
      | Disposition::Extern(Kind::InputObject { one_of: true })
  )
}

/// The layers of `ty`, its own nullness among them.
fn read(model: &Model, ty: TyId) -> Option<Layer> {
  let layer = present(model, ty)?;
  let ty = model.ty(ty);
  Some(match ty.kind() {
    // A type parameter says its own nullness.
    TyKind::Param(_) => Layer::Param {
      non_null: ty.non_null(),
    },
    _ if ty.non_null() => layer,
    _ => Layer::Nullable(Box::new(layer)),
  })
}

/// The layers of `ty` when it is not null. A type parameter is then `T!`.
fn present(model: &Model, ty: TyId) -> Option<Layer> {
  #[cfg(test)]
  crate::steps::tick();
  let boxed = |ty: TyId| read(model, ty).map(Box::new);
  Some(match model.ty(ty).kind() {
    TyKind::Param(_) => Layer::Param { non_null: true },
    TyKind::List(element) => Layer::List(boxed(element)?),
    TyKind::Named(named) => match (model.def(named.def()).collection(), named.args()) {
      (Some(Collection::Set), &[member]) => Layer::Set(boxed(member)?),
      (Some(Collection::Map), &[key, value]) => Layer::Map {
        key: boxed(key)?,
        value: boxed(value)?,
      },
      _ if named.def() == model.builtins().bytes() => Layer::Bytes,
      _ => Layer::Value,
    },
    // An unresolved type, and a kind a later smear adds.
    _ => return None,
  })
}

#[cfg(test)]
mod tests;
