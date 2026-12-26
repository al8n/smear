//! A table against the schema that it is to answer.

use core::{any::TypeId, fmt};
use std::{
  borrow::ToOwned,
  boxed::Box,
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec::Vec,
};

use super::{Answers, Field, Name, Parent, Table};
use crate::{
  Kind, OutputKind, Resolver, Type,
  input::{Made, Member, Reads},
};

/// What a schema holds, as far as a table is compared with it. Whoever serves one says it.
#[derive(Clone, Debug, Default)]
pub(crate) struct Served {
  pub(crate) types: Vec<(String, Of)>,
}

/// What a type of a schema is.
#[derive(Clone, Debug)]
pub(crate) enum Of {
  Object {
    is_root: bool,
    fields: Vec<ServedField>,
  },
  /// An interface or a union, and the objects that it can be.
  Abstract(Vec<String>),
  Input(Vec<ServedInput>),
  Enum(Vec<String>),
  Scalar,
}

#[derive(Clone, Debug)]
pub(crate) struct ServedField {
  /// By which a transport asks for it.
  pub(crate) number: u32,
  pub(crate) name: String,
  pub(crate) ty: ServedType,
  pub(crate) takes: Vec<ServedInput>,
}

/// An argument, or a field of an input object.
#[derive(Clone, Debug)]
pub(crate) struct ServedInput {
  pub(crate) name: String,
  pub(crate) ty: ServedType,
}

/// A type as a schema writes it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum ServedType {
  Named(String),
  List(Box<ServedType>),
  NonNull(Box<ServedType>),
}

impl fmt::Display for ServedType {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Named(name) => f.write_str(name),
      Self::List(item) => write!(f, "[{item}]"),
      Self::NonNull(ty) => write!(f, "{ty}!"),
    }
  }
}

/// The disagreements found while comparing a table with a schema, a line for each.
///
/// What lies below a disagreeing argument reader is compared once the reader fits, a hand-written
/// object reader over a scalar of the schema's own is not checked for duplicate field names, and
/// for a field answered twice only the later answer's type and arguments are compared.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Mismatches(Vec<String>);

impl Mismatches {
  /// Each of them, as a sentence.
  pub fn iter(&self) -> impl ExactSizeIterator<Item = &str> {
    self.0.iter().map(|line| &**line)
  }
}

impl fmt::Display for Mismatches {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(&self.0.join("\n"))
  }
}

impl core::error::Error for Mismatches {}

/// Names that a schema keeps for itself: whoever serves it answers `__typename`, `__schema`, and
/// the fields of `__Type`, and asks no table for them.
fn is_reserved(name: &str) -> bool {
  name.starts_with("__")
}

/// The scalars that every schema has.
fn is_built_in(name: &str) -> bool {
  matches!(name, "Int" | "Float" | "String" | "Boolean" | "ID")
}

/// Which way a value goes: out of a resolver, or into it.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Way {
  Out,
  In,
}

impl Served {
  /// Whether a value of the Rust type that says `ours` may stand where the schema says `ty`.
  #[cfg(test)]
  pub(crate) fn fits(&self, ours: &Type, ty: &ServedType, way: Way) -> bool {
    Schema::of(self).fits(ours, ty, way)
  }
}

struct Schema<'s>(BTreeMap<&'s str, &'s Of>);

impl<'s> Schema<'s> {
  fn of(served: &'s Served) -> Self {
    let types = served.types.iter();
    Self(types.map(|(name, of)| (&**name, of)).collect())
  }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ExpectedKind {
  Scalar,
  Object,
  Enum,
  Abstract,
  Input,
}

impl ExpectedKind {
  const fn matches(self, actual: OutputKind) -> bool {
    matches!(
      (self, actual),
      (Self::Scalar, OutputKind::Scalar)
        | (Self::Object, OutputKind::Object)
        | (Self::Enum, OutputKind::Enum)
        | (Self::Abstract, OutputKind::Abstract)
    )
  }

  const fn label(self) -> &'static str {
    match self {
      Self::Scalar => "a scalar",
      Self::Object => "an object",
      Self::Enum => "an enum",
      Self::Abstract => "a union or interface",
      Self::Input => "an input object",
    }
  }
}

const fn output_kind_label(kind: OutputKind) -> &'static str {
  match kind {
    OutputKind::Scalar => "a scalar",
    OutputKind::Object => "an object",
    OutputKind::Enum => "an enum",
    OutputKind::Abstract => "a union or interface",
  }
}

fn inner_named<'a>(ours: &'a Type, served: &'a ServedType) -> Option<(&'a str, &'a str)> {
  match (ours, served) {
    (Type::Nullable(ours), served) => inner_named(ours, served),
    (ours, ServedType::NonNull(served)) => inner_named(ours, served),
    (Type::List(ours), ServedType::List(served)) => inner_named(ours, served),
    (Type::Named(ours), ServedType::Named(served)) => Some((ours, served)),
    _ => None,
  }
}

impl Schema<'_> {
  /// Whether a value of the Rust type that says `ours` may stand where the schema says `served`: an
  /// answer may promise more than the schema does, and a reader may take more.
  fn fits(&self, ours: &Type, served: &ServedType, way: Way) -> bool {
    if let Type::Nullable(ours) = ours {
      let is_null_taken = way == Way::In || !matches!(served, ServedType::NonNull(_));
      return is_null_taken && self.fits_beside_null(ours, served, way);
    }
    let is_null_given = way == Way::In && !matches!(served, ServedType::NonNull(_));
    !is_null_given && self.fits_beside_null(ours, served, way)
  }

  /// The same, once it is settled who may give a null and who takes one.
  fn fits_beside_null(&self, ours: &Type, served: &ServedType, way: Way) -> bool {
    match (ours, served) {
      (Type::Nullable(ours), served) => self.fits_beside_null(ours, served, way),
      (ours, ServedType::NonNull(served)) => self.fits_beside_null(ours, served, way),
      (ours, served) => self.holds(ours, served, way),
    }
  }

  fn holds(&self, ours: &Type, served: &ServedType, way: Way) -> bool {
    match (ours, served) {
      (Type::List(ours), ServedType::List(served)) => self.fits(ours, served, way),
      (Type::Named(ours), ServedType::Named(served)) => {
        ours == served || self.stands_for(ours, served, way)
      }
      (Type::Object, ServedType::Named(served)) => {
        matches!(self.0.get(&**served), Some(Of::Abstract(_)))
      }
      _ => false,
    }
  }

  /// Whether `ours` stands for `served`, which has another name.
  fn stands_for(&self, ours: &str, served: &str, way: Way) -> bool {
    match self.0.get(served) {
      Some(Of::Scalar) => match (served, way) {
        ("Float", Way::Out) => ours == "Int",
        ("ID", Way::Out) => matches!(ours, "String" | "Int"),
        ("ID", Way::In) => ours == "String",
        ("Int", Way::In) => ours == "Float",
        _ => !is_built_in(served) && is_built_in(ours),
      },
      None => match (served, way) {
        ("Float", Way::Out) => ours == "Int",
        ("ID", Way::Out) => matches!(ours, "String" | "Int"),
        ("ID", Way::In) => ours == "String",
        ("Int", Way::In) => ours == "Float",
        _ => false,
      },
      Some(Of::Abstract(objects)) => match self.0.get(ours) {
        // Whatever it is, the field can be that.
        Some(Of::Abstract(ours)) => ours.iter().all(|object| objects.contains(object)),
        _ => objects.iter().any(|object| object == ours),
      },
      _ => false,
    }
  }

  fn output_kind_mismatch(
    &self,
    at: &str,
    ours: &Type,
    ours_kind: Option<OutputKind>,
    served: &ServedType,
  ) -> Option<String> {
    let actual = ours_kind?;
    let (ours_name, served_name) = inner_named(ours, served)?;
    let expected = if ours_name == served_name {
      match self.0.get(served_name) {
        Some(Of::Scalar) => Some(ExpectedKind::Scalar),
        Some(Of::Object { .. }) => Some(ExpectedKind::Object),
        Some(Of::Enum(_)) => Some(ExpectedKind::Enum),
        Some(Of::Abstract(_)) => Some(ExpectedKind::Abstract),
        Some(Of::Input(_)) => Some(ExpectedKind::Input),
        None if is_built_in(served_name) => Some(ExpectedKind::Scalar),
        None => None,
      }
    } else {
      match self.0.get(served_name) {
        Some(Of::Scalar) => Some(ExpectedKind::Scalar),
        Some(Of::Abstract(_)) => match self.0.get(ours_name) {
          Some(Of::Abstract(_)) => Some(ExpectedKind::Abstract),
          _ => Some(ExpectedKind::Object),
        },
        None if matches!(served_name, "Float" | "ID") => Some(ExpectedKind::Scalar),
        _ => None,
      }
    }?;
    if expected.matches(actual) {
      return None;
    }
    let line = if ours_name == served_name {
      format!(
        "`{at}` answers `{served_name}`, which is {}, and its answer gives {}",
        expected.label(),
        output_kind_label(actual)
      )
    } else {
      format!(
        "`{at}` answers `{ours_name}` for `{served_name}`, which expects {}, and its answer gives {}",
        expected.label(),
        output_kind_label(actual)
      )
    };
    Some(line)
  }
}

/// The answers of one object type by the names of its fields, and what each is given.
type Fields<R, K> = BTreeMap<&'static str, (Field<R, K>, Parent)>;

impl<R: Resolver, K: Kind> Answers<R, K> {
  /// The table that these are for `served`, or the disagreements found while comparing them.
  pub(crate) fn check(self, served: &Served) -> Result<Table<R, K>, Mismatches> {
    let schema = Schema::of(served);
    let mut wrong = Vec::new();
    let mut ours: BTreeMap<&'static str, Fields<R, K>> = BTreeMap::new();
    for object in self.0 {
      let fields = ours.entry(object.name).or_default();
      for (name, field) in object.fields {
        if fields.insert(name, (field, object.parent)).is_some() {
          wrong.push(format!("`{}.{name}` is answered twice", object.name));
        }
      }
    }

    let mut found = BTreeMap::new();
    let mut seen = BTreeSet::new();
    let mut scalars: BTreeMap<String, Vec<Reads<K>>> = BTreeMap::new();
    for (of, is_root, fields) in objects(served) {
      let mut fields = fields
        .iter()
        .filter(|field| !is_reserved(&field.name))
        .peekable();
      let Some((of, mut answers)) = ours.remove_entry(of) else {
        // One whose fields are all reserved has nothing for a table to answer.
        if fields.peek().is_some() {
          wrong.push(format!("nothing answers `{of}`"));
        }
        continue;
      };
      // The first field that is answered, and the type that it is read off: a row is of one type.
      let mut first: Option<(&str, Parent)> = None;
      for field in fields {
        let Some((name, (answer, parent))) = answers.remove_entry(&*field.name) else {
          wrong.push(format!("nothing answers `{of}.{}`", field.name));
          continue;
        };
        let at = format!("{of}.{name}");
        if parent.is_root() != is_root {
          wrong.push(match is_root {
            true => format!("`{at}` is read off a parent, and `{of}` is a root, which has none"),
            false => format!("`{at}` is answered as a field of a root, and `{of}` is none"),
          });
        } else {
          let (other, read) = *first.get_or_insert((name, parent));
          if !parent.is(read) {
            wrong.push(format!(
              "`{at}` is read off `{}`, and `{of}.{other}` off `{}`",
              parent.name, read.name
            ));
          }
        }
        if !schema.fits(&answer.gives, &field.ty, Way::Out) {
          wrong.push(format!(
            "`{at}` is `{}`, and its answer gives `{}`",
            field.ty, answer.gives
          ));
        } else if let Some(mismatch) =
          schema.output_kind_mismatch(&at, &answer.gives, answer.gives_kind, &field.ty)
        {
          wrong.push(mismatch);
        }
        let mut walk = Walk {
          schema: &schema,
          wrong: &mut wrong,
          seen: &mut seen,
          scalars: &mut scalars,
        };
        walk.members(&at, "argument", &answer.takes, &field.takes);
        found.insert(field.number, (Name { of, field: name }, answer));
      }
      let left = answers.into_keys();
      wrong.extend(left.map(|name| format!("the schema has no `{of}.{name}`")));
    }
    let left = ours.into_keys();
    wrong.extend(left.map(|name| format!("the schema has no object type `{name}`")));

    if !wrong.is_empty() {
      return Err(Mismatches(wrong));
    }
    // One place for each number, so that a field is found without a search.
    let last = found.last_key_value().map(|(&last, _)| last);
    let numbers = last.into_iter().flat_map(|last| 0..=last);
    Ok(Table {
      fields: numbers.map(|number| found.remove(&number)).collect(),
      scalars,
    })
  }
}

/// The object types of `served` that a table answers: the name of each, whether it is a root, and
/// its fields.
fn objects(served: &Served) -> impl Iterator<Item = (&str, bool, &[ServedField])> {
  served.types.iter().filter_map(|(name, of)| match of {
    Of::Object { is_root, fields } if !is_reserved(name) => Some((&**name, *is_root, &**fields)),
    _ => None,
  })
}

/// Goes down what the arguments of a field are made of.
struct Walk<'w, K: Kind> {
  schema: &'w Schema<'w>,
  wrong: &'w mut Vec<String>,
  /// The types that were compared already: an input object may hold itself, and two arguments may
  /// be of one type.
  seen: &'w mut BTreeSet<(TypeId, String)>,
  scalars: &'w mut BTreeMap<String, Vec<Reads<K>>>,
}

impl<K: Kind> Walk<'_, K> {
  fn members(&mut self, at: &str, what: &str, ours: &[Member<K>], served: &[ServedInput]) {
    let mut seen = BTreeSet::new();
    let mut doubled = BTreeSet::new();
    let mut unknown = Vec::new();
    for member in ours {
      if !seen.insert(member.name) {
        if doubled.insert(member.name) {
          self
            .wrong
            .push(format!("`{at}` reads the {what} `{}` twice", member.name));
        }
        continue;
      }
      if !served.iter().any(|one| *one.name == *member.name) {
        unknown.push(member.name);
      }
    }
    for one in served {
      let Some(ours) = ours.iter().find(|ours| *ours.name == *one.name) else {
        self
          .wrong
          .push(format!("`{at}` takes `{}`, which nothing reads", one.name));
        continue;
      };
      if !self.schema.fits(&ours.ty, &one.ty, Way::In) {
        let line = format!(
          "the {what} `{}` of `{at}` is `{}`, and it is read as `{}`",
          one.name, one.ty, ours.ty
        );
        self.wrong.push(line);
        continue;
      }
      self.shape(&one.ty, (ours.shape)());
    }
    self.wrong.extend(
      unknown
        .into_iter()
        .map(|name| format!("`{at}` has no {what} `{name}`")),
    );
  }

  fn shape(&mut self, ty: &ServedType, ours: crate::Shape<K>) {
    let name = match ty {
      ServedType::Named(name) => name,
      ServedType::List(ty) | ServedType::NonNull(ty) => return self.shape(ty, ours),
    };
    if !self.seen.insert((ours.of, name.clone())) {
      return;
    }
    match (self.schema.0.get(&**name), ours.made) {
      (Some(Of::Input(served)), Made::Object(fields)) => {
        self.members(name, "field", &fields, served);
      }
      (Some(Of::Enum(served)), Made::Enum(names)) => {
        let unread = served
          .iter()
          .filter(|value| !names.iter().any(|name| **name == ***value));
        let unread = unread.map(|value| {
          format!(
            "`{name}` has the value `{value}`, which `{}` does not read",
            ours.name
          )
        });
        self.wrong.extend(unread);
        let unknown = names
          .iter()
          .filter(|name| !served.iter().any(|value| *value == ***name));
        let unknown = unknown.map(|value| {
          format!(
            "`{name}` has no value `{value}`, which `{}` reads",
            ours.name
          )
        });
        self.wrong.extend(unknown);
      }
      // A scalar of the schema's own can be written in any form, and so be read in any.
      (Some(Of::Scalar), _) if !is_built_in(name) => {
        self
          .scalars
          .entry(name.to_owned())
          .or_default()
          .push(ours.reads);
      }
      (Some(Of::Scalar), Made::Leaf) | (None, _) => {}
      (Some(served), made) => {
        let (is, parts) = match served {
          Of::Input(_) => ("an input object", "fields"),
          Of::Enum(_) => ("an enum", "values"),
          _ => ("a scalar", "parts"),
        };
        let reads = match made {
          Made::Leaf => format!("does not say which of its {parts} it reads"),
          Made::Enum(_) => "reads an enum".to_owned(),
          Made::Object(_) => "reads an input object".to_owned(),
        };
        self
          .wrong
          .push(format!("`{name}` is {is}, and `{}` {reads}", ours.name));
      }
    }
  }
}
