//! The defaults of arguments and input fields, as GraphQL writes them.
//!
//! What GraphQL gives a resolver when a client leaves an argument out is the value that GraphQLx
//! gives it, on the wire. Where that is not certain the default is refused: none is written that
//! could be another value, and none is left out in silence.
//!
//! A default is read in one of two ways.
//!
//! - Its written type names no type parameter: the model holds the value itself, coerced, with its
//!   constants and expressions gone, and it is written by its kind and by its own type. An object's
//!   value holds the fields that defaults filled beside those that were written, and only the
//!   latter are written: GraphQL fills the others.
//! - Its written type names one: the model holds the text alone, which means something else in each
//!   instantiation. That it fits each of them was judged, so the one question is whether GraphQL
//!   reads the same text as the same value. It is read again, and written by the type that the
//!   instantiation has there. A name may be a constant, whose value is not known here, and which
//!   member of a union a value is of was not kept, so both are refused.
//!
//! Every walk has a stack of its own: neither a value nor a type is descended by recursion.

use core::{
  fmt::{self, Write as _},
  iter,
  ops::{ControlFlow, Range},
  slice,
};
use std::{
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use smear_lexer::{
  SyntaxErrorKind, decode_string_value_to_string,
  graphqlx::{LitFloat, LitInt},
  limits::SyntacticLimits,
};
use smear_parser::graphqlx::{
  Rejected, Report, Syntactic,
  ast::{
    ConstInputValue, PathRoot, TypeDefinition, TypeSystemDefinition, TypeSystemDocument,
    TypeSystemItem,
  },
  error::GraphqlxError,
};
use tokora::{SimpleSpan, diagnostic::Location, span::AsSpan as _, utils::IntoComponents as _};

use crate::{
  graphqlx::{
    code::DiagnosticKind,
    coerce::number,
    diagnostic::Excerpt,
    id::{DefId, MemberId, TyId, ValueId},
    model::{
      DefKind, IntPrimitive, Literal, Member, Model, NamedTy, ObjectEntry, Primitive, TyKind,
      ValueKind, VariantValue,
    },
    raw::Radix,
  },
  kernel::escape::escape,
};

use super::{
  closed::{Arg, ClosedType, Head, RowId},
  names::Around,
  text::{Full, Writer, Written, is_text_integer},
  walk::{Held, Use},
};

/// The help for a literal that GraphQL cannot spell.
const SPELLING: &str = "write it as GraphQL would, such as `10` for `10u8`, `0xA` or `1_0`";

/// The help for a name that may be a constant's.
const NAME: &str = "write the constant's value";

/// The help where no spelling would do.
const FORM: &str = "leave the member out of the schema, or give it no default";

/// The alphabet of Base64: RFC 4648, section 4.
const BASE64: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/// What precedes a literal's text in the document that it is read in.
const BEFORE: &str = "input P { v: P = ";

/// Counts name comparisons while indexing and searching members in tests; empty outside them.
#[derive(Default)]
struct NameCounter {
  /// Number of comparisons performed so far.
  #[cfg(test)]
  comparisons: u64,
}

impl NameCounter {
  /// Compares `left` and `right`, recording the comparison in tests.
  fn cmp(&mut self, left: &str, right: &str) -> core::cmp::Ordering {
    #[cfg(test)]
    {
      self.comparisons = self.comparisons.saturating_add(1);
    }
    left.cmp(right)
  }
}

/// An input field or an enum value with its name, kept sorted by name inside each definition.
#[derive(Clone, Copy)]
struct NamedMember<'a> {
  /// The member's name.
  name: &'a str,
  /// The member.
  id: MemberId,
}

/// What a custom-scalar literal kept as written renders to, cached once per shared literal table
/// row so copies across converted objects or repeated constants never re-parse the source text.
enum CachedLiteral {
  /// The rendered GraphQL literal text, bounded by the writer's `max_text_bytes`.
  Text(String),
  /// The literal's own rendered text exceeds the writer's `max_text_bytes`.
  Full,
  /// The literal nests deeper than `max_nesting_depth` admits.
  TooDeep,
  /// GraphQL cannot spell the literal as written.
  Spelling,
}

/// What a writer remembers of the defaults it met.
#[derive(Default)]
pub(super) struct Defaults<'a> {
  /// Where the text of each default whose type names no type parameter stands, since the next
  /// instantiation has the same; and `None` for each default that was refused, whatever its type:
  /// it is refused once.
  written: BTreeMap<ValueId, Option<Range<usize>>>,
  /// What each other default was read as. Its text is each instantiation's own, and is not
  /// remembered.
  read: BTreeMap<ValueId, Vec<Node<'a>>>,
  /// Rendered custom-scalar literals, keyed by their shared literal table row index.
  literals: BTreeMap<u32, CachedLiteral>,
  /// The input fields of each input object, and the values of each enum, sorted by name the first
  /// time a literal asks of that definition.
  members: BTreeMap<DefId, Vec<NamedMember<'a>>>,
  /// Name comparisons made while indexing and searching `members`.
  #[cfg(test)]
  pub(super) comparisons: u64,
  /// Custom-scalar literals parsed by `render_kept_literal`.
  #[cfg(test)]
  pub(super) literal_parses: u64,
}

/// Why a default was not written.
enum Stop {
  /// The limit was passed.
  Full,
  /// It was refused, and said.
  Refused,
  /// It nests deeper than `Lowering::with_max_nesting_depth` admits, which is to be said.
  TooDeep,
  /// GraphQL has not the same value in the same words, for this reason, which is to be said.
  Untold(Why),
}

impl From<Full> for Stop {
  fn from(_: Full) -> Self {
    Self::Full
  }
}

/// Whether a part of a default was written.
type Told = Result<(), Stop>;

/// Why GraphQL does not say what a default says.
#[derive(Clone, Copy)]
enum Why {
  /// It has no such spelling.
  Spelling,
  /// It is a name, which may be a constant's.
  Name,
  /// No spelling would tell it.
  Form,
}

impl Why {
  /// What to do about it.
  const fn help(self) -> &'static str {
    match self {
      Self::Spelling => SPELLING,
      Self::Name => NAME,
      Self::Form => FORM,
    }
  }
}

/// What a type is to a value of it.
#[derive(Clone, Copy)]
enum Takes {
  /// `true` and `false`.
  Bool,
  /// An integer.
  Int(IntPrimitive),
  /// A float, an `f32` when `single`.
  Float {
    /// Whether it is an `f32`.
    single: bool,
  },
  /// A `string` or a `char`.
  Text,
  /// An `id`: a string or an integer.
  Id,
  /// A `bytes`.
  Bytes,
  /// A value of the enum.
  Enum(DefId),
  /// The fields of an input object.
  Object,
  /// Any literal, as it is written: a custom scalar's.
  Literal,
  /// A set, a map, a union, or no input at all.
  Other,
}

/// What a value of `def` is written as.
fn takes(model: &Model, def: DefId) -> Takes {
  let of = model.def(def);
  let builtins = model.builtins();
  match of.kind() {
    DefKind::Enum => Takes::Enum(def),
    DefKind::InputObject => Takes::Object,
    DefKind::Scalar => match of.intrinsic() {
      Some(Primitive::Bool) => Takes::Bool,
      Some(Primitive::Char) => Takes::Text,
      Some(Primitive::F32) => Takes::Float { single: true },
      Some(Primitive::F64) => Takes::Float { single: false },
      Some(Primitive::Int(int)) => Takes::Int(int),
      None if of.collection().is_some() || def == builtins.non_zero() => Takes::Other,
      None if def == builtins.type_ref() => Takes::Other,
      None if def == builtins.string() => Takes::Text,
      None if def == builtins.id() => Takes::Id,
      None if def == builtins.bytes() => Takes::Bytes,
      None => Takes::Literal,
    },
    DefKind::Object
    | DefKind::Interface
    | DefKind::Union
    | DefKind::Directive
    | DefKind::Constant
    | DefKind::Alias => Takes::Other,
  }
}

// ---- A literal's text, read again ---------------------------------------------------------------

/// A part of a literal that was read again. The parts stand in the order in which they are written,
/// each list and object before what it holds.
struct Node<'a> {
  /// The field that it is the value of; `None` in a list, and for the whole literal.
  field: Option<Field<'a>>,
  /// What it is.
  kind: NodeKind<'a>,
}

/// The name of a field of an object literal.
#[derive(Clone, Copy)]
struct Field<'a> {
  /// The name.
  name: &'a str,
  /// Where it starts in the literal's text.
  at: usize,
}

/// What a part of a literal is.
enum NodeKind<'a> {
  /// `null`.
  Null,
  /// `true` or `false`.
  Bool(bool),
  /// An integer in decimal with no suffix, as it is spelled.
  Int(&'a str),
  /// A float in decimal with no suffix, as it is spelled.
  Float(&'a str),
  /// The value of a string.
  String(String),
  /// A name.
  Path {
    /// The last segment.
    last: &'a str,
    /// Whether it is the only one, with no root before it.
    bare: bool,
  },
  /// A list of so many values, which follow.
  List(usize),
  /// An object of so many fields, whose values follow.
  Object(usize),
}

/// A value of the parser's tree that is still to be read.
struct Unread<'a, V> {
  /// The field that it is the value of.
  field: Option<Field<'a>>,
  /// The value.
  value: V,
}

/// What `span`, of the document that `text` is read in, covers of `text`.
fn spelled<'a>(text: &'a str, span: &SimpleSpan) -> Option<&'a str> {
  let start = span.start().checked_sub(BEFORE.len())?;
  text.get(start..span.end().checked_sub(BEFORE.len())?)
}

/// Why reading a literal's text again yielded no tree.
enum UnreadLiteral {
  /// GraphQL has no such literal, or an object repeats a field.
  Spelling,
  /// The literal nests deeper than `Lowering::with_max_nesting_depth` admits.
  TooDeep,
}

/// Notes whether a syntactic parse stopped at the nesting-depth ceiling.
#[derive(Default)]
struct DepthSink {
  /// Whether any error lent by the parser was a nesting or resource limit stop.
  too_deep: bool,
}

impl<S> Report<GraphqlxError<S>> for DepthSink {
  fn error(&mut self, error: &GraphqlxError<S>) -> ControlFlow<()> {
    if matches!(
      error.kind(),
      SyntaxErrorKind::NestingLimit | SyntaxErrorKind::ResourceLimit
    ) {
      self.too_deep = true;
    }
    ControlFlow::Continue(())
  }
}

/// The parts of the literal `text`: `Err(UnreadLiteral::TooDeep)` when it nests deeper than
/// `max_nesting_depth` admits, and `Err(UnreadLiteral::Spelling)` when GraphQL has no such
/// literal, a number with a suffix or a set among others, or when an object in it has one field
/// twice, which GraphQL refuses.
///
/// The text is read inside a document of its own, under `max_nesting_depth`, by the parser that
/// read it first. One definition of one field with a default and no directive is what proves that
/// the text is one value and nothing else.
fn read(text: &str, max_nesting_depth: usize) -> Result<Vec<Node<'_>>, UnreadLiteral> {
  let probe = format!("{BEFORE}{text} }}");
  let mut sink = DepthSink::default();
  let document: TypeSystemDocument<&str> =
    Syntactic::with_limits(SyntacticLimits::with_max_nesting_depth(max_nesting_depth))
      .type_system_document(probe.as_str(), &mut sink)
      .map_err(|_: Rejected| {
        if sink.too_deep {
          UnreadLiteral::TooDeep
        } else {
          UnreadLiteral::Spelling
        }
      })?
      .into_components()
      .document;
  nodes_of(text, &document).ok_or(UnreadLiteral::Spelling)
}

/// Walks the single default value in `document`, slicing spellings back out of `text`.
fn nodes_of<'a>(text: &'a str, document: &TypeSystemDocument<&str>) -> Option<Vec<Node<'a>>> {
  let [TypeSystemItem::Definition(described)] = document.definitions() else {
    return None;
  };
  let TypeSystemDefinition::Type(TypeDefinition::InputObject(input)) = described.node() else {
    return None;
  };
  let [field] = input
    .fields_definition()?
    .target()
    .input_value_definitions()
  else {
    return None;
  };
  let field = field.node();
  if field.directives().is_some() {
    return None;
  }
  let mut nodes: Vec<Node<'_>> = Vec::new();
  let mut unread = vec![Unread {
    field: None,
    value: field.default_value()?.value(),
  }];
  while let Some(Unread { field, value }) = unread.pop() {
    // No arm for whatever is left: a new form of the language has to be told here.
    let kind = match value {
      ConstInputValue::Null(_) => NodeKind::Null,
      ConstInputValue::Boolean(boolean) => NodeKind::Bool(boolean.value()),
      ConstInputValue::Int(int) => match int.source() {
        LitInt::Decimal(_) if int.source().suffix().is_none() => {
          NodeKind::Int(spelled(text, value.as_span())?)
        }
        LitInt::Decimal(_) | LitInt::Hex(_) | LitInt::Binary(_) | LitInt::Octal(_) => return None,
      },
      ConstInputValue::Float(float) => match float.source() {
        LitFloat::Decimal(_) if float.source().suffix().is_none() => {
          NodeKind::Float(spelled(text, value.as_span())?)
        }
        LitFloat::Decimal(_) | LitFloat::Hex(_) => return None,
      },
      ConstInputValue::String(_) => {
        let mut cooked = String::new();
        decode_string_value_to_string(spelled(text, value.as_span())?.as_bytes(), &mut cooked)
          .ok()?;
        NodeKind::String(cooked)
      }
      ConstInputValue::Enum(path) => {
        let path = path.source();
        let last = path.segments().last()?;
        NodeKind::Path {
          last: spelled(text, last.as_span())?,
          bare: path.segments().len() == 1 && matches!(path.root(), PathRoot::Relative),
        }
      }
      ConstInputValue::List(list) => {
        let values = list.values();
        for value in values.iter().rev() {
          unread.push(Unread { field: None, value });
        }
        NodeKind::List(values.len())
      }
      ConstInputValue::Object(object) => {
        let fields = object.fields();
        let mut names: BTreeSet<&str> = BTreeSet::new();
        for field in fields.iter().rev() {
          let span = field.name().as_span();
          let name = spelled(text, span)?;
          if !names.insert(name) {
            return None;
          }
          let at = span.start().checked_sub(BEFORE.len())?;
          unread.push(Unread {
            field: Some(Field { name, at }),
            value: field.value(),
          });
        }
        NodeKind::Object(fields.len())
      }
      ConstInputValue::Set(_)
      | ConstInputValue::Map(_)
      | ConstInputValue::Char(_)
      | ConstInputValue::TypedObject(_)
      | ConstInputValue::Typed(_)
      | ConstInputValue::Block(_)
      | ConstInputValue::Paren(_)
      | ConstInputValue::Bytes(_)
      | ConstInputValue::Id(_)
      | ConstInputValue::Expression(_) => return None,
    };
    nodes.push(Node { field, kind });
  }
  Some(nodes)
}

/// Whether GraphQL spells the decimal number `text` so. GraphQLx admits a `_` among the digits and
/// zeros in front of them, and GraphQL neither.
fn is_graphql_number(text: &str) -> bool {
  let digits = text.strip_prefix('-').unwrap_or(text).as_bytes();
  !digits.contains(&b'_') && !matches!(digits, [b'0', b'0'..=b'9', ..])
}

/// An open list or object while rendering a standalone custom-scalar literal.
struct KeptOpen {
  /// How many entries remain before closing.
  left: usize,
  /// Whether nothing has been written inside this container yet.
  first: bool,
  /// Closing delimiter (`"]"` or `"}"`).
  end: &'static str,
}

/// Parses and renders `text`, a custom-scalar literal kept as written, independently of any
/// surrounding default text, bounded by `max_nesting_depth` and `max_bytes`.
fn render_kept_literal(text: &str, max_nesting_depth: usize, max_bytes: usize) -> CachedLiteral {
  let nodes = match read(text, max_nesting_depth) {
    Ok(nodes) => nodes,
    Err(UnreadLiteral::TooDeep) => return CachedLiteral::TooDeep,
    Err(UnreadLiteral::Spelling) => return CachedLiteral::Spelling,
  };
  let mut out = String::new();
  let push = |out: &mut String, piece: &str| -> Written {
    if piece.len() > max_bytes - out.len() {
      return Err(Full);
    }
    out.push_str(piece);
    Ok(())
  };
  let mut open: Vec<KeptOpen> = Vec::new();
  for Node { field, kind } in &nodes {
    if let Some(holder) = open.last_mut() {
      holder.left = holder.left.saturating_sub(1);
      if !core::mem::replace(&mut holder.first, false) && push(&mut out, ", ").is_err() {
        return CachedLiteral::Full;
      }
    }
    if let Some(field) = field
      && (push(&mut out, field.name).is_err() || push(&mut out, ": ").is_err())
    {
      return CachedLiteral::Full;
    }
    match kind {
      &NodeKind::List(left) => {
        if push(&mut out, "[").is_err() {
          return CachedLiteral::Full;
        }
        open.push(KeptOpen {
          left,
          first: true,
          end: "]",
        });
      }
      &NodeKind::Object(left) => {
        if push(&mut out, "{").is_err() {
          return CachedLiteral::Full;
        }
        open.push(KeptOpen {
          left,
          first: true,
          end: "}",
        });
      }
      NodeKind::Null => {
        if push(&mut out, "null").is_err() {
          return CachedLiteral::Full;
        }
      }
      NodeKind::Bool(is) => {
        if push(&mut out, if *is { "true" } else { "false" }).is_err() {
          return CachedLiteral::Full;
        }
      }
      NodeKind::Int(text) | NodeKind::Float(text) => {
        if !is_graphql_number(text) {
          return CachedLiteral::Spelling;
        }
        if push(&mut out, text).is_err() {
          return CachedLiteral::Full;
        }
      }
      NodeKind::String(text) => {
        if push(&mut out, "\"").is_err()
          || escape(text, |piece: &str| push(&mut out, piece)).is_err()
          || push(&mut out, "\"").is_err()
        {
          return CachedLiteral::Full;
        }
      }
      NodeKind::Path { last, bare: true } => {
        if push(&mut out, last).is_err() {
          return CachedLiteral::Full;
        }
      }
      NodeKind::Path { bare: false, .. } => return CachedLiteral::Spelling,
    }
    while let Some(done) = open.pop_if(|holder: &mut KeptOpen| holder.left == 0) {
      if push(&mut out, done.end).is_err() {
        return CachedLiteral::Full;
      }
    }
  }
  CachedLiteral::Text(out)
}

// ---- Writing ------------------------------------------------------------------------------------

/// The text as something that is formatted into, piece by piece and within its bound.
struct Formatted<'w, 'l, 'a>(&'w mut Writer<'l, 'a>);

impl fmt::Write for Formatted<'_, '_, '_> {
  fn write_str(&mut self, piece: &str) -> fmt::Result {
    self.0.push(piece).map_err(|_: Full| fmt::Error)
  }
}

/// A default being written.
#[derive(Clone, Copy)]
struct Stated<'a> {
  /// The member that has it.
  member: Member<'a>,
  /// Where it is written.
  at: Location,
}

/// What is still to write of a value of the model.
enum Step<'a> {
  /// A value.
  Value(ValueId),
  /// What stands around one.
  Text(&'static str),
  /// The rest of a list or a set.
  Items(Rest<slice::Iter<'a, ValueId>>),
  /// The rest of a map.
  Entries(Rest<slice::Iter<'a, (ValueId, ValueId)>>),
  /// The rest of an object.
  Fields {
    /// The remaining entries.
    rest: Rest<slice::Iter<'a, ObjectEntry>>,
    /// Whether this object was coerced for another instantiation and must write out entries filled
    /// by field defaults too.
    write_filled: bool,
  },
}

/// What is left of a value that holds others.
struct Rest<I> {
  /// What is left.
  left: I,
  /// Whether nothing of it was written yet.
  first: bool,
}

impl<I> Rest<I> {
  /// All of `left`.
  const fn new(left: I) -> Self {
    Self { left, first: true }
  }

  /// What stands before the next, which is no longer the first then.
  fn comma(&mut self) -> &'static str {
    if core::mem::replace(&mut self.first, false) {
      ""
    } else {
      ", "
    }
  }
}

/// A list or an object of a literal that is open.
struct Open {
  /// How many of its parts are left.
  left: usize,
  /// Whether nothing of it was written yet.
  first: bool,
  /// What its parts are of.
  holds: Holds,
  /// What ends it.
  end: &'static str,
  /// How many lists stand around it, each for it alone.
  around: usize,
}

/// What the parts of an open list or object are of.
#[derive(Clone, Copy)]
enum Holds {
  /// A list's elements are of this type.
  Elements(RowId),
  /// An object's are the fields of this input object.
  Fields(RowId),
  /// A custom scalar keeps them as they are written.
  Kept,
}

/// Text and mark lengths saved before writing a default, so a refusal truncates both cleanly.
#[derive(Clone, Copy)]
struct Checkpoint {
  /// Text length before ` = `.
  text: usize,
  /// Mark count before ` = `.
  marks: usize,
}

impl<'a> Writer<'_, 'a> {
  /// Adds ` = ` and the default of the member `id`, when it has one. The type of the row `within`
  /// has the member, with the type `used` there. A default that is refused is reported, and
  /// nothing of it is written.
  pub(super) fn default(&mut self, id: MemberId, within: RowId, used: Use) -> Written {
    let model = self.lowered.model;
    let member = model.member(id);
    let (Some(value), Some(written)) = (member.default(), member.ty()) else {
      return Ok(());
    };
    if let Some(None) = self.defaults.written.get(&value) {
      return Ok(());
    }
    let saved = Checkpoint {
      text: self.text.len(),
      marks: self.marks.len(),
    };
    self.push(" = ")?;
    let default = Stated {
      member,
      at: model.value(value).location(),
    };
    self.mark(default.at);
    let closed = model.ty(model.type_expr(written).ty()).is_closed();
    let (open_within, told) = if closed {
      (None, self.closed_default(default, value))
    } else {
      (
        Some(within),
        self.open_default(default, value, within, used),
      )
    };
    self.settle_default(default, value, open_within, saved, told)
  }

  /// Finishes writing `default`: leaves it as written on `Ok`, stops on `Full`, and truncates and
  /// records it as refused on any other stop, reporting a `TooDeep` or `Untold` if one reaches
  /// here (`within` is `None` for closed defaults and `Some(row)` for open defaults).
  fn settle_default(
    &mut self,
    default: Stated<'a>,
    value: ValueId,
    within: Option<RowId>,
    saved: Checkpoint,
    told: Told,
  ) -> Written {
    match told {
      Ok(()) => Ok(()),
      Err(Stop::Full) => Err(Full),
      Err(Stop::Refused) => {
        self.text.truncate(saved.text);
        self.marks.truncate(saved.marks);
        self.defaults.written.insert(value, None);
        Ok(())
      }
      Err(Stop::TooDeep) => {
        let _ = self.too_deep(default, value);
        self.text.truncate(saved.text);
        self.marks.truncate(saved.marks);
        self.defaults.written.insert(value, None);
        Ok(())
      }
      Err(Stop::Untold(why)) => {
        match within {
          None => {
            let _ = self.untold(default, value, why);
          }
          Some(within) => {
            let _ = self.untold_in(default, within, why);
          }
        }
        self.text.truncate(saved.text);
        self.marks.truncate(saved.marks);
        self.defaults.written.insert(value, None);
        Ok(())
      }
    }
  }

  /// Adds `default`, the value `id`, whose type names no type parameter: put together once, and
  /// copied for each other instantiation.
  fn closed_default(&mut self, default: Stated<'a>, id: ValueId) -> Told {
    if let Some(Some(range)) = self.defaults.written.get(&id) {
      let range = range.clone();
      self.room(range.len())?;
      self.text.extend_from_within(range);
      return Ok(());
    }
    let start = self.text.len();
    self.value(default, id)?;
    let range = start..self.text.len();
    self.defaults.written.insert(id, Some(range));
    Ok(())
  }

  /// Adds the value `id` of the model, in `default`, each part by its kind and its own type.
  fn value(&mut self, default: Stated<'a>, id: ValueId) -> Told {
    let model = self.lowered.model;
    let mut steps: Vec<Step<'a>> = vec![Step::Value(id)];
    while let Some(step) = steps.pop() {
      match step {
        Step::Text(text) => self.push(text)?,
        Step::Items(mut rest) => match rest.left.next() {
          Some(&item) => {
            self.push(rest.comma())?;
            steps.extend([Step::Items(rest), Step::Value(item)]);
          }
          None => self.push("]")?,
        },
        Step::Entries(mut rest) => match rest.left.next() {
          Some(&(key, value)) => {
            self.push(rest.comma())?;
            self.push("{key: ")?;
            steps.extend([
              Step::Entries(rest),
              Step::Text("}"),
              Step::Value(value),
              Step::Text(", value: "),
              Step::Value(key),
            ]);
          }
          None => self.push("]")?,
        },
        Step::Fields {
          mut rest,
          write_filled,
        } => {
          // An entry with no name is a default that GraphQL fills itself, unless the object was
          // coerced for another instantiation whose field defaults may differ from this one's.
          let next = rest
            .left
            .find_map(|entry: &ObjectEntry| match entry.name() {
              Some(at) => Some((entry.field(), Some(at), entry.value())),
              None if write_filled && !self.is_left_out(entry.field()) => {
                Some((entry.field(), None, entry.value()))
              }
              None => None,
            });
          let Some((field, at, value)) = next else {
            self.push("}")?;
            continue;
          };
          if let Some(at) = at
            && self.is_left_out(field)
          {
            return Err(self.sets_left_out(default, field, at));
          }
          self.push(rest.comma())?;
          self.push(model.member(field).name())?;
          self.push(": ")?;
          steps.extend([Step::Fields { rest, write_filled }, Step::Value(value)]);
        }
        Step::Value(id) => {
          match self.one(id, &mut steps) {
            Err(Stop::Untold(why)) => return Err(self.untold(default, id, why)),
            Err(Stop::TooDeep) => return Err(self.too_deep(default, id)),
            told => told?,
          };
        }
      }
    }
    Ok(())
  }

  /// Adds the value `id`, or its beginning, and puts what it holds on `steps`.
  fn one(&mut self, id: ValueId, steps: &mut Vec<Step<'a>>) -> Told {
    let model = self.lowered.model;
    let value = model.value(id);
    match value.kind() {
      ValueKind::Null => self.push("null")?,
      ValueKind::Bool(is) => self.push(if is { "true" } else { "false" })?,
      ValueKind::Char(ch) => self.quoted(ch.encode_utf8(&mut [0; 4]))?,
      ValueKind::String(text) => self.quoted(text)?,
      ValueKind::Bytes(bytes) => self.base64(bytes)?,
      ValueKind::Int(int) => {
        let as_text = match self.taken_by(value.ty()) {
          Takes::Int(int) => is_text_integer(int),
          Takes::Id => false,
          _ => return Err(Stop::Untold(Why::Form)),
        };
        let quote = if as_text { "\"" } else { "" };
        self.push(quote)?;
        self.integer(int.is_negative(), int.magnitude())?;
        self.push(quote)?;
      }
      ValueKind::Float(float) => {
        let Takes::Float { single } = self.taken_by(value.ty()) else {
          return Err(Stop::Untold(Why::Form));
        };
        self.float(float.to_f64(), single)?;
      }
      ValueKind::Enum(of) => self.push(model.member(of.value()).name())?,
      ValueKind::List(items) | ValueKind::Set(items) => {
        self.push("[")?;
        steps.push(Step::Items(Rest::new(items.iter())));
      }
      ValueKind::Map(entries) => {
        self.push("[")?;
        steps.push(Step::Entries(Rest::new(entries.iter())));
      }
      ValueKind::Object(entries) => {
        // GraphQL refuses a field that is written twice, and nothing says which of the two counts.
        let mut fields: BTreeSet<MemberId> = BTreeSet::new();
        for entry in entries {
          if entry.name().is_some() && !fields.insert(entry.field()) {
            return Err(Stop::Untold(Why::Spelling));
          }
        }
        self.push("{")?;
        steps.push(Step::Fields {
          rest: Rest::new(entries.iter()),
          write_filled: value.is_converted_object(),
        });
      }
      ValueKind::Variant(variant) => self.variant(value.ty(), variant, steps)?,
      ValueKind::Literal(literal) => {
        if !matches!(self.taken_by(value.ty()), Takes::Literal) {
          return Err(Stop::Untold(Why::Form));
        }
        self.kept_literal(value.literal_row(), literal.text())?;
      }
      // No input of an analysis that is ok holds either.
      ValueKind::Type(_) | ValueKind::Unresolved => return Err(Stop::Untold(Why::Form)),
    }
    Ok(())
  }

  /// Writes a custom-scalar literal kept as written, caching the rendered output per shared
  /// literal table row so copies never re-parse the source text.
  fn kept_literal(&mut self, row: Option<u32>, text: &str) -> Told {
    let emit = |out: &mut String, max: usize, entry: &CachedLiteral| -> Told {
      match entry {
        CachedLiteral::Text(rendered) => {
          if rendered.len() > max - out.len() {
            return Err(Stop::Full);
          }
          out.push_str(rendered);
          Ok(())
        }
        CachedLiteral::Full => Err(Stop::Full),
        CachedLiteral::TooDeep => Err(Stop::TooDeep),
        CachedLiteral::Spelling => Err(Stop::Untold(Why::Spelling)),
      }
    };
    if let Some(row) = row {
      let entry = self.defaults.literals.entry(row).or_insert_with(|| {
        #[cfg(test)]
        {
          self.defaults.literal_parses = self.defaults.literal_parses.saturating_add(1);
        }
        render_kept_literal(text, self.max_nesting_depth, self.max)
      });
      return emit(&mut self.text, self.max, entry);
    }
    #[cfg(test)]
    {
      self.defaults.literal_parses = self.defaults.literal_parses.saturating_add(1);
    }
    let rendered = render_kept_literal(text, self.max_nesting_depth, self.max);
    emit(&mut self.text, self.max, &rendered)
  }

  /// Adds the beginning of `variant`, a value of the union `ty`: the field of its member. A member
  /// that is a union has no field, and the variant inside says which has.
  fn variant(&mut self, ty: TyId, variant: VariantValue, steps: &mut Vec<Step<'a>>) -> Told {
    let lowered = self.lowered;
    let model = lowered.model;
    let untold = Stop::Untold(Why::Form);
    let (Some(index), Some(value)) = (variant.index(), variant.value()) else {
      return Err(untold);
    };
    let Some(union) = lowered.named.closed.find(model, ty) else {
      return Err(untold);
    };
    let Some(def) = lowered.named.closed.rows.def(union) else {
      return Err(untold);
    };
    let Some(&member) = model.def(def).union_members().get(index as usize) else {
      return Err(untold);
    };
    if let Some(key) = lowered.named.keys.get(&Around { union, member }) {
      self.push("{")?;
      self.push(key)?;
      self.push(": ")?;
      steps.push(Step::Text("}"));
    } else if !matches!(model.value(value).kind(), ValueKind::Variant(_)) {
      return Err(untold);
    }
    steps.push(Step::Value(value));
    Ok(())
  }

  /// Adds `default`, the value `id`, whose type names a type parameter, as it is for the type
  /// `used` in the type of the row `within`.
  fn open_default(&mut self, default: Stated<'a>, id: ValueId, within: RowId, used: Use) -> Told {
    let literal: Literal<'a> = match self.lowered.model.value(id).kind() {
      ValueKind::Literal(literal) => literal,
      // `null`, and lists, sets and maps that are empty: the same for each instantiation.
      ValueKind::Null | ValueKind::List(_) | ValueKind::Set(_) | ValueKind::Map(_) => {
        return self.value(default, id);
      }
      _ => return Err(self.untold_in(default, within, Why::Form)),
    };
    let nodes = match self.defaults.read.remove(&id) {
      Some(nodes) => nodes,
      None => match read(literal.text(), self.max_nesting_depth) {
        Ok(nodes) => nodes,
        Err(UnreadLiteral::TooDeep) => return Err(self.too_deep(default, id)),
        Err(UnreadLiteral::Spelling) => {
          let why = match self.taken_under(used.ty) {
            Takes::Other => Why::Form,
            _ => Why::Spelling,
          };
          return Err(self.untold_in(default, within, why));
        }
      },
    };
    let place = Place {
      ty: used.ty,
      default,
    };
    match self.literal(&nodes, Some(place)) {
      Ok(()) => {
        self.defaults.read.insert(id, nodes);
        Ok(())
      }
      Err(Stop::Untold(why)) => Err(self.untold_in(default, within, why)),
      Err(stop) => Err(stop),
    }
  }

  /// Adds the literal that was read as `nodes`: as a value of the type at `place`, or, with none,
  /// as a custom scalar keeps it, whose names are names, since a constant would have been its
  /// value.
  fn literal(&mut self, nodes: &[Node<'a>], place: Option<Place<'a>>) -> Told {
    let model = self.lowered.model;
    let rows = &self.lowered.named.closed.rows;
    let mut open: Vec<Open> = Vec::new();
    for Node { field, kind } in nodes {
      let mut ty: Option<RowId> = place.map(|place: Place<'a>| place.ty);
      if let Some(holder) = open.last_mut() {
        holder.left = holder.left.saturating_sub(1);
        if !core::mem::replace(&mut holder.first, false) {
          self.push(", ")?;
        }
        ty = match (holder.holds, field, place) {
          (Holds::Elements(element), _, _) => Some(element),
          (Holds::Fields(object), Some(field), Some(place)) => {
            Some(self.field_type(place.default, object, *field)?)
          }
          (Holds::Kept | Holds::Fields(_), _, _) => None,
        };
      }
      if let Some(field) = field {
        self.push(field.name)?;
        self.push(": ")?;
      }
      let mut expected = Takes::Literal;
      // A value that is no list, where one is expected, is the one element of it.
      let mut around: usize = 0;
      let mut element = None;
      if let Some(mut row) = ty
        && !matches!(kind, NodeKind::Null)
      {
        loop {
          let held = rows.args(row).first().map(|arg: &Arg| arg.ty);
          match (rows.head(row), held) {
            (Head::List, Some(held)) if matches!(kind, NodeKind::List(_)) => {
              element = Some(held);
              break;
            }
            (Head::List, Some(held)) => {
              self.push("[")?;
              around = around.saturating_add(1);
              row = held;
            }
            (Head::Def(def), Some(held)) if def == model.builtins().non_zero() => {
              row = held;
            }
            (Head::Def(def), _) => {
              expected = takes(model, def);
              ty = Some(row);
              break;
            }
            (Head::List, None) => return Err(Stop::Untold(Why::Form)),
          }
        }
      }
      let holds = match (kind, expected) {
        (NodeKind::List(_), _) if element.is_some() => element.map(Holds::Elements),
        (NodeKind::List(_) | NodeKind::Object(_), Takes::Literal) => Some(Holds::Kept),
        (NodeKind::Object(_), Takes::Object) => ty.map(Holds::Fields),
        (NodeKind::List(_) | NodeKind::Object(_), _) => return Err(Stop::Untold(Why::Form)),
        _ => None,
      };
      match (kind, holds) {
        (&NodeKind::List(left) | &NodeKind::Object(left), Some(holds)) => {
          let (start, end) = match kind {
            NodeKind::List(_) => ("[", "]"),
            _ => ("{", "}"),
          };
          self.push(start)?;
          open.push(Open {
            left,
            first: true,
            holds,
            end,
            around,
          });
        }
        _ => {
          self.leaf(kind, expected, place.is_none())?;
          self.close_lists(around)?;
        }
      }
      while let Some(done) = open.pop_if(|holder: &mut Open| holder.left == 0) {
        self.push(done.end)?;
        self.close_lists(done.around)?;
      }
    }
    Ok(())
  }

  /// Adds `kind`, a part of a literal that holds no other, where a type that takes `takes` stands.
  /// `names` says that a name is one, and no constant's.
  fn leaf(&mut self, kind: &NodeKind<'a>, takes: Takes, names: bool) -> Told {
    let spelling = Err(Stop::Untold(Why::Spelling));
    match (kind, takes) {
      (NodeKind::Null, _) => self.push("null")?,
      (_, Takes::Other) => return Err(Stop::Untold(Why::Form)),
      (NodeKind::Bool(is), Takes::Bool | Takes::Literal) => {
        self.push(if *is { "true" } else { "false" })?;
      }
      (NodeKind::Int(text), Takes::Int(int)) => {
        let quote = if is_text_integer(int) { "\"" } else { "" };
        self.push(quote)?;
        self.decimal(text)?;
        self.push(quote)?;
      }
      (NodeKind::Int(text), Takes::Id) => self.decimal(text)?,
      (NodeKind::Int(text) | NodeKind::Float(text), Takes::Float { single }) => {
        let Some(read) = number::decimal_float(text.as_bytes()) else {
          return spelling;
        };
        let value = if single {
          read.single.map(f64::from)
        } else {
          read.value
        };
        let Some(value) = value else {
          return spelling;
        };
        self.float(value, single)?;
      }
      (NodeKind::Int(text) | NodeKind::Float(text), Takes::Literal) => {
        if !is_graphql_number(text) {
          return spelling;
        }
        self.push(text)?;
      }
      (NodeKind::String(text), Takes::Text | Takes::Id | Takes::Literal) => self.quoted(text)?,
      (NodeKind::String(text), Takes::Bytes) => self.base64(text.as_bytes())?,
      (NodeKind::Path { last, .. }, Takes::Enum(def)) => {
        // A constant that shares its name with a value of the enum is refused by the analysis, so
        // a name that is a value's is that value.
        if self.member_of(def, last).is_none() {
          return Err(Stop::Untold(Why::Name));
        }
        self.push(last)?;
      }
      (NodeKind::Path { last, bare: true }, Takes::Literal) if names => self.push(last)?,
      (NodeKind::Path { .. }, Takes::Literal) if names => return spelling,
      (NodeKind::Path { .. }, _) => return Err(Stop::Untold(Why::Name)),
      _ => return spelling,
    }
    Ok(())
  }

  /// Adds the ends of `count` lists.
  fn close_lists(&mut self, count: usize) -> Written {
    iter::repeat_n("]", count).try_for_each(|end: &str| self.push(end))
  }

  /// The input field or enum value named `name` on `def`, indexed the first time a literal asks
  /// of `def`.
  fn member_of(&mut self, def: DefId, name: &str) -> Option<MemberId> {
    let model = self.lowered.model;
    let mut counter = NameCounter::default();
    let list = self.defaults.members.entry(def).or_insert_with(|| {
      let of = model.def(def);
      let range = match of.kind() {
        DefKind::InputObject => of.input_fields(),
        DefKind::Enum => of.enum_values(),
        _ => return Vec::new(),
      };
      let mut list: Vec<NamedMember<'a>> = range
        .into_iter()
        .map(|id: MemberId| NamedMember {
          name: model.member(id).name(),
          id,
        })
        .collect();
      list.sort_by(|left: &NamedMember<'a>, right: &NamedMember<'a>| {
        counter.cmp(left.name, right.name)
      });
      list.dedup_by(
        |later: &mut NamedMember<'a>, earlier: &mut NamedMember<'a>| {
          counter.cmp(later.name, earlier.name).is_eq()
        },
      );
      list
    });
    let found = list
      .binary_search_by(|entry: &NamedMember<'a>| counter.cmp(entry.name, name))
      .ok()
      .map(|index: usize| list[index].id);
    #[cfg(test)]
    {
      self.defaults.comparisons = self
        .defaults
        .comparisons
        .saturating_add(counter.comparisons);
    }
    found
  }

  /// The type of the field `field`, which a literal of `default` sets, in the input object
  /// `object`.
  fn field_type(
    &mut self,
    default: Stated<'a>,
    object: RowId,
    field: Field<'a>,
  ) -> Result<RowId, Stop> {
    let def = self
      .lowered
      .named
      .closed
      .rows
      .def(object)
      .ok_or(Stop::Untold(Why::Form))?;
    let member = self
      .member_of(def, field.name)
      .ok_or(Stop::Untold(Why::Form))?;
    if self.is_left_out(member) {
      let at = default.at.span().map_or(default.at, |whole: SimpleSpan| {
        let start = whole.start().saturating_add(field.at);
        Location::new(
          default.at.source(),
          SimpleSpan::new(start, start.saturating_add(field.name.len())),
        )
      });
      return Err(self.sets_left_out(default, member, at));
    }
    let held = Held { ty: object, member };
    match self.lowered.named.uses.get(&held) {
      Some(used) => Ok(used.ty),
      None => Err(Stop::Untold(Why::Form)),
    }
  }

  // ---- What a type takes ------------------------------------------------------------------------

  /// What the closed type `ty` of the model takes, a `NonZero` what it holds does.
  fn taken_by(&self, mut ty: TyId) -> Takes {
    let model = self.lowered.model;
    while let TyKind::Named(NamedTy { def, args }) = model.ty(ty).kind() {
      match args.first() {
        Some(&held) if def == model.builtins().non_zero() => ty = held,
        _ => return takes(model, def),
      }
    }
    Takes::Other
  }

  /// What the type of `row` takes under its lists, a `NonZero` what it holds does.
  fn taken_under(&self, mut row: RowId) -> Takes {
    let model = self.lowered.model;
    let rows = &self.lowered.named.closed.rows;
    loop {
      match (rows.head(row), rows.args(row).first()) {
        (Head::List, Some(arg)) => row = arg.ty,
        (Head::List, None) => return Takes::Other,
        (Head::Def(def), Some(arg)) if def == model.builtins().non_zero() => row = arg.ty,
        (Head::Def(def), _) => return takes(model, def),
      }
    }
  }

  // ---- The leaves -------------------------------------------------------------------------------

  /// Adds the digits of `text`, a decimal integer of GraphQLx, as GraphQL has them: with no `_` and
  /// no zero in front, and with no sign for zero. Nothing is computed, so its length is all it
  /// costs.
  fn decimal(&mut self, text: &str) -> Told {
    let scanned =
      number::scan(text.as_bytes(), Radix::Decimal).ok_or(Stop::Untold(Why::Spelling))?;
    if scanned.significant == 0 {
      self.push("0")?;
      return Ok(());
    }
    if scanned.negative {
      self.push("-")?;
    }
    for digits in text.trim_start_matches(['-', '_', '0']).split('_') {
      self.push(digits)?;
    }
    Ok(())
  }

  /// Adds an integer of any width in decimal: `magnitude`, little-endian, below zero when
  /// `negative`.
  fn integer(&mut self, negative: bool, magnitude: &[u8]) -> Written {
    let groups = nines(magnitude);
    let Some((first, rest)) = groups.split_last() else {
      return self.push("0");
    };
    if negative {
      self.push("-")?;
    }
    self.format(format_args!("{first}"))?;
    for group in rest.iter().rev() {
      self.format(format_args!("{group:09}"))?;
    }
    Ok(())
  }

  /// Adds the shortest decimal that a reader of doubles reads as `value`, which is an `f32`'s when
  /// `single`: then a reader that makes an `f32` of that double has it again.
  ///
  /// The form is that of std's `Debug`, which has a fraction or an exponent for every finite
  /// float, as GraphQL's has. std does not promise to keep it, so the tests hold each shape of it.
  fn float(&mut self, value: f64, single: bool) -> Written {
    if single {
      let exact = value as f32;
      let short = format!("{exact:?}");
      // The shortest text of an `f32` may lie, as a double, in the middle of two of them, and then
      // it goes to the even one, which may be the other.
      let read = short
        .parse::<f64>()
        .map(|read: f64| (read as f32).to_bits());
      if read == Ok(exact.to_bits()) {
        return self.push(&short);
      }
    }
    self.format(format_args!("{value:?}"))
  }

  /// Adds `bytes` in Base64, in quotes: the standard alphabet, with its padding.
  fn base64(&mut self, bytes: &[u8]) -> Written {
    self.push("\"")?;
    for octets in bytes.chunks(3) {
      let mut group = [0u8; 4];
      group[1..=octets.len()].copy_from_slice(octets);
      let bits = u32::from_be_bytes(group);
      let mut four = [b'='; 4];
      for (place, letter) in (0u32..).zip(&mut four).take(octets.len() + 1) {
        *letter = BASE64[((bits >> (18 - 6 * place)) & 0x3f) as usize];
      }
      self.push(core::str::from_utf8(&four).unwrap_or_default())?;
    }
    self.push("\"")
  }

  /// Adds what `piece` formats to.
  fn format(&mut self, piece: fmt::Arguments<'_>) -> Written {
    Formatted(self)
      .write_fmt(piece)
      .map_err(|_: fmt::Error| Full)
  }

  // ---- What is refused --------------------------------------------------------------------------

  /// `Owner.member`, or `Owner.field(argument)`, quoted as a report quotes what the program spells.
  fn member_path(&self, member: Member<'a>) -> String {
    let model = self.lowered.model;
    let owner = model.def(member.owner()).name();
    let (owner, name) = (Excerpt(owner.as_bytes()), Excerpt(member.name().as_bytes()));
    match member.parent() {
      Some(field) => {
        let field = model.member(field).name();
        format!("{owner}.{}({name})", Excerpt(field.as_bytes()))
      }
      None => format!("{owner}.{name}"),
    }
  }

  /// Reports that `default` holds the value `id`, which nests deeper than
  /// [`Lowering::with_max_nesting_depth`](super::Lowering::with_max_nesting_depth) admits.
  fn too_deep(&mut self, default: Stated<'a>, id: ValueId) -> Stop {
    let at = self.lowered.model.value(id).location();
    if let Some(mut report) = self.reports.start(DiagnosticKind::ResourceLimit, at) {
      let member = self.member_path(default.member);
      report = report
        .message(format!(
          "the default of `{member}` nests deeper than `Lowering::with_max_nesting_depth`, {}, \
           admits",
          self.max_nesting_depth
        ))
        .help("raise the bound with `Lowering::with_max_nesting_depth`, or flatten the default");
      if !holds(default.at, at) {
        report = report.label(default.at, "this default uses it");
      }
      self.reports.keep(report);
    }
    Stop::Refused
  }

  /// Reports that `default` holds the value `id`, which GraphQL cannot say.
  fn untold(&mut self, default: Stated<'a>, id: ValueId, why: Why) -> Stop {
    let at = self.lowered.model.value(id).location();
    if let Some(mut report) = self.reports.start(DiagnosticKind::UnsupportedInGraphql, at) {
      let member = self.member_path(default.member);
      report = report
        .message(format!(
          "the default of `{member}` has a value that GraphQL cannot say"
        ))
        .help(why.help());
      if !holds(default.at, at) {
        report = report.label(default.at, "this default uses it");
      }
      self.reports.keep(report);
    }
    Stop::Refused
  }

  /// Reports that what `default` is in the instantiation `within` cannot be told. It stands in a
  /// definition that may be another package's, so what led to the instantiation is labelled.
  fn untold_in(&mut self, default: Stated<'a>, within: RowId, why: Why) -> Stop {
    let report = self
      .reports
      .start(DiagnosticKind::UnsupportedInGraphql, default.at);
    if let Some(report) = report {
      let member = self.member_path(default.member);
      let rows = &self.lowered.named.closed.rows;
      let within = format!("{}", ClosedType::new(self.lowered.model, rows, within));
      let within = Excerpt(within.as_bytes());
      self.reports.keep(
        report
          .message(format!(
            "the default of `{member}` cannot be told for `{within}`"
          ))
          .label(self.at, format!("this leads to `{within}`"))
          .help(why.help()),
      );
    }
    Stop::Refused
  }

  /// Reports that `default` sets, at `at`, the field `field`, which is left out of the schema.
  fn sets_left_out(&mut self, default: Stated<'a>, field: MemberId, at: Location) -> Stop {
    if let Some(mut report) = self.reports.start(DiagnosticKind::UnsupportedInGraphql, at) {
      let member = self.member_path(default.member);
      let field = self.member_path(self.lowered.model.member(field));
      report = report
        .message(format!(
          "the default of `{member}` sets `{field}`, which is left out"
        ))
        .help("take the field out of the default, or keep it in the schema");
      if !holds(default.at, at) {
        report = report.label(default.at, "this default uses it");
      }
      self.reports.keep(report);
    }
    Stop::Refused
  }
}

/// Where a literal under a type parameter stands.
#[derive(Clone, Copy)]
struct Place<'a> {
  /// The type that is expected there.
  ty: RowId,
  /// The default that it is.
  default: Stated<'a>,
}

/// Whether `inner` lies within `outer`. A value that a constant gives does not lie in the default
/// that names it.
fn holds(outer: Location, inner: Location) -> bool {
  outer.source() == inner.source()
    && match (outer.span(), inner.span()) {
      (Some(outer), Some(inner)) => outer.start() <= inner.start() && inner.end() <= outer.end(),
      _ => false,
    }
}

/// The digits of `magnitude`, little-endian, nine in each group, the last nine first; none for
/// zero. It divides again and again, which for the widest integer there is, of 65536 bits, is two
/// million small steps.
fn nines(magnitude: &[u8]) -> Vec<u32> {
  const GROUP: u64 = 1_000_000_000;
  let mut limbs: Vec<u32> = magnitude
    .chunks(4)
    .map(|octets: &[u8]| {
      let mut limb = [0u8; 4];
      limb[..octets.len()].copy_from_slice(octets);
      u32::from_le_bytes(limb)
    })
    .collect();
  let mut groups: Vec<u32> = Vec::new();
  while limbs.last() == Some(&0) {
    limbs.pop();
  }
  while !limbs.is_empty() {
    let mut left: u64 = 0;
    for limb in limbs.iter_mut().rev() {
      let value = (left << 32) | u64::from(*limb);
      // What is left is below the divisor, so the quotient has 32 bits at most.
      *limb = (value / GROUP) as u32;
      left = value % GROUP;
    }
    groups.push(left as u32);
    while limbs.last() == Some(&0) {
      limbs.pop();
    }
  }
  groups
}

/// Exercises `Writer::settle_default` with an unreported `Stop::Untold` so tests can verify it
/// fails closed for both closed and open defaults.
#[cfg(test)]
pub(super) fn settle_untold_for_test(
  lowered: &super::Lowered<'_>,
  member: MemberId,
  within: RowId,
  closed: bool,
  ceiling: usize,
) -> Result<String, crate::graphqlx::diagnostic::Diagnostics> {
  let model = lowered.model;
  let member = model.member(member);
  let value = member.default().expect("member has a default");
  let mut writer = Writer::new(
    lowered,
    super::MAX_TEXT_BYTES,
    smear_lexer::limits::MAX_NESTING_DEPTH,
    ceiling,
  );
  let _ = writer.push("a: Int");
  let saved = Checkpoint {
    text: writer.text.len(),
    marks: writer.marks.len(),
  };
  let _ = writer.push(" = ");
  let default = Stated {
    member,
    at: model.value(value).location(),
  };
  writer.mark(default.at);
  let _ = writer.settle_default(
    default,
    value,
    (!closed).then_some(within),
    saved,
    Err(Stop::Untold(Why::Form)),
  );
  assert_eq!(writer.text, "a: Int");
  assert_eq!(writer.marks.len(), saved.marks);
  writer.reports.finish()?;
  Ok(writer.text)
}
