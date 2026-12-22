//! Lowering: what each declaration holds beyond its identity, written into the model.
//!
//! # Extensions
//!
//! Before the definitions, each extension finds its target: its path, resolved in the module the
//! extension is written in, in the type namespace, or in the directive namespace for `extend
//! directive`, with no generic parameter in scope. A target that names nothing is reported by name
//! resolution, where it is written. A target that names a definition of another kind than the
//! extension's keyword is reported as `extension-kind-mismatch`, at the target, with a label at the
//! definition. A target that is an alias, `NonZeroU32` and its kin, spells an instantiation of
//! `core`'s `NonZero` and is no definition of its own: it is reported at the target, with GraphQL's
//! `undefined-extension-target` when it is one segment with no root and `unresolved-path`
//! otherwise. Each way the extension contributes nothing and nothing inside it is lowered: one
//! mistake, one diagnostic. Every other extension is a contribution of its target, after the
//! definition's own, by source id and position wherever each is written: named where its target
//! path is written, and spanning from its `extend` to its last token. The parameter names an
//! extension writes name its target's parameters by position, and are no type parameters of their
//! own: each is kept with its extension, for the rule that judges them distinct. A list of them
//! names every one of its target's parameters: a list of another length is `generic-arity`, at the
//! list, with a label at the definition's name, and the extension still contributes what it writes.
//! An extension that writes no list names none of its target's parameters, whatever their count,
//! and a name in it resolves as any other name of its module does.
//!
//! # The definitions
//!
//! Lowering walks the definitions in `DefId` order and appends, for each, what holds no type
//! occurrence, value or application:
//!
//! 1. its contributions: its own, from where its declaration is written, named where its name is
//!    and spanning from its description, or its first keyword, to its last token; then each of its
//!    extensions. A primitive `core` materialises has the whole of `core`'s package source for its
//!    own, which writes nothing else;
//! 2. its type parameters, in written order, each named where its name is written. A definition
//!    that replaces a GraphQL built-in keeps the built-in's identity, which has no type parameter:
//!    a list it writes is `generic-arity`, at the list, and nothing of it is lowered, neither a
//!    parameter, nor a default, nor its `where` clause. Its names stay in scope, so a path inside
//!    it that names one names a position no parameter has;
//! 3. a directive definition's locations, in written order, whether it is `repeatable`, and whether
//!    its applications state a field's default, as its package says;
//! 4. its direct members, contribution by contribution and as written within each: an object's or
//!    an interface's fields, an input object's fields, an enum's values, a directive definition's
//!    arguments;
//! 5. then the arguments of its fields, field by field, each field's as written.
//!
//! So a definition's direct members come before every argument of its fields, which is the
//! `MemberId` order. A member is named where its name is written, and spans from its description,
//! or its first token, to its last token. A description is cooked as a definition's is: absent
//! when none is written, and empty when an empty one is. A name is cooked as a definition's name
//! is, each sequence that is not UTF-8 replaced by U+FFFD, which no document lowering reads holds:
//! every one is of text. A directive definition's arguments are also kept by their directive and
//! their names, the first of each name, for the applications that name them.
//!
//! A field a supplied package writes that declares more arguments than
//! `Limits::max_field_arguments` admits, in its definition or in an extension of it, and a
//! directive definition it writes that declares more than `Limits::max_directive_arguments`, are
//! `resource-limit` once, at the field's or the directive's name, labelled at the first argument
//! past the bound. Each keeps every argument it declares, so nothing downstream sees fewer than are
//! written, and no argument of the built-in library is counted.
//!
//! A kind of definition this lowering does not know, which only a parser newer than the analyzer
//! makes, is reported as `unknown-item`, once per file, and nothing of it is lowered. The collect
//! walk has reported every such item already, where it met the first of a file's, so lowering's
//! report is made only where the walk made none.
//!
//! # The occurrences
//!
//! A second walk over the definitions, in `DefId` order, appends every type occurrence and
//! directive application in the order the model's walk reaches it, and reads every written value:
//! each type parameter's default, then each bound; the `implements` entries, then the union
//! members, then the applications, each over every contribution in turn; then each direct member's
//! type, default and applications, and right after a field's, each of its arguments' the same way.
//! The first walk has appended every member by then, the arguments of every directive definition
//! among them, so each one's id is known, whichever definition comes first.
//!
//! A written type is one occurrence, appended before what it nests: its arguments in order, each
//! with everything it nests before the next, or its element, walked with an explicit stack. It
//! keeps its path as written, `Int` staying `Int` and an extension's own name for a parameter
//! staying its own, and its written arguments, however many its definition has parameters. Its
//! path is resolved once, where its contribution is written: in the module the extension is
//! written in for an extension, and in the root package's root module for a built-in that package
//! replaces. In scope are the contribution's generic parameters, built into one table for each
//! contribution: a definition's own, in every one of its parameters' defaults too, and an
//! extension's own names, each naming its target's parameter at the same position. A path that
//! names nothing leaves its occurrence unresolved, with its path and its arguments, once name
//! resolution has reported it with the code of its place. An alias such as `NonZeroU32` names
//! `core`'s `NonZero`, with its path and its arguments as written, none unless it is written with
//! some, as a `NonZero` a `use` item renames does too; the primitive the alias spells is noted
//! beside the row, whatever is written with it, for instantiation, which alone tells the two apart
//! and refuses an alias's arguments. No type is interned: an occurrence's type is instantiation's.
//!
//! A written type a supplied package writes is the root of a chain: itself and the elements of its
//! lists, down to the first that is no list. Each type argument is the root of a chain of its own.
//! A chain with more list and non-null wrappers than `Limits::max_type_wrappers` admits, one for
//! each list and one for each `!` it writes, is `resource-limit` once, at its root, the whole of
//! the type; the type is lowered as written all the same. No type of the built-in library is
//! counted.
//!
//! A bound is its definition's own: a `where` predicate whose left side is one of the definition's
//! type parameters, written with no argument, gives each interface it names as a bound of that
//! parameter, located at the predicate. Any other left side, and any `where` clause on an
//! extension, is `invalid-bound`, and nothing of it is lowered. A right side is an interface, a
//! marker among them, with or without type arguments: once its occurrence is appended, one that
//! names a definition of another kind, an alias such as `NonZeroU32` or a type parameter is
//! `invalid-bound` too, at the right side, and the bound is still recorded, as written.
//!
//! An application keeps its directive's path as written, and its directive is resolved where it
//! is written, as a type is. One whose directive names nothing stays, unresolved, with no type
//! argument and no argument: nothing inside it is lowered. Otherwise its type arguments follow,
//! each an occurrence, then its arguments: each written argument is looked up by its name among
//! the directive definition's, one lookup each; one the definition does not declare is
//! `undefined-directive-argument`, with the nearest name it does declare in its help, and is not
//! kept; the rest are kept in the definition's order, an argument written twice twice, and their
//! values are read in that order.
//!
//! Lowering writes no value. A written value, a member's default or an argument's, is read into a
//! tree, kept with the member whose default it is or with the application, the argument it sets
//! and where its name is written: one node for each literal it writes, the value first and then
//! what it holds, in pre-order, walked with an explicit stack. A node keeps its syntactic kind and
//! where it is written, a number its radix, a boolean its value, a path its root and its segments,
//! interned as written, and an object each field's name, found among the names interned and never
//! interned, with where it is written. No path in it is resolved: coercion, which runs after
//! instantiation and knows the type expected, makes the model's values of the trees.
//!
//! A value may write a type before it, `Url("…")` or `Circle<f32> { r: 1 }`: its head. A head is a
//! type occurrence, and so is each type nested in one, but no walk of the model reaches them: their
//! rows are appended after every other, the schema's included, in one block, head by head in the
//! order the values are read, each head's in pre-order. Each path is resolved where it is read, as
//! a written type's is, and a type argument that names nothing is reported as one is anywhere. A
//! head's own name is resolved in silence: one that names no type leaves its occurrence unresolved,
//! and what it does name is kept beside it with its path, since what to say of it turns on the type
//! expected. A head in a value past `Limits::max_values` is not read, as nothing of that value is.
//!
//! A value a supplied package writes is charged its literals to `Limits::max_values`, all of them,
//! before any of it is read: they are counted with a stack as deep as the value nests, and no
//! further than one past what is left, and the budget is the analysis's one, which coercion goes on
//! spending. One whose literals are more than is left is `resource-limit` once, at the whole of it,
//! charged nothing, and its tree is one node where the whole value is written: none of its literals
//! is read, no path in it is interned and no field's name is looked up. A later value that fits is
//! still read. A literal lowering never reaches costs nothing, one in an application whose
//! directive names nothing or in an argument its directive does not declare, and no literal of the
//! built-in library is charged.
//!
//! Primitive discovery, the pass before lowering that finds the primitives a program writes, has
//! read every written value's paths whatever `Limits::max_values` says, a refused value's among
//! them: a primitive only a refused value spells is still declared, one definition per primitive at
//! most, counted by `Limits::max_definitions`, and that walk costs what the parsed document already
//! holds.
//!
//! # The schema
//!
//! After every definition's contributions come the schema's, appended once the second walk over the
//! definitions has ended, which appends no contribution: every schema definition any package
//! writes, by source id and position, then every schema extension, likewise, each marked as what
//! it is. A schema item's contribution is named where its first keyword is written, `schema` or
//! `extend`: the six bytes the item's node starts with, as the parser spans a schema definition
//! from its `schema` and a schema extension from its `extend`. It spans the whole item, a
//! description included. The schema is the root package's: the first schema definition the root
//! package writes gives it its description, its roots and its applications, and each schema
//! extension the root package writes gives it its roots and its applications. Every other schema
//! item writes nothing into it, and nothing in it is lowered: it is a contribution alone, which is
//! what the rules that refuse a second schema definition, or a dependency's schema item, read.
//!
//! The roots are read item by item, in contribution order, and each item's as written: the first
//! for an operation is the schema's, and each later one is `duplicate-root-operation-type`, with a
//! label at the first, and is not lowered. With no schema definition of the root package's, an
//! object type its root module itself declares named `Query`, `Mutation` or `Subscription` is that
//! operation's root, presumed before any extension's is read; a name a `use` item or the prelude
//! gives is none. The roots written are then lowered, query, mutation and then subscription,
//! however they were written, each a type occurrence resolved where its item is written, with no
//! generic parameter in scope; then the schema's applications, item by item.
//!
//! # Generic once
//!
//! This is the last step that sees a parsed document, and so the last that is generic: a document
//! is `TypeSystemDocument<&str>`, or `TypeSystemDocument<&[u8]>` for a byte text that is not UTF-8,
//! never the caller's own text type. Each walk is written once, generic over the slice type, and
//! each item is dispatched on its document's parser where it is walked. Lowering copies every
//! spelling the model keeps, so the model it builds borrows nothing; the trees it answers borrow
//! the sources' texts and no document, and everything after it is compiled once.

use core::{convert::Infallible, num::NonZeroU32};
use std::{
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use smear_lexer::{
  decode_string_value_to_string,
  graphqlx::{FloatSuffix, LitFloat, LitInt},
};
use smear_parser::graphqlx::ast::{
  self, BinaryOperatorKind, ConstArgument, ConstDefinition, ConstDirective, ConstDirectives,
  ConstInputValue, ConstObjectField, DefaultInputValue, DefinitionName,
  DescribedTypeSystemDefinition, EnumValueDefinition, ExecutableDirectiveLocation, Expression,
  ExtensionName, FieldDefinition, ImplementInterfaces, InputValueDefinition, Name, Path,
  PrefixOperatorKind, RootOperationTypeDefinition, StringValue, TermOperators, Type,
  TypeDefinition, TypeExtension, TypePath, TypeSystemDefinition, TypeSystemDirectiveLocation,
  TypeSystemExtension, TypeSystemItem, WhereClause,
};
use tokora::{
  SimpleSpan,
  diagnostic::Location,
  pratt::{
    PrattFrame, PrattInfix, PrattOffer, PrattPoll, PrattRHS, PrattReduction, PrattResolver,
    Precedenced,
  },
  span::AsSpan,
};

use super::{
  builtin::{TYPE, spelled},
  code::{DiagnosticKind, schema},
  collect::{Items, unknown_item},
  declare::{Binding, Declaration, Declarations, Entry, Item},
  diagnostic::{Diagnostic, Excerpt, Reporter},
  id::{ApplicationId, DefId, IdRange, MemberId, ModuleId, SourceId, Sym, TypeExprId, dense},
  limits::Limits,
  model::{
    BinaryOp, DefKind, DirectiveLocation, IntPrimitive, MemberKind, ModelBuilder, PathRoot,
    Primitive, Root, RootOperation, Run, UnaryOp, Written,
  },
  raw::{
    BlockNodeMeta, FloatSpelling, FloatSuffixKind, Given, HeadName, HeadOwner, IntSpelling, Radix,
    RawArgument, RawField, RawHead, RawKind, RawTree, RawValues,
  },
  resolve::{self, NonZeroAlias, ParamName, Position, Request, Resolved, Scopes, Wanted},
  set::{PackageView, ROOT},
  source::SourceMap,
};

/// The length of a schema item's first keyword, `schema` or `extend`.
const KEYWORD: usize = 6;

/// Lowers what `declarations` holds into `builder`, which holds every package, module and
/// definition already, resolving each path through `scopes` and reporting into `reporter`;
/// `sources` numbers the sources of `packages`, and `limits` bounds the shapes a supplied package
/// writes and the literals lowering reads of it. Answers every written value, read from the texts
/// of `packages`, for coercion, with what `Limits::max_values` has left.
pub(crate) fn lower<'p>(
  packages: &[PackageView<'p>],
  declarations: &Declarations<'_, '_>,
  scopes: &Scopes<'_>,
  sources: &SourceMap,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
  limits: &Limits,
) -> RawValues<'p> {
  // Each source's text, by `SourceId`, numbered as `sources` numbers them: a package source has
  // none.
  let mut texts: Vec<&'p [u8]> = Vec::with_capacity(sources.len() as usize);
  for package in packages {
    texts.push(&[]);
    for file in &package.files {
      texts.push(file.text.bytes());
    }
  }
  let mut lowering = Lowering {
    builder,
    reporter,
    scopes,
    limits,
    supplied: sources.package_sources(ROOT).start(),
    values: RawValues::new(texts, limits.max_values()),
    text: String::new(),
    field_ids: Vec::new(),
    next_field: 0,
    arguments: BTreeMap::new(),
    stating: BTreeMap::new(),
    reported_unknown: declarations.reported.iter().copied().collect(),
    firsts: Vec::with_capacity(declarations.defs.len()),
    next_member: 0,
    direct: 0,
    argument: 0,
    segments: Vec::new(),
    type_args: Vec::new(),
    heads: Vec::new(),
    head_types: Vec::new(),
    head_segments: Vec::new(),
  };
  for (index, package) in packages.iter().enumerate() {
    // A name never interned is declared nowhere.
    if let Some(name) = package.default_directive
      && let Some(name) = lowering.builder.find(name)
      && let Some(directive) = declarations.own_directive(index, name)
    {
      lowering.stating.insert(directive, None);
    }
  }
  let attached = lowering.targets(declarations);
  // `attached` is sorted by target, so each definition's extensions are the next run of it. The
  // first walk appends what holds no occurrence; the second, every occurrence.
  let mut next = 0;
  for (index, declaration) in declarations.defs.iter().enumerate() {
    let def = DefId::new(dense(index));
    let end = run_end(&attached, next, def);
    lowering.definition(declarations, def, declaration, &attached[next..end]);
    if lowering.builder.names_refused() {
      return lowering.values;
    }
    next = end;
  }
  let mut next = 0;
  for (index, declaration) in declarations.defs.iter().enumerate() {
    let def = DefId::new(dense(index));
    let end = run_end(&attached, next, def);
    lowering.occurrences(declarations, def, declaration, &attached[next..end]);
    if lowering.builder.names_refused() {
      return lowering.values;
    }
    next = end;
  }
  lowering.schema(declarations, sources.package_sources(ROOT));
  if !lowering.builder.names_refused() {
    lowering.lower_heads();
  }
  lowering.values
}

/// What lowering keeps while it writes: the builder and the reporter it writes into, the scopes it
/// resolves in, the values it reads, and what it reuses or gathers on the way.
struct Lowering<'l, 'x, 'p> {
  builder: &'l mut ModelBuilder,
  reporter: &'l mut Reporter,
  /// Every module's scope: what a path means where it is written.
  scopes: &'l Scopes<'x>,
  /// The analysis's limits: the bounds on a field's and a directive's arguments and on a written
  /// type's wrappers.
  limits: &'l Limits,
  /// The first source of a supplied package: every source below it is the built-in library's,
  /// whose shapes and literals no bound counts.
  supplied: u32,
  /// Every value read so far, each source's text, and what `Limits::max_values` has left.
  values: RawValues<'p>,
  /// The description being cooked: one buffer for every description.
  text: String,
  /// The fields of the definition being lowered, in id order, whose arguments follow every one of
  /// its direct members: one buffer for every definition.
  field_ids: Vec<MemberId>,
  /// How many of `field_ids` have had their arguments appended.
  next_field: usize,
  /// Each directive definition's arguments, by the directive and the argument's name, the first of
  /// each name kept: the key is what a written argument of an application is looked up by.
  arguments: BTreeMap<(DefId, Sym), MemberId>,
  /// Each directive its package says states a field's default, with the argument whose value the
  /// default is, once the first walk has read it: `None` for a directive that states none.
  stating: BTreeMap<DefId, Option<MemberId>>,
  /// The sources an item of a kind lowering does not know was reported in, each once.
  reported_unknown: BTreeSet<u32>,
  /// Where each definition's members start, by `DefId`, as the first walk appended them.
  firsts: Vec<Firsts>,
  /// The id of the next member the first walk appends.
  next_member: u32,
  /// The id of the next direct member of the definition the second walk is in.
  direct: u32,
  /// The id of the next argument of a field of the definition the second walk is in.
  argument: u32,
  /// The segments of the path being recorded: one buffer for every path.
  segments: Vec<Sym>,
  /// The arguments of the written types being lowered, gathered until each one's are all
  /// appended: one buffer for every written type.
  type_args: Vec<TypeExprId>,
  /// Every head read so far, whose rows [`lower_heads`](Self::lower_heads) appends.
  heads: Vec<Head>,
  /// Every type the heads write, each head's in pre-order, a head's after the one's before it: one
  /// row of the block each, in its order.
  head_types: Vec<HeadType>,
  /// The segments of those types' paths, each path's one run.
  head_segments: Vec<Sym>,
}

/// A head as it is read: [`RawHead`] before its occurrence is appended.
#[derive(Clone, Copy)]
struct Head {
  /// Its row of the heads' types.
  ty: u32,
  /// The source it is written in.
  source: u32,
  names: HeadName,
  owner: Option<HeadOwner>,
  /// The row of its path, for a name that is no type.
  path: Option<u32>,
  /// Whether it names a type parameter, itself or in a type nested in it.
  open: bool,
}

/// One type a head writes, itself or one nested in it.
#[derive(Clone, Copy)]
struct HeadType {
  kind: HeadTypeKind,
  non_null: bool,
  /// Where the whole type is written.
  span: SimpleSpan,
  /// One past the last type nested in it: its arguments, or its element, are the type after it, the
  /// type at that one's `after`, and so on up to its own.
  after: u32,
}

#[derive(Clone, Copy)]
enum HeadTypeKind {
  Path(HeadPath),
  List,
}

/// A path a head's type is, resolved.
#[derive(Clone, Copy)]
struct HeadPath {
  root: PathRoot,
  /// Its segments' run of the heads' segments.
  segments: Run,
  span: SimpleSpan,
  resolved: Resolved,
}

/// What the walk of the types one head nests has still to do.
enum PendingHead<'t, S> {
  /// Read a type argument, the root of a chain of lists of its own.
  Argument(&'t Type<S>),
  /// Read a list's element.
  Element(&'t Type<S>),
  /// Close the type at this row: every type nested in it is read.
  Leave(u32),
}

/// What an application is written on, as the heads in its arguments ask.
#[derive(Clone, Copy)]
enum AppliedOn {
  /// The definition itself.
  Definition,
  /// An output field, whose default an application may state.
  Field(StatedField),
  /// Another member, or the schema.
  Other,
}

/// An output field, as the applications on it are lowered: [`AppliedOn::Field`]'s payload.
#[derive(Clone, Copy)]
struct StatedField {
  field: MemberId,
  /// Where the default it writes itself is, `= …`, when it writes one.
  native: Option<Location>,
}

/// An application on a field that may state the field's default.
#[derive(Clone, Copy)]
struct Stated {
  field: StatedField,
  /// The directive's argument whose value the default is.
  argument: MemberId,
  /// The whole application.
  at: Location,
}

/// Where one definition's members start: its first direct member's id, and its first argument's,
/// which follows its last direct member.
#[derive(Clone, Copy)]
struct Firsts {
  direct: u32,
  argument: u32,
}

/// What declares the arguments a bound counts.
#[derive(Clone, Copy)]
enum Declared {
  /// A field, in its definition or in an extension of it: `Limits::max_field_arguments`.
  Field,
  /// A directive definition: `Limits::max_directive_arguments`.
  Directive,
}

/// Where the members being lowered are written: the definition they belong to, the contribution
/// that writes them, and the source it is written in.
#[derive(Clone, Copy)]
struct Writer {
  def: DefId,
  contribution: u32,
  source: u32,
  /// Whether the contribution is the definition the root package replaces a GraphQL built-in with,
  /// whose identity is the built-in's and has no type parameter.
  replaces: bool,
}

/// An extension that joins its target, as the definitions' walk takes it.
#[derive(Clone, Copy)]
struct Attached {
  /// The definition it extends.
  target: DefId,
  /// Where it is written.
  entry: Entry,
  /// Its target path.
  location: Location,
  /// The whole extension, from its `extend` to its last token.
  extent: Location,
}

/// What a walk of one contribution's item appends.
#[derive(Clone, Copy)]
enum Step {
  /// The definition's own type parameters, a directive definition's locations, and the item's
  /// direct members.
  Members,
  /// The arguments of the item's fields, which follow every contribution's direct members.
  Arguments,
}

/// What a schema item gives the schema: its applications and its root operations.
struct SchemaShape<'d, S> {
  directives: Option<&'d ConstDirectives<S>>,
  roots: &'d [RootOperationTypeDefinition<S>],
}

/// The root of one operation, as the schema's roots are read: the first one each operation is
/// given.
#[derive(Clone, Copy)]
enum Kept {
  /// Written: the root operation `index` of the schema's contribution `part`, its type written at
  /// `at`.
  Written(WrittenKept),
  /// Presumed, with no schema definition: the definition `def`, named at `at`.
  Presumed(PresumedKept),
}

/// A root operation a schema definition writes: [`Kept::Written`]'s payload.
#[derive(Clone, Copy)]
struct WrittenKept {
  /// The schema's contribution.
  part: usize,
  /// The root operation's index among its contribution's.
  index: usize,
  /// Where its type is written.
  at: Location,
}

/// A root operation presumed with no schema definition: [`Kept::Presumed`]'s payload.
#[derive(Clone, Copy)]
struct PresumedKept {
  /// The definition.
  def: DefId,
  /// Where it is named.
  at: Location,
}

impl Kept {
  /// Where the root's type is named.
  fn at(self) -> Location {
    match self {
      Self::Written(WrittenKept { at, .. }) | Self::Presumed(PresumedKept { at, .. }) => at,
    }
  }
}

/// What one walk of the second pass appends of each contribution, in the walk's order.
#[derive(Clone, Copy)]
enum Occurrences {
  /// The definition's type parameters' defaults, then its bounds; an extension's `where` clause is
  /// refused.
  Generics,
  /// The `implements` entries.
  Implements,
  /// A union's members.
  UnionMembers,
  /// An alias's aliased type.
  AliasedType,
  /// A constant's type and value.
  Constant,
  /// The applications.
  Applications,
  /// What each member holds, each direct member's and then its arguments'.
  Members,
  /// The definition's own default, a scalar's, an enum's or an interface's.
  Default,
}

/// One contribution as the second walk takes it.
#[derive(Clone, Copy)]
struct Part<'p> {
  /// The definition it belongs to.
  def: DefId,
  /// The item that writes it.
  item: Item,
  /// Its index among the definition's contributions.
  contribution: u32,
  /// Whether it is the definition the root package replaces a GraphQL built-in with.
  replaces: bool,
  /// Where its paths resolve.
  site: Site<'p>,
}

/// Where the paths of one contribution resolve.
#[derive(Clone, Copy)]
struct Site<'p> {
  /// The definition whose parameters a parameter in scope is.
  owner: Option<DefId>,
  /// The contribution's index among the owner's: 0 where there is none.
  contribution: u32,
  /// The application on the owner itself whose argument is being read, if one is.
  application: Option<ApplicationId>,
  /// The module it is written in.
  module: ModuleId,
  /// The source it is written in.
  source: SourceId,
  /// The generic parameters in scope, by spelling, each with its position.
  params: &'p [ParamName<'p>],
}

/// What the second walk reads of one item that writes a contribution: each part `None`, or
/// empty, where the item's kind has none.
struct Shape<'d, S> {
  /// A definition's name, with its type parameters and their defaults.
  name: Option<&'d DefinitionName<S>>,
  /// An extension's name, whose parameter names name its target's by position.
  extension: Option<&'d ExtensionName<S>>,
  /// Its `where` clause.
  clause: Option<&'d WhereClause<S>>,
  implements: Option<&'d ImplementInterfaces<S>>,
  /// A union's members.
  union_members: &'d [Type<S>],
  /// An alias's aliased type.
  aliased: Option<&'d Type<S>>,
  /// A constant definition.
  constant: Option<&'d ConstDefinition<S>>,
  /// Its applications.
  directives: Option<&'d ConstDirectives<S>>,
  /// An object's or an interface's fields.
  fields: &'d [FieldDefinition<S>],
  /// An input object's fields, or a directive definition's arguments.
  input_values: &'d [InputValueDefinition<S>],
  /// An enum's values.
  enum_values: &'d [EnumValueDefinition<S>],
  /// A scalar's, an enum's or an interface's own default.
  default: Option<&'d DefaultInputValue<S>>,
}

/// Context carried while lowering a value tree inside or outside a `const { … }` block.
#[derive(Clone, Copy, Default)]
struct LowerCtx {
  /// Whether this node was written inside a `const { … }` block.
  in_block: bool,
  /// Whether this node is directly the top-level value of a `const { … }` block.
  is_block: bool,
  /// Outer span override from enclosing `Block`, `Paren`, or a DC12 folded `-`.
  outer_span: Option<SimpleSpan>,
  /// Whether a prefix `-` inside a block was folded into this number literal (DC12).
  negated: bool,
}

/// One node in the precedence-resolved tree of a flat `Expression`, stored in a flat arena so
/// lowering walks it iteratively without recursion.
enum ExprNode<'v, S> {
  /// An operand of the flat expression.
  Operand {
    value: &'v ConstInputValue<S>,
    span: SimpleSpan,
    negated: bool,
  },
  /// A prefix operator application.
  Unary {
    op: UnaryOp,
    operator: SimpleSpan,
    operand: u32,
    span: SimpleSpan,
  },
  /// A binary operator application.
  Binary {
    op: BinaryOp,
    operator: SimpleSpan,
    left: u32,
    right: u32,
    span: SimpleSpan,
  },
}

impl<S> ExprNode<'_, S> {
  fn span(&self) -> SimpleSpan {
    match self {
      Self::Operand { span, .. } | Self::Unary { span, .. } | Self::Binary { span, .. } => *span,
    }
  }
}

/// What the walk of one written value has still to do.
enum Read<'v, S> {
  /// Read this value into the next node.
  Enter(&'v ConstInputValue<S>, LowerCtx),
  /// Emit this resolved expression node from the local arena.
  Expr(u32, LowerCtx),
  /// Close the node at this index: everything under it is read.
  Leave(u32),
}

/// What the walk of one written type has still to do.
enum Pending<'t, S> {
  /// Lower `ty`: the element of the list `list`, or, with no list, an argument of the occurrence
  /// whose arguments are being gathered.
  Type(PendingType<'t, S>),
  /// Give `occurrence` the arguments gathered from `from` on.
  Args(PendingArgs),
}

/// A written type to lower: [`Pending::Type`]'s payload.
struct PendingType<'t, S> {
  /// The type.
  ty: &'t Type<S>,
  /// The list it is the element of, or none for an argument of the occurrence being gathered.
  list: Option<TypeExprId>,
}

/// An occurrence to give its arguments: [`Pending::Args`]'s payload.
struct PendingArgs {
  /// The occurrence.
  occurrence: TypeExprId,
  /// The first argument gathered for it.
  from: usize,
}

/// A schema definition or extension, as the schema's contributions take it.
struct SchemaPart<'d> {
  /// Where it is.
  entry: Entry,
  /// Its index among the schema's contributions, once it is one.
  contribution: u32,
  /// Whether it is an extension: the schema's definitions come first.
  extension: bool,
  /// Its first keyword, `schema` or `extend`.
  location: Location,
  /// The whole item, a description included.
  extent: Location,
  /// A schema definition's description, as written, and where it is written.
  description: Option<(&'d [u8], Location)>,
}

impl Lowering<'_, '_, '_> {
  /// Every extension that joins its target, by target, then source id, then position. Each
  /// target is resolved where its extension is written, in the hand-over's order; an extension
  /// whose target names nothing, which name resolution reports, or names a definition of another
  /// kind, which is reported here, joins nothing.
  fn targets(&mut self, declarations: &Declarations<'_, '_>) -> Vec<Attached> {
    let mut attached: Vec<Attached> = Vec::with_capacity(declarations.extensions.len());
    for entry in &declarations.extensions {
      let joined = match declarations.items.get(entry.item.source.get() as usize) {
        Some(Some(Items::Text(items))) => self.target(declarations, items, *entry),
        // An extension is an item of a source the walk read.
        Some(None) | None => None,
      };
      if let Some(joined) = joined {
        attached.push(joined);
      }
    }
    // A source's items are flattened in source order, so an item's index is its position.
    attached.sort_unstable_by_key(|extension: &Attached| {
      (
        extension.target,
        extension.entry.item.source,
        extension.entry.item.index,
      )
    });
    attached
  }

  /// The extension `entry` addresses among `items`, the items of its source, as it joins its
  /// target; `None` when its target names nothing or names a definition of another kind.
  fn target<S: AsRef<[u8]>>(
    &mut self,
    declarations: &Declarations<'_, '_>,
    items: &[&TypeSystemItem<S>],
    entry: Entry,
  ) -> Option<Attached> {
    let &item = items.get(entry.item.index as usize)?;
    let source = entry.item.source;
    let (keyword, name) = match item {
      TypeSystemItem::Extension(extension) => match extension {
        TypeSystemExtension::Type(ty) => match ty {
          TypeExtension::Scalar(scalar) => (DefKind::Scalar, scalar.name()),
          TypeExtension::Object(object) => (DefKind::Object, object.name()),
          TypeExtension::Interface(interface) => (DefKind::Interface, interface.name()),
          TypeExtension::Union(union) => (DefKind::Union, union.name()),
          TypeExtension::Enum(enumeration) => (DefKind::Enum, enumeration.name()),
          TypeExtension::InputObject(input) => (DefKind::InputObject, input.name()),
        },
        TypeSystemExtension::Directive(directive) => (DefKind::Directive, directive.name()),
        // A schema extension is the schema's.
        TypeSystemExtension::Schema(_) => return None,
      },
      // An entry of the extensions is an extension.
      TypeSystemItem::Definition(_)
      | TypeSystemItem::Use(_)
      | TypeSystemItem::Mod(_)
      | TypeSystemItem::Const(_) => {
        return None;
      }
      // `TypeSystemItem` is `#[non_exhaustive]`: an item of a kind lowering does not know is
      // reported, and nothing of it is lowered.
      _ => {
        self.unknown(source.get(), *item.span());
        return None;
      }
    };
    let path = name.path();
    let wanted = if keyword == DefKind::Directive {
      Wanted::Directive
    } else {
      Wanted::Type
    };
    let request = Request {
      module: entry.module,
      source,
      wanted,
      position: Position::ExtensionTarget,
      params: &[],
    };
    let location = Location::new(source.get(), *path.span());
    let target = match self
      .scopes
      .resolve(&*self.builder, self.reporter, &request, path)
    {
      Resolved::Def(def) => def,
      // `NonZeroU32` and its kin spell an instantiation of `core`'s `NonZero`, and are no
      // definitions of their own: there is nothing to extend.
      Resolved::NonZero(NonZeroAlias { primitive, .. }) => {
        self.alias(declarations, keyword, path, primitive, location);
        return None;
      }
      // Name resolution has reported a target that names nothing. A type or a directive is
      // wanted, which no module is, and no parameter is in scope.
      Resolved::Module(_) | Resolved::Param(_) | Resolved::Unresolved => return None,
    };
    let found = declarations.defs.get(target.get() as usize)?.kind;
    if found == DefKind::Alias {
      // An extension of a type alias is kept as an empty contribution on the alias so the
      // `AliasMisuse` rule can refuse it once instantiation has expanded the alias.
      return Some(Attached {
        target,
        entry,
        location,
        extent: Location::new(source.get(), *item.span()),
      });
    }
    if found != keyword {
      let definition = self.builder.def_location(target);
      self.mismatch(keyword, found, path, location, definition);
      return None;
    }
    Some(Attached {
      target,
      entry,
      location,
      extent: Location::new(source.get(), *item.span()),
    })
  }

  /// Reports an extension whose keyword extends a definition of the kind `keyword`, while its
  /// target `path`, written at `at`, is an alias: a spelling of `core`'s `NonZero` of the
  /// primitive whose definition is `primitive`, which is no definition of its own. A name of one
  /// segment with no root keeps GraphQL's code for a target that names no definition.
  fn alias<S: AsRef<[u8]>>(
    &mut self,
    declarations: &Declarations<'_, '_>,
    keyword: DefKind,
    path: &Path<S>,
    primitive: DefId,
    at: Location,
  ) {
    let name: &[u8] = match path.segments().last() {
      Some(last) => last.source().as_ref(),
      None => &[],
    };
    // The primitives `core` materialises are the first definitions, each at its own index.
    let instance = match declarations.primitives.get(primitive.get() as usize) {
      Some(&(written, def)) if def == primitive => format!("NonZero<{}>", spelled(written)),
      _ => String::from("NonZero"),
    };
    let (code, title) = if path.root().is_relative() && path.segments().len() == 1 {
      (
        schema::UNDEFINED_EXTENSION_TARGET,
        "extension target is not defined",
      )
    } else {
      let kind = DiagnosticKind::UnresolvedPath;
      (kind.code(), kind.title())
    };
    self.reporter.report(
      Diagnostic::builder(code, at)
        .message(format!(
          "`extend {}` names `{}`, a spelling of `{}`, which is no definition of its own",
          keyword_of(keyword),
          Excerpt(name),
          Excerpt(instance.as_bytes())
        ))
        .primary_label(title)
        .help("an alias has nothing to extend: extend `NonZero` to reach every width.")
        .build(),
    );
  }

  /// Reports an extension whose keyword extends a definition of the kind `keyword`, while its
  /// target `path`, written at `at`, names a definition of the kind `found`, named at
  /// `definition`.
  fn mismatch<S: AsRef<[u8]>>(
    &mut self,
    keyword: DefKind,
    found: DefKind,
    path: &Path<S>,
    at: Location,
    definition: Location,
  ) {
    let name: &[u8] = match path.segments().last() {
      Some(last) => last.source().as_ref(),
      None => &[],
    };
    self.reporter.report(
      Diagnostic::builder(schema::EXTENSION_KIND_MISMATCH, at)
        .message(format!(
          "`extend {}` names `{}`, which is {}",
          keyword_of(keyword),
          Excerpt(name),
          noun_of(found)
        ))
        .primary_label("extension does not match the kind of the type it extends")
        .label(definition, "the definition it extends")
        .help("the `extend` keyword has to match the kind of the definition it extends.")
        .build(),
    );
  }

  /// The definition `def`, declared as `declaration`, which the extensions `attached` extend:
  /// its contributions, its own and then each extension's, and what each writes, every direct
  /// member before any field's arguments.
  fn definition(
    &mut self,
    declarations: &Declarations<'_, '_>,
    def: DefId,
    declaration: &Declaration,
    attached: &[Attached],
  ) {
    let own = self
      .builder
      .push_contribution(def, declaration.location, declaration.extent);
    self.field_ids.clear();
    self.next_field = 0;
    let direct = self.next_member;
    let replaces = replaces_built_in(&*self.builder, def, declaration);
    // A primitive `core` materialises writes nothing of its own: its extensions may.
    if let Some(item) = declaration.item {
      let at = Writer {
        def,
        contribution: own,
        source: item.source.get(),
        replaces,
      };
      self.walk(declarations, item, at, Step::Members);
      if self.builder.names_refused() {
        return;
      }
    }
    for extension in attached {
      let contribution = self
        .builder
        .push_extension(def, extension.location, extension.extent);
      if declaration.kind == DefKind::Alias {
        continue;
      }
      let at = Writer {
        def,
        contribution,
        source: extension.entry.item.source.get(),
        replaces: false,
      };
      self.walk(declarations, extension.entry.item, at, Step::Members);
      if self.builder.names_refused() {
        return;
      }
    }
    let argument = self.next_member;
    if let Some(item) = declaration.item {
      let at = Writer {
        def,
        contribution: own,
        source: item.source.get(),
        replaces,
      };
      self.walk(declarations, item, at, Step::Arguments);
      if self.builder.names_refused() {
        return;
      }
    }
    // Each extension is the contribution after the one before it.
    if declaration.kind != DefKind::Alias {
      for (contribution, extension) in (own.saturating_add(1)..).zip(attached) {
        let at = Writer {
          def,
          contribution,
          source: extension.entry.item.source.get(),
          replaces: false,
        };
        self.walk(declarations, extension.entry.item, at, Step::Arguments);
        if self.builder.names_refused() {
          return;
        }
      }
    }
    self.firsts.push(Firsts { direct, argument });
  }

  /// Walks `item`, which `at` writes, for `step`, as the parser that made its document read it.
  fn walk(&mut self, declarations: &Declarations<'_, '_>, item: Item, at: Writer, step: Step) {
    // A declaration's item is one of a source the walk read.
    if let Some(Some(Items::Text(items))) = declarations.items.get(item.source.get() as usize) {
      self.written(items, item.index, at, step);
    }
  }

  /// Walks the item at `index` of `items`, the items of the source `at` writes in, for `step`.
  fn written<S: AsRef<[u8]>>(
    &mut self,
    items: &[&TypeSystemItem<S>],
    index: u32,
    at: Writer,
    step: Step,
  ) {
    let Some(&item) = items.get(index as usize) else {
      return;
    };
    match item {
      TypeSystemItem::Definition(described) => match step {
        Step::Members => self.members(at, described),
        Step::Arguments => self.arguments(at, described),
      },
      TypeSystemItem::Extension(extension) => match step {
        Step::Members => self.extension_members(at, extension),
        Step::Arguments => self.extension_arguments(at, extension),
      },
      // A contribution is written by a definition or an extension, and by no other kind of item. A
      // constant, which the collect walk reported, is lowered not at all.
      TypeSystemItem::Use(_) | TypeSystemItem::Mod(_) | TypeSystemItem::Const(_) => {}
      // `TypeSystemItem` is `#[non_exhaustive]`: an item of a kind lowering does not know is
      // reported, and nothing of it is lowered.
      _ => self.unknown(at.source, *item.span()),
    }
  }

  /// What the definition `described`, which `at` writes, holds beyond its occurrences: its type
  /// parameters, a directive definition's locations and whether it is `repeatable`, and its direct
  /// members, in written order.
  fn members<S: AsRef<[u8]>>(&mut self, at: Writer, described: &DescribedTypeSystemDefinition<S>) {
    match described.node() {
      TypeSystemDefinition::Type(definition) => match definition {
        TypeDefinition::Scalar(scalar) => {
          self.type_params(at, scalar.name());
        }
        TypeDefinition::Object(object) => {
          self.type_params(at, object.name());
          if self.builder.names_refused() {
            return;
          }
          if let Some(fields) = object.fields_definition() {
            self.fields(at, fields.target().field_definitions());
          }
        }
        TypeDefinition::Interface(interface) => {
          self.type_params(at, interface.name());
          if self.builder.names_refused() {
            return;
          }
          if let Some(fields) = interface.fields_definition() {
            self.fields(at, fields.target().field_definitions());
          }
        }
        TypeDefinition::Union(union) => {
          self.type_params(at, union.name());
        }
        TypeDefinition::Enum(enumeration) => {
          self.type_params(at, enumeration.name());
          if self.builder.names_refused() {
            return;
          }
          if let Some(values) = enumeration.enum_values_definition() {
            self.enum_values(at, values.enum_value_definitions());
          }
        }
        TypeDefinition::InputObject(input) => {
          self.type_params(at, input.name());
          if self.builder.names_refused() {
            return;
          }
          if let Some(fields) = input.fields_definition() {
            self.input_values(
              at,
              MemberKind::InputField,
              fields.target().input_value_definitions(),
            );
          }
        }
        TypeDefinition::Alias(alias) => {
          self.type_params(at, alias.name());
        }
        // `TypeDefinition` is `#[non_exhaustive]`: a kind of definition lowering does not know is
        // reported, and nothing of it is lowered.
        _ => self.unknown(at.source, *described.span()),
      },
      TypeSystemDefinition::Directive(directive) => {
        self.type_params(at, directive.name());
        if self.builder.names_refused() {
          return;
        }
        for location in directive.locations().target().locations() {
          self
            .builder
            .push_directive_location(at.def, directive_location(location));
        }
        if directive.repeatable() {
          self.builder.set_repeatable(at.def);
        }
        if let Some(arguments) = directive.arguments_definition() {
          let values = arguments.input_value_definitions();
          self.past_arguments(
            Declared::Directive,
            directive.name().name(),
            values,
            at.source,
          );
          self.input_values(at, MemberKind::Argument, values);
        }
        if self.stating.contains_key(&at.def) {
          self.state_default(at.def, directive.repeatable());
        }
      }
      // A schema definition declares no definition.
      TypeSystemDefinition::Schema(_) => {}
    }
  }

  /// Marks `directive`, which its package says states a field's default, when it can: it has an
  /// argument `value`, the first of that name, takes no type parameter and is not `repeatable`. A
  /// field has one default, and no rule reports a second application of a repeatable directive.
  fn state_default(&mut self, directive: DefId, repeatable: bool) {
    if repeatable || self.builder.type_param_count(directive) > 0 {
      return;
    }
    let argument = self
      .builder
      .find(b"value")
      .and_then(|name: Sym| self.arguments.get(&(directive, name)).copied());
    if argument.is_some() {
      self.builder.set_states_default(directive);
      self.stating.insert(directive, argument);
    }
  }

  /// The direct members the extension `extension`, which `at` writes, adds, as written.
  fn extension_members<S: AsRef<[u8]>>(&mut self, at: Writer, extension: &TypeSystemExtension<S>) {
    // A directive extension adds applications alone, and a schema extension is the schema's.
    let TypeSystemExtension::Type(ty) = extension else {
      return;
    };
    match ty {
      TypeExtension::Object(object) => {
        if let Some(fields) = object.fields_definition() {
          self.fields(at, fields.target().field_definitions());
        }
      }
      TypeExtension::Interface(interface) => {
        if let Some(fields) = interface.fields_definition() {
          self.fields(at, fields.target().field_definitions());
        }
      }
      TypeExtension::Enum(enumeration) => {
        if let Some(values) = enumeration.enum_values_definition() {
          self.enum_values(at, values.enum_value_definitions());
        }
      }
      TypeExtension::InputObject(input) => {
        if let Some(fields) = input.fields_definition() {
          self.input_values(
            at,
            MemberKind::InputField,
            fields.target().input_value_definitions(),
          );
        }
      }
      TypeExtension::Scalar(_) | TypeExtension::Union(_) => {}
    }
  }

  /// The arguments of the fields the extension `extension`, which `at` writes, adds.
  fn extension_arguments<S: AsRef<[u8]>>(
    &mut self,
    at: Writer,
    extension: &TypeSystemExtension<S>,
  ) {
    let fields = match extension {
      TypeSystemExtension::Type(ty) => match ty {
        TypeExtension::Object(object) => object.fields_definition(),
        TypeExtension::Interface(interface) => interface.fields_definition(),
        TypeExtension::Scalar(_)
        | TypeExtension::Union(_)
        | TypeExtension::Enum(_)
        | TypeExtension::InputObject(_) => None,
      },
      TypeSystemExtension::Directive(_) | TypeSystemExtension::Schema(_) => None,
    };
    if let Some(fields) = fields {
      self.field_arguments(at, fields.target().field_definitions());
    }
  }

  /// The arguments of the fields of the definition `described`, which `at` writes.
  fn arguments<S: AsRef<[u8]>>(
    &mut self,
    at: Writer,
    described: &DescribedTypeSystemDefinition<S>,
  ) {
    let fields = match described.node() {
      TypeSystemDefinition::Type(definition) => match definition {
        TypeDefinition::Object(object) => object.fields_definition(),
        TypeDefinition::Interface(interface) => interface.fields_definition(),
        TypeDefinition::Scalar(_)
        | TypeDefinition::Union(_)
        | TypeDefinition::Enum(_)
        | TypeDefinition::InputObject(_)
        | TypeDefinition::Alias(_) => None,
        // `TypeDefinition` is `#[non_exhaustive]`: reported as its members were, once per file.
        _ => {
          self.unknown(at.source, *described.span());
          None
        }
      },
      TypeSystemDefinition::Directive(_) | TypeSystemDefinition::Schema(_) => None,
    };
    if let Some(fields) = fields {
      self.field_arguments(at, fields.target().field_definitions());
    }
  }

  /// The arguments of `fields`, which `at` writes, field by field and each field's as written:
  /// each field is the next of the ids its definition's direct members noted.
  fn field_arguments<S: AsRef<[u8]>>(&mut self, at: Writer, fields: &[FieldDefinition<S>]) {
    for field in fields {
      if self.builder.names_refused() {
        return;
      }
      let Some(&id) = self.field_ids.get(self.next_field) else {
        return;
      };
      self.next_field += 1;
      let Some(arguments) = field.arguments_definition() else {
        continue;
      };
      let values = arguments.input_value_definitions();
      self.past_arguments(Declared::Field, field.name(), values, at.source);
      for argument in values {
        let name = argument.name();
        let Some(sym) = self.intern(name) else {
          return;
        };
        let member = self.builder.push_argument(
          id,
          sym,
          Location::new(at.source, *name.as_span()),
          Location::new(at.source, *argument.span()),
        );
        self.next_member = member.get().saturating_add(1);
        self.describe(member, at.source, argument.description());
      }
    }
  }

  /// The type parameters `name` declares, which `at` writes, in written order. A definition that
  /// replaces a GraphQL built-in declares none: a list it writes is reported, and none of it is a
  /// row.
  fn type_params<S: AsRef<[u8]>>(&mut self, at: Writer, name: &DefinitionName<S>) {
    let Some(generics) = name.generics() else {
      return;
    };
    if at.replaces {
      self.replaced_generics(Location::new(at.source, *generics.span()), at.def, name);
      return;
    }
    for parameter in generics.params() {
      let written = parameter.name();
      let Some(sym) = self.intern(written) else {
        return;
      };
      self
        .builder
        .push_type_param(at.def, sym, Location::new(at.source, *written.as_span()));
    }
  }

  /// The fields `fields`, which `at` writes, as direct members, each id noted for its arguments.
  fn fields<S: AsRef<[u8]>>(&mut self, at: Writer, fields: &[FieldDefinition<S>]) {
    for field in fields {
      let Some(id) = self.member(
        at,
        MemberKind::Field,
        field.name(),
        *field.span(),
        field.description(),
      ) else {
        return;
      };
      self.field_ids.push(id);
    }
  }

  /// The enum values `values`, which `at` writes, as direct members.
  fn enum_values<S: AsRef<[u8]>>(&mut self, at: Writer, values: &[EnumValueDefinition<S>]) {
    for value in values {
      if self
        .member(
          at,
          MemberKind::EnumValue,
          value.value(),
          *value.span(),
          value.description(),
        )
        .is_none()
      {
        return;
      }
    }
  }

  /// The input values `values`, which `at` writes, as direct members of `kind`: an input object's
  /// fields, or a directive definition's arguments.
  fn input_values<S: AsRef<[u8]>>(
    &mut self,
    at: Writer,
    kind: MemberKind,
    values: &[InputValueDefinition<S>],
  ) {
    for value in values {
      if self
        .member(at, kind, value.name(), *value.span(), value.description())
        .is_none()
      {
        return;
      }
    }
  }

  /// Appends a direct member of `kind`, which `at` writes, named `name`, spanning `extent`, with
  /// its description. A directive definition's argument is also kept by its directive and its
  /// name, the first of each name.
  fn member<S: AsRef<[u8]>>(
    &mut self,
    at: Writer,
    kind: MemberKind,
    name: &Name<S>,
    extent: SimpleSpan,
    description: Option<&StringValue<S>>,
  ) -> Option<MemberId> {
    let sym = self.intern(name)?;
    let member = self.builder.push_member(
      at.def,
      at.contribution,
      kind,
      sym,
      Location::new(at.source, *name.as_span()),
      Location::new(at.source, extent),
    );
    self.next_member = member.get().saturating_add(1);
    if kind == MemberKind::Argument {
      self.arguments.entry((at.def, sym)).or_insert(member);
    }
    self.describe(member, at.source, description);
    Some(member)
  }

  /// Gives `member` its description, written in the source `source`, cooked: none when none is
  /// written, and an empty one when an empty one is.
  fn describe<S: AsRef<[u8]>>(
    &mut self,
    member: MemberId,
    source: u32,
    description: Option<&StringValue<S>>,
  ) {
    let Some(written) = description else {
      return;
    };
    self.text.clear();
    // A description the lexer read always decodes; one that did not is left absent.
    if decode_string_value_to_string(written.source().as_ref(), &mut self.text).is_ok() {
      self.builder.set_member_description(
        member,
        self.text.as_str(),
        Location::new(source, *written.span()),
      );
    }
  }

  /// The symbol of `name`'s spelling, each sequence of it that is not UTF-8 replaced by U+FFFD, or
  /// `None` once the name arena has refused.
  fn intern<S: AsRef<[u8]>>(&mut self, name: &Name<S>) -> Option<Sym> {
    self
      .builder
      .intern(&String::from_utf8_lossy(name.source().as_ref()))
  }

  /// Reports an item, or a part of one, of a kind lowering does not know, written in the source
  /// `source` at `span`: once per source.
  fn unknown(&mut self, source: u32, span: SimpleSpan) {
    if self.reported_unknown.insert(source) {
      unknown_item(self.reporter, Location::new(source, span));
    }
  }

  /// The occurrences of the definition `def`, declared as `declaration` and extended by
  /// `attached`, in the walk's order: its parameters' defaults and its bounds; its `implements`
  /// entries, then its union members, then its applications, each over every contribution in
  /// turn; then what its members hold.
  fn occurrences(
    &mut self,
    declarations: &Declarations<'_, '_>,
    def: DefId,
    declaration: &Declaration,
    attached: &[Attached],
  ) {
    if let Some(firsts) = self.firsts.get(def.get() as usize).copied() {
      self.direct = firsts.direct;
      self.argument = firsts.argument;
    }
    // Each contribution an item writes: the item, the module it is written in, and its index
    // among the definition's contributions, the definition's own being the first.
    let mut written: Vec<(Item, ModuleId, u32)> = Vec::with_capacity(attached.len() + 1);
    if let Some(item) = declaration.item {
      written.push((item, declaration.module, 0));
    }
    if declaration.kind != DefKind::Alias {
      for (contribution, extension) in (1..).zip(attached) {
        written.push((extension.entry.item, extension.entry.module, contribution));
      }
    }
    // The parameters in scope in each contribution: every one's names gathered first, and then
    // one table built for each, which every path the contribution writes is resolved with.
    let mut names: Vec<&[u8]> = Vec::new();
    let mut runs: Vec<(usize, usize)> = Vec::with_capacity(written.len());
    for &(item, _, _) in &written {
      let from = names.len();
      self.param_names(declarations, item, &mut names);
      runs.push((from, names.len()));
    }
    let mut tables: Vec<Vec<ParamName<'_>>> = Vec::with_capacity(runs.len());
    for &(from, to) in &runs {
      tables.push(resolve::params(names.get(from..to).unwrap_or_default()));
    }
    let replaces = replaces_built_in(&*self.builder, def, declaration);
    let steps: &[Occurrences] = if declaration.kind == DefKind::Alias {
      &[Occurrences::Generics, Occurrences::AliasedType]
    } else {
      &[
        Occurrences::Generics,
        Occurrences::Implements,
        Occurrences::UnionMembers,
        Occurrences::Constant,
        Occurrences::Applications,
        Occurrences::Members,
        Occurrences::Default,
      ]
    };
    for &step in steps {
      if matches!(step, Occurrences::Constant) && declaration.kind != DefKind::Constant {
        continue;
      }
      for (&(item, module, contribution), table) in written.iter().zip(&tables) {
        let part = Part {
          def,
          item,
          contribution,
          // The definition's own contribution is the first; the rest are extensions.
          replaces: replaces && contribution == 0,
          site: Site {
            owner: Some(def),
            contribution,
            application: None,
            module,
            source: item.source,
            params: table.as_slice(),
          },
        };
        self.visit(declarations, part, step);
        if self.builder.names_refused() {
          return;
        }
      }
    }
  }

  /// Adds the spellings of the generic parameters `item` writes to `names`, in written order: a
  /// definition's own, or the names an extension gives its target's.
  fn param_names<'d>(
    &mut self,
    declarations: &'d Declarations<'_, '_>,
    item: Item,
    names: &mut Vec<&'d [u8]>,
  ) {
    // A contribution's item is one of a source the walk read.
    if let Some(Some(Items::Text(items))) = declarations.items.get(item.source.get() as usize) {
      self.names_in(items, item, names);
    }
  }

  /// Adds the spellings of the generic parameters the item `item` addresses among `items`, the
  /// items of its source, writes to `names`.
  fn names_in<'d, S: AsRef<[u8]>>(
    &mut self,
    items: &[&'d TypeSystemItem<S>],
    item: Item,
    names: &mut Vec<&'d [u8]>,
  ) {
    let Some(&written) = items.get(item.index as usize) else {
      return;
    };
    let Some(shape) = self.shape(written, item.source.get()) else {
      return;
    };
    if let Some(name) = shape.name
      && let Some(generics) = name.generics()
    {
      for parameter in generics.params() {
        names.push(parameter.name().source().as_ref());
      }
    }
    if let Some(name) = shape.extension
      && let Some(generics) = name.generics()
    {
      for parameter in generics.params() {
        names.push(parameter.name().source().as_ref());
      }
    }
  }

  /// Walks the item `part` addresses for `step`, as the parser that made its document read it.
  fn visit(&mut self, declarations: &Declarations<'_, '_>, part: Part<'_>, step: Occurrences) {
    // A contribution's item is one of a source the walk read.
    if let Some(Some(Items::Text(items))) = declarations.items.get(part.item.source.get() as usize)
    {
      self.occurrences_in(items, part, step);
    }
  }

  /// Appends, for `step`, the occurrences the item `part` addresses among `items`, the items of
  /// its source, writes.
  fn occurrences_in<S: AsRef<[u8]>>(
    &mut self,
    items: &[&TypeSystemItem<S>],
    part: Part<'_>,
    step: Occurrences,
  ) {
    let Some(&item) = items.get(part.item.index as usize) else {
      return;
    };
    let Some(shape) = self.shape(item, part.site.source.get()) else {
      return;
    };
    match step {
      Occurrences::Generics => self.generics(part, &shape),
      Occurrences::Implements => {
        if let Some(implements) = shape.implements {
          for interface in implements.interfaces() {
            let Some(entry) = self.type_path(part.site, interface, Position::Implements) else {
              return;
            };
            self
              .builder
              .push_implements(part.def, part.contribution, entry);
            if self.builder.names_refused() {
              return;
            }
          }
        }
      }
      Occurrences::UnionMembers => {
        for member in shape.union_members {
          let entry = match member {
            Type::Path(path) if !path.required() => self.path_with_arguments(
              part.site,
              *path.span(),
              path.path(),
              path.type_generics().map(|generics| generics.params()),
              Position::UnionMember,
            ),
            _ => self.ty(part.site, member, Position::UnionMember),
          };
          let Some(entry) = entry else {
            return;
          };
          self
            .builder
            .push_union_member(part.def, part.contribution, entry);
          if self.builder.names_refused() {
            return;
          }
        }
      }
      Occurrences::AliasedType => {
        if let Some(aliased) = shape.aliased {
          let Some(ty) = self.ty(part.site, aliased, Position::Type) else {
            return;
          };
          self.builder.set_aliased(part.def, ty);
        }
      }
      Occurrences::Constant => {
        if let Some(constant) = shape.constant {
          let Some(ty) = self.ty(part.site, constant.ty(), Position::Type) else {
            return;
          };
          self.builder.set_constant_ty(part.def, ty);
          if self.builder.names_refused() {
            return;
          }
          let Some(tree) = self.value(part.site, constant.value().value(), false) else {
            return;
          };
          self.values.constants.push((part.def, tree));
        }
      }
      Occurrences::Applications => {
        if let Some(directives) = shape.directives {
          for directive in directives.directives() {
            let Some(application) = self.application(part.site, directive, AppliedOn::Definition)
            else {
              return;
            };
            self
              .builder
              .push_def_application(part.def, part.contribution, application);
            if self.builder.names_refused() {
              return;
            }
          }
        }
      }
      Occurrences::Members => self.member_occurrences(part.site, &shape),
      Occurrences::Default => {
        if let Some(default) = shape.default
          && let Some(tree) = self.value(part.site, default.value(), true)
        {
          self.values.def_defaults.insert(part.def, tree);
        }
      }
    }
  }

  /// What the second walk reads of `item`, written in the source `source`: `None` for an item
  /// that writes no definition's contribution, and for one of a kind lowering does not know,
  /// which is reported.
  fn shape<'d, S: AsRef<[u8]>>(
    &mut self,
    item: &'d TypeSystemItem<S>,
    source: u32,
  ) -> Option<Shape<'d, S>> {
    match item {
      TypeSystemItem::Definition(described) => match described.node() {
        TypeSystemDefinition::Type(definition) => match definition {
          TypeDefinition::Scalar(scalar) => {
            let mut shape = shape_of(
              Some(scalar.name()),
              None,
              scalar.implements(),
              scalar.directives(),
            );
            shape.clause = scalar.where_clause();
            shape.default = scalar.default_value();
            Some(shape)
          }
          TypeDefinition::Object(object) => {
            let mut shape = shape_of(
              Some(object.name()),
              None,
              object.implements(),
              object.directives(),
            );
            if let Some(fields) = object.fields_definition() {
              shape.clause = fields.where_clause();
              shape.fields = fields.target().field_definitions();
            }
            Some(shape)
          }
          TypeDefinition::Interface(interface) => {
            let mut shape = shape_of(
              Some(interface.name()),
              None,
              interface.implements(),
              interface.directives(),
            );
            shape.default = interface.default_value();
            if let Some(fields) = interface.fields_definition() {
              shape.clause = fields.where_clause();
              shape.fields = fields.target().field_definitions();
            }
            Some(shape)
          }
          TypeDefinition::Union(union) => {
            let mut shape = shape_of(
              Some(union.name()),
              None,
              union.implements(),
              union.directives(),
            );
            if let Some(members) = union.member_types() {
              shape.clause = members.where_clause();
              shape.union_members = members.target().members();
            }
            shape.default = union.default_value();
            Some(shape)
          }
          TypeDefinition::Enum(enumeration) => {
            let mut shape = shape_of(
              Some(enumeration.name()),
              None,
              enumeration.implements(),
              enumeration.directives(),
            );
            shape.default = enumeration.default_value();
            if let Some(values) = enumeration.enum_values_definition() {
              shape.enum_values = values.enum_value_definitions();
            }
            Some(shape)
          }
          TypeDefinition::InputObject(input) => {
            let mut shape = shape_of(
              Some(input.name()),
              None,
              input.implements(),
              input.directives(),
            );
            if let Some(fields) = input.fields_definition() {
              shape.clause = fields.where_clause();
              shape.input_values = fields.target().input_value_definitions();
            }
            Some(shape)
          }
          TypeDefinition::Alias(alias) => {
            let mut shape = shape_of(Some(alias.name()), None, None, None);
            shape.clause = alias.where_clause();
            shape.aliased = Some(alias.ty());
            Some(shape)
          }
          // `TypeDefinition` is `#[non_exhaustive]`: a kind of definition lowering does not know is
          // reported, and nothing of it is lowered.
          _ => {
            self.unknown(source, *described.span());
            None
          }
        },
        TypeSystemDefinition::Directive(directive) => {
          let mut shape = shape_of(Some(directive.name()), None, None, directive.directives());
          shape.clause = directive.locations().where_clause();
          if let Some(arguments) = directive.arguments_definition() {
            shape.input_values = arguments.input_value_definitions();
          }
          Some(shape)
        }
        // A schema definition is the schema's.
        TypeSystemDefinition::Schema(_) => None,
      },
      TypeSystemItem::Extension(extension) => match extension {
        TypeSystemExtension::Type(ty) => match ty {
          TypeExtension::Scalar(scalar) => Some(shape_of(
            None,
            Some(scalar.name()),
            scalar.implements(),
            scalar.directives(),
          )),
          TypeExtension::Object(object) => {
            let mut shape = shape_of(
              None,
              Some(object.name()),
              object.implements(),
              object.directives(),
            );
            if let Some(fields) = object.fields_definition() {
              shape.clause = fields.where_clause();
              shape.fields = fields.target().field_definitions();
            }
            Some(shape)
          }
          TypeExtension::Interface(interface) => {
            let mut shape = shape_of(
              None,
              Some(interface.name()),
              interface.implements(),
              interface.directives(),
            );
            if let Some(fields) = interface.fields_definition() {
              shape.clause = fields.where_clause();
              shape.fields = fields.target().field_definitions();
            }
            Some(shape)
          }
          TypeExtension::Union(union) => {
            let mut shape = shape_of(
              None,
              Some(union.name()),
              union.implements(),
              union.directives(),
            );
            if let Some(members) = union.member_types() {
              shape.clause = members.where_clause();
              shape.union_members = members.target().members();
            }
            Some(shape)
          }
          TypeExtension::Enum(enumeration) => {
            let mut shape = shape_of(
              None,
              Some(enumeration.name()),
              enumeration.implements(),
              enumeration.directives(),
            );
            if let Some(values) = enumeration.enum_values_definition() {
              shape.enum_values = values.enum_value_definitions();
            }
            Some(shape)
          }
          TypeExtension::InputObject(input) => {
            let mut shape = shape_of(
              None,
              Some(input.name()),
              input.implements(),
              input.directives(),
            );
            if let Some(fields) = input.fields_definition() {
              shape.clause = fields.where_clause();
              shape.input_values = fields.target().input_value_definitions();
            }
            Some(shape)
          }
        },
        // A directive extension's applications are required.
        TypeSystemExtension::Directive(directive) => Some(shape_of(
          None,
          Some(directive.name()),
          None,
          Some(directive.directives()),
        )),
        // A schema extension is the schema's.
        TypeSystemExtension::Schema(_) => None,
      },
      TypeSystemItem::Const(constant) => {
        let mut shape = shape_of(None, None, None, None);
        shape.constant = Some(constant);
        Some(shape)
      }
      TypeSystemItem::Use(_) | TypeSystemItem::Mod(_) => None,
      // `TypeSystemItem` is `#[non_exhaustive]`: an item of a kind lowering does not know is
      // reported, and nothing of it is lowered.
      _ => {
        self.unknown(source, *item.span());
        None
      }
    }
  }

  /// The contribution `part`'s generics, read as `shape`: for the definition's own, each type
  /// parameter's default, then each bound, predicate by predicate and bound by bound as written.
  /// An extension's parameter list names its target's parameters by position, one name each, and
  /// another count is refused; its names are kept with the extension, for the rule that judges
  /// them distinct. Its `where` clause is refused too: the model's bounds are the definition's. A
  /// definition that replaces a GraphQL built-in has none of its list lowered.
  fn generics<S: AsRef<[u8]>>(&mut self, part: Part<'_>, shape: &Shape<'_, S>) {
    let source = part.site.source.get();
    if let Some(extension) = shape.extension {
      // An extension that writes no list names none of its target's parameters, and is legal
      // whatever their count.
      if let Some(list) = extension.generics() {
        let written = dense(list.params().len());
        let count = self.builder.type_param_count(part.def);
        if written != count {
          self.extension_arity(
            part.def,
            Location::new(source, *list.span()),
            written,
            count,
          );
        }
        // The names the list gives, kept for the rule that judges them distinct.
        let mut names: Vec<(Sym, Location)> = Vec::with_capacity(list.params().len());
        for parameter in list.params() {
          let name = parameter.name();
          let Some(sym) = self.intern(name) else {
            return;
          };
          names.push((sym, Location::new(source, *name.as_span())));
        }
        self
          .builder
          .set_extension_params(part.def, part.contribution, &names);
      }
      if let Some(clause) = shape.clause {
        self.invalid_bound(
          Location::new(source, *clause.span()),
          "a `where` clause on an extension bounds nothing: a definition's bounds are written on \
           the definition",
          "move the bounds to the definition's own `where` clause",
        );
      }
      return;
    }
    // The first walk reported the list, and made no parameter row a default or a bound could name.
    if part.replaces
      && shape
        .name
        .is_some_and(|name: &DefinitionName<S>| name.generics().is_some())
    {
      return;
    }
    if let Some(name) = shape.name
      && let Some(generics) = name.generics()
    {
      for (index, parameter) in generics.params().iter().enumerate() {
        if let Some(default) = parameter.default() {
          let Some(ty) = self.ty(part.site, default, Position::Type) else {
            return;
          };
          self
            .builder
            .set_type_param_default(part.def, dense(index), ty);
          if self.builder.names_refused() {
            return;
          }
        }
      }
    }
    let Some(clause) = shape.clause else {
      return;
    };
    for predicate in clause.predicates() {
      let bounded = predicate.bounded_type();
      let request = Request {
        module: part.site.module,
        source: part.site.source,
        wanted: Wanted::Type,
        position: Position::Type,
        params: part.site.params,
      };
      let parameter =
        match self
          .scopes
          .resolve(&*self.builder, self.reporter, &request, bounded.path())
        {
          Resolved::Param(index) if bounded.type_generics().is_none() => index,
          // Name resolution has reported a left side that names nothing.
          Resolved::Unresolved => continue,
          Resolved::Def(_) | Resolved::NonZero(_) | Resolved::Module(_) | Resolved::Param(_) => {
            self.invalid_bound(
              Location::new(source, *bounded.span()),
              "a bound's left side is one of its definition's own type parameters, written with no \
             type argument",
              "bound a type parameter of this definition, as `where T: Interface` does",
            );
            continue;
          }
        };
      let location = Location::new(source, *predicate.span());
      for bound in predicate.bounds() {
        let Some(interface) = self.type_path(part.site, bound, Position::Type) else {
          return;
        };
        self
          .builder
          .push_bound(part.def, parameter, interface, location);
        if self.builder.names_refused() {
          return;
        }
        self.bound_interface(interface);
      }
    }
  }

  /// What the members `shape` writes hold, where `site` says, in `MemberId` order: each direct
  /// member's type, default and applications, and right after a field's, each of its arguments'.
  fn member_occurrences<S: AsRef<[u8]>>(&mut self, site: Site<'_>, shape: &Shape<'_, S>) {
    for field in shape.fields {
      if self.builder.names_refused() {
        return;
      }
      let member = self.next_direct();
      let Some(ty) = self.ty(site, field.ty(), Position::Type) else {
        return;
      };
      self.builder.set_member_type(member, ty);
      if self.builder.names_refused() {
        return;
      }
      let mut native = None;
      if let Some(default) = field.default_value() {
        let Some(tree) = self.value(site, default.value(), true) else {
          return;
        };
        self.field_default(member, tree);
        native = Some(Location::new(site.source.get(), *default.value().as_span()));
      }
      let on = AppliedOn::Field(StatedField {
        field: member,
        native,
      });
      self.member_applications(site, member, on, field.directives());
      if self.builder.names_refused() {
        return;
      }
      if let Some(arguments) = field.arguments_definition() {
        for argument in arguments.input_value_definitions() {
          if self.builder.names_refused() {
            return;
          }
          let member = self.next_argument();
          self.input_value(site, member, argument);
        }
      }
    }
    for value in shape.input_values {
      if self.builder.names_refused() {
        return;
      }
      let member = self.next_direct();
      self.input_value(site, member, value);
    }
    for value in shape.enum_values {
      if self.builder.names_refused() {
        return;
      }
      let member = self.next_direct();
      self.member_applications(site, member, AppliedOn::Other, value.directives());
    }
  }

  /// Gives `member`, an output field, the default whose tree is `tree`: one that leans on types'
  /// defaults, as [`RawTree::leans`] says of it.
  fn field_default(&mut self, member: MemberId, tree: u32) {
    debug_assert!(
      self
        .values
        .trees
        .get(tree as usize)
        .is_some_and(|tree: &RawTree| tree.leans),
      "an output field's default leans on types' defaults"
    );
    self.values.defaults.insert(member, tree);
  }

  /// What `member`, the input value `value` writes where `site` says, holds: its type, its default
  /// and its applications.
  fn input_value<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    member: MemberId,
    value: &InputValueDefinition<S>,
  ) {
    let Some(ty) = self.ty(site, value.ty(), Position::Type) else {
      return;
    };
    self.builder.set_member_type(member, ty);
    if self.builder.names_refused() {
      return;
    }
    if let Some(default) = value.default_value() {
      let Some(tree) = self.value(site, default.value(), false) else {
        return;
      };
      self.values.defaults.insert(member, tree);
    }
    self.member_applications(site, member, AppliedOn::Other, value.directives());
  }

  /// The applications `directives` of `member`, which is what `on` says, written where `site` says.
  fn member_applications<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    member: MemberId,
    on: AppliedOn,
    directives: Option<&ConstDirectives<S>>,
  ) {
    let Some(directives) = directives else {
      return;
    };
    for directive in directives.directives() {
      let Some(application) = self.application(site, directive, on) else {
        return;
      };
      self.builder.push_member_application(member, application);
      if self.builder.names_refused() {
        return;
      }
    }
  }

  /// Lowers the application `directive`, written on `on` where `site` says: itself, and, once its
  /// directive resolves, its type arguments, then its arguments. One whose directive names nothing
  /// keeps its path, and nothing written inside it is lowered. Answers its id, or `None` when the
  /// name arena refused the directive's own path before the application was pushed.
  fn application<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    directive: &ConstDirective<S>,
    on: AppliedOn,
  ) -> Option<ApplicationId> {
    let source = site.source.get();
    let name = directive.name();
    let path = name.path();
    // A root of a kind lowering does not know is recorded as none: name resolution reports it,
    // as `unknown-item`, and leaves the application unresolved.
    let root = self.written_path(path);
    if self.builder.names_refused() {
      return None;
    }
    let root = root.unwrap_or(PathRoot::Relative);
    let application = self.builder.push_application(
      Location::new(source, *directive.span()),
      root,
      &self.segments,
      Location::new(source, *path.span()),
    );
    let request = Request {
      module: site.module,
      source: site.source,
      wanted: Wanted::Directive,
      position: Position::Directive,
      params: site.params,
    };
    let def = match self
      .scopes
      .resolve(&*self.builder, self.reporter, &request, path)
    {
      Resolved::Def(def) => def,
      // Name resolution has reported a path that names nothing; a directive is wanted, which no
      // type, module or parameter is.
      Resolved::NonZero(_) | Resolved::Module(_) | Resolved::Param(_) | Resolved::Unresolved => {
        return Some(application);
      }
    };
    self.builder.resolve_application(application, def);
    if let Some(generics) = name.type_generics() {
      let from = self.type_args.len();
      for argument in generics.params() {
        if self.builder.names_refused() {
          break;
        }
        let Some(argument) = self.ty(site, argument, Position::Type) else {
          break;
        };
        self.type_args.push(argument);
      }
      self
        .builder
        .set_application_type_args(application, self.type_args.get(from..).unwrap_or_default());
      self.type_args.truncate(from);
    }
    if !self.builder.names_refused()
      && let Some(arguments) = directive.arguments()
    {
      let site = Site {
        application: match on {
          AppliedOn::Definition => Some(application),
          AppliedOn::Field(_) | AppliedOn::Other => None,
        },
        ..site
      };
      // The argument whose value is the default of the field it stands on.
      let stated = match on {
        AppliedOn::Field(field) => {
          self
            .stating
            .get(&def)
            .copied()
            .flatten()
            .map(|argument: MemberId| Stated {
              field,
              argument,
              at: Location::new(source, *directive.span()),
            })
        }
        AppliedOn::Definition | AppliedOn::Other => None,
      };
      self.application_arguments(site, application, def, path, arguments.arguments(), stated);
    }
    Some(application)
  }

  /// The arguments `written`, where `site` says, of `application`, whose directive is
  /// `directive`, named by `path`: each one the directive declares, found by its name, is kept, in
  /// the order of the directive's arguments, and its value read in that order; each one it does
  /// not declare is reported and dropped. One written twice is kept twice, in written order.
  ///
  /// The first value of the argument that `stated` names, on a field, is the field's default, and is
  /// read as one: the argument quotes it.
  fn application_arguments<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    application: ApplicationId,
    directive: DefId,
    path: &Path<S>,
    written: &[ConstArgument<S>],
    mut stated: Option<Stated>,
  ) {
    let source = site.source.get();
    let mut kept: Vec<(MemberId, Location, &ConstInputValue<S>)> =
      Vec::with_capacity(written.len());
    for argument in written {
      let name = argument.name();
      let at = Location::new(source, *name.as_span());
      // An argument's name is interned as a member's is, so a name never interned is no
      // argument's.
      let spelled = String::from_utf8_lossy(name.source().as_ref());
      let declared = self
        .builder
        .find(spelled.as_bytes())
        .and_then(|sym: Sym| self.arguments.get(&(directive, sym)).copied());
      match declared {
        Some(member) => kept.push((member, at, argument.value())),
        None => self.unknown_argument(directive, path, spelled.as_bytes(), at),
      }
    }
    // A stable sort: two of one name keep their written order.
    kept.sort_by_key(|&(member, _, _): &(MemberId, Location, &ConstInputValue<S>)| member);
    for (member, at, value) in kept {
      let given = match stated.take_if(|stated: &mut Stated| stated.argument == member) {
        Some(stated) => self.stated_default(site, stated, value).map(Given::Quoted),
        None => self.value(site, value, false).map(Given::Read),
      };
      let Some(given) = given else {
        return;
      };
      self.values.arguments.push(RawArgument {
        application,
        argument: member,
        name: at,
        given,
      });
    }
  }

  /// Reads `value`, which the application `stated` gives where `site` says, as the default of its
  /// field, when the field has none yet: its tree. The default that the field writes itself stands,
  /// and the application is reported; so does an earlier application's, and the rule on a directive
  /// applied twice reports the later one. Either way nothing reads the tree but the argument that
  /// quotes it.
  fn stated_default<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    stated: Stated,
    value: &ConstInputValue<S>,
  ) -> Option<u32> {
    let StatedField { field, native } = stated.field;
    let first = !self.values.defaults.contains_key(&field);
    let tree = self.value(site, value, first)?;
    if first {
      self.field_default(field, tree);
    } else if let Some(native) = native {
      let kind = DiagnosticKind::DuplicateDefault;
      self.reporter.report(
        Diagnostic::builder(kind.code(), stated.at)
          .severity(kind.severity())
          .message("this field states its default twice")
          .primary_label(kind.title())
          .label(native, "its default")
          .help("write the default once, after `=` or in the directive")
          .build(),
      );
    }
    Some(tree)
  }

  /// Reports the argument `written`, written at `at`, of an application of `directive`, named by
  /// `path`, which declares no argument of that name: with the nearest name it does declare in the
  /// help, when one is within reach and the analysis's budget for near misses lasts.
  fn unknown_argument<S: AsRef<[u8]>>(
    &mut self,
    directive: DefId,
    path: &Path<S>,
    written: &[u8],
    at: Location,
  ) {
    let builder: &ModelBuilder = &*self.builder;
    let first = (directive, Sym::new(0));
    let last = (directive, Sym::new(u32::MAX));
    let mut candidates = self
      .arguments
      .range(first..=last)
      .map(|(&(_, sym), _): (&(DefId, Sym), &MemberId)| builder.spelling(sym));
    let near: Option<String> = self
      .scopes
      .nearest(written, &mut candidates)
      .map(|spelled: &[u8]| format!("did you mean `{}`?", Excerpt(spelled)));
    let shown: &[u8] = match path.segments().last() {
      Some(last) => last.source().as_ref(),
      None => &[],
    };
    let mut report = Diagnostic::builder(schema::UNDEFINED_DIRECTIVE_ARGUMENT, at)
      .message(format!(
        "the directive `@{}` declares no argument named `{}`",
        Excerpt(shown),
        Excerpt(written)
      ))
      .primary_label("undefined directive argument");
    if let Some(near) = near {
      report = report.help(near);
    }
    self.reporter.report(report.build());
  }

  /// Reads the written value `value`, written where `site` says, into a tree: one node for each
  /// literal it writes, in pre-order, each with its syntactic kind and where it is written, a
  /// number with its radix, a boolean with its value, and a path with its root, as the model
  /// records it and as the resolver reads it, its segments, interned, each with where it is
  /// written, and the generic parameter in scope its first segment names when it has no root.
  /// Walked with an explicit stack. Nothing in it is resolved but the types its heads write, each
  /// kept for [`lower_heads`](Self::lower_heads). Answers the tree.
  ///
  /// A supplied package's value is charged its literals first, all of them, as [`literals`] counts
  /// them: one whose literals are more than `Limits::max_values` has left is refused whole, as
  /// [`refused_value`](Self::refused_value) says, and none of it is read.
  ///
  /// `leans` when it stands where an object literal may leave a field to its type's default: what
  /// the tree keeps, since coercion sees no position but the tree's.
  fn value<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    value: &ConstInputValue<S>,
    leans: bool,
  ) -> Option<u32> {
    if self.builder.names_refused() {
      return None;
    }
    let source = site.source.get();
    let charged = if source >= self.supplied {
      let left = self.values.budget.left();
      let Some(count) = literals(value, left) else {
        return Some(self.refused_value(site, value, left, leans));
      };
      self.values.budget.take(count);
      Some(count)
    } else {
      None
    };
    let root = dense(self.values.nodes.len());
    let mut expr_arena: Vec<ExprNode<'_, S>> = Vec::new();
    let mut pending: Vec<Read<'_, S>> = vec![Read::Enter(value, LowerCtx::default())];
    while let Some(next) = pending.pop() {
      let (value, ctx) = match next {
        Read::Enter(mut value, mut ctx) => {
          // Unwrap enclosing `Block` and `Paren` wrappers iteratively: neither emits a `RawNode`
          // of its own, and the outermost wrapper supplies the S4 extent.
          loop {
            match value {
              ConstInputValue::Block(block) => {
                ctx.in_block = true;
                ctx.is_block = true;
                if ctx.outer_span.is_none() {
                  ctx.outer_span = Some(*block.span());
                }
                value = block.value();
              }
              ConstInputValue::Paren(paren) => {
                if ctx.outer_span.is_none() {
                  ctx.outer_span = Some(*paren.span());
                }
                value = paren.value();
              }
              _ => break,
            }
          }
          if let ConstInputValue::Expression(expr) = value {
            if !known_expression(expr) {
              let span = ctx.outer_span.unwrap_or_else(|| *expr.span());
              self.unknown(source, span);
              let at = self.values.push_node(RawKind::Refused, span);
              if ctx.in_block {
                self.values.push_block_meta(
                  at,
                  BlockNodeMeta {
                    is_block: ctx.is_block,
                    negated: false,
                    literal_span: None,
                  },
                );
              }
              continue;
            }
            let resolved_root = resolve_expression(expr, &mut expr_arena);
            pending.push(Read::Expr(resolved_root, ctx));
            continue;
          }
          (value, ctx)
        }
        Read::Expr(idx, ctx) => match expr_arena[idx as usize] {
          ExprNode::Operand {
            value,
            span,
            negated,
          } => {
            let next_ctx = LowerCtx {
              in_block: ctx.in_block,
              is_block: ctx.is_block,
              outer_span: if negated {
                ctx.outer_span.or(Some(span))
              } else {
                ctx.outer_span
              },
              negated: ctx.negated || negated,
            };
            pending.push(Read::Enter(value, next_ctx));
            continue;
          }
          ExprNode::Unary {
            op,
            operator,
            operand,
            span,
          } => {
            let node_span = ctx.outer_span.unwrap_or(span);
            let unary = self.values.push_unary(op, operator);
            let at = self.values.push_node(RawKind::Unary(unary), node_span);
            if ctx.in_block {
              self.values.push_block_meta(
                at,
                BlockNodeMeta {
                  is_block: ctx.is_block,
                  negated: false,
                  literal_span: None,
                },
              );
            }
            pending.push(Read::Leave(at));
            pending.push(Read::Expr(
              operand,
              LowerCtx {
                in_block: ctx.in_block,
                is_block: false,
                outer_span: None,
                negated: false,
              },
            ));
            continue;
          }
          ExprNode::Binary {
            op,
            operator,
            left,
            right,
            span,
          } => {
            let node_span = ctx.outer_span.unwrap_or(span);
            let binary = self.values.push_binary(op, operator);
            let at = self.values.push_node(RawKind::Binary(binary), node_span);
            if ctx.in_block {
              self.values.push_block_meta(
                at,
                BlockNodeMeta {
                  is_block: ctx.is_block,
                  negated: false,
                  literal_span: None,
                },
              );
            }
            let child_ctx = LowerCtx {
              in_block: ctx.in_block,
              is_block: false,
              outer_span: None,
              negated: false,
            };
            pending.push(Read::Leave(at));
            pending.push(Read::Expr(right, child_ctx));
            pending.push(Read::Expr(left, child_ctx));
            continue;
          }
        },
        Read::Leave(at) => {
          self.values.close_node(at);
          continue;
        }
      };
      let raw_span = *value.as_span();
      let span = ctx.outer_span.unwrap_or(raw_span);
      let kind = match value {
        ConstInputValue::Boolean(boolean) => RawKind::Boolean(boolean.value()),
        ConstInputValue::String(_) => RawKind::String,
        ConstInputValue::Bytes(_) => RawKind::Bytes,
        ConstInputValue::Id(_) => RawKind::Id,
        ConstInputValue::Float(float) => {
          let hex = matches!(float.source(), LitFloat::Hex(_));
          match float.source().suffix() {
            None => RawKind::Float(FloatSpelling {
              hex,
              suffix_len: 0,
              suffix: None,
            }),
            Some(FloatSuffix::F32) => RawKind::Float(FloatSpelling {
              hex,
              suffix_len: u8::try_from(float.source().suffix_len()).unwrap_or(0),
              suffix: Some(FloatSuffixKind::F32),
            }),
            Some(FloatSuffix::F64) => RawKind::Float(FloatSpelling {
              hex,
              suffix_len: u8::try_from(float.source().suffix_len()).unwrap_or(0),
              suffix: Some(FloatSuffixKind::F64),
            }),
            Some(_) => {
              self.unknown(source, span);
              RawKind::Refused
            }
          }
        }
        ConstInputValue::Int(int) => {
          let radix = match int.source() {
            LitInt::Decimal(_) => Radix::Decimal,
            LitInt::Hex(_) => Radix::Hex,
            LitInt::Octal(_) => Radix::Octal,
            LitInt::Binary(_) => Radix::Binary,
          };
          match int.source().suffix() {
            Some(suffix) => {
              let primitive = Primitive::Int(IntPrimitive::new(suffix.is_signed(), suffix.width()));
              if self
                .scopes
                .check_width(site.module, source, raw_span, primitive, self.reporter)
              {
                // A suffix is at most `_` + `i`/`u` + 10 digits of `u32::MAX` (12 bytes).
                let suffix_len = u8::try_from(int.source().suffix_len()).unwrap_or(0);
                RawKind::Int(IntSpelling { radix, suffix_len })
              } else {
                RawKind::Refused
              }
            }
            None => RawKind::Int(IntSpelling {
              radix,
              suffix_len: 0,
            }),
          }
        }
        ConstInputValue::Enum(path) => {
          let path = path.source();
          let written = self.written_path(path);
          if self.builder.names_refused() {
            return None;
          }
          // `PathRoot` is `#[non_exhaustive]`: a root of a kind lowering does not know is reported,
          // and the path is kept without it.
          if written.is_none() {
            self.unknown(source, span);
          }
          let start = resolve::root(path, site.source);
          let param = match (start, path.segments().first()) {
            (resolve::Root::Relative, Some(first)) => {
              resolve::param(site.params, first.source().as_ref())
            }
            _ => None,
          };
          let spans = path.segments().iter().map(|name: &Name<S>| *name.as_span());
          RawKind::Path(self.values.push_path(
            written,
            start,
            param,
            self.segments.iter().copied().zip(spans),
          ))
        }
        ConstInputValue::Null(_) => RawKind::Null,
        ConstInputValue::Char(ch) => RawKind::Char(ch.value().value()),
        ConstInputValue::Typed(typed) => RawKind::Typed(self.head(site, typed.ty())?),
        ConstInputValue::TypedObject(typed) => {
          let head = self.head(site, typed.ty())?;
          let first = self.object_fields(typed.fields());
          let rest = SimpleSpan::new(typed.ty().span().end(), raw_span.end());
          RawKind::TypedObject(self.values.push_typed_object(head, first, source, rest))
        }
        // `Block`, `Paren`, and `Expression` were handled above.
        ConstInputValue::Block(_) | ConstInputValue::Paren(_) | ConstInputValue::Expression(_) => {
          unreachable!("blocks, parens, and expressions are unwrapped before node emission")
        }
        ConstInputValue::List(_) => RawKind::List,
        ConstInputValue::Set(_) => RawKind::Set,
        ConstInputValue::Map(_) => RawKind::Map,
        ConstInputValue::Object(object) => RawKind::Object(self.object_fields(object.fields())),
      };
      // The head just read is this node's.
      let open = matches!(kind, RawKind::Typed(_) | RawKind::TypedObject(_))
        && self.heads.last().is_some_and(|head: &Head| head.open);
      let at = self.values.push_node(kind, span);
      if open {
        self.values.open_heads.push(at);
      }
      // One that may name a type, for that type's own default.
      if leans && self.values.names_parameter(kind) {
        self.values.open_paths.push(at);
      }
      if ctx.in_block {
        self.values.push_block_meta(
          at,
          BlockNodeMeta {
            is_block: ctx.is_block,
            negated: ctx.negated,
            literal_span: (span != raw_span).then_some(raw_span),
          },
        );
      }
      // What a value holds is entered after it, in written order, so it is pushed in reverse over
      // the entry that closes it.
      let child_ctx = LowerCtx {
        in_block: ctx.in_block,
        is_block: false,
        outer_span: None,
        negated: false,
      };
      match value {
        ConstInputValue::List(list) => {
          pending.push(Read::Leave(at));
          pending.extend(
            list
              .values()
              .iter()
              .rev()
              .map(|child| Read::Enter(child, child_ctx)),
          );
        }
        ConstInputValue::Set(set) => {
          pending.push(Read::Leave(at));
          pending.extend(
            set
              .values()
              .iter()
              .rev()
              .map(|child| Read::Enter(child, child_ctx)),
          );
        }
        ConstInputValue::Map(map) => {
          pending.push(Read::Leave(at));
          for entry in map.entries().iter().rev() {
            pending.push(Read::Enter(entry.value(), child_ctx));
            pending.push(Read::Enter(entry.key(), child_ctx));
          }
        }
        ConstInputValue::Object(object) => {
          pending.push(Read::Leave(at));
          for field in object.fields().iter().rev() {
            pending.push(Read::Enter(field.value(), child_ctx));
          }
        }
        ConstInputValue::Typed(typed) => {
          pending.push(Read::Leave(at));
          pending.push(Read::Enter(typed.value(), child_ctx));
        }
        ConstInputValue::TypedObject(typed) => {
          pending.push(Read::Leave(at));
          for field in typed.fields().iter().rev() {
            pending.push(Read::Enter(field.value(), child_ctx));
          }
        }
        ConstInputValue::Boolean(_)
        | ConstInputValue::String(_)
        | ConstInputValue::Bytes(_)
        | ConstInputValue::Id(_)
        | ConstInputValue::Float(_)
        | ConstInputValue::Int(_)
        | ConstInputValue::Enum(_)
        | ConstInputValue::Null(_)
        | ConstInputValue::Char(_)
        | ConstInputValue::Block(_)
        | ConstInputValue::Paren(_)
        | ConstInputValue::Expression(_) => {}
      }
    }
    if let Some(count) = charged {
      debug_assert_eq!(
        dense(self.values.nodes.len()).saturating_sub(root),
        count,
        "a value reads exactly the literals it was charged for"
      );
    }
    Some(
      self
        .values
        .push_tree(root, source, site.module, site.owner, leans),
    )
  }

  /// Appends the rows of `fields`, the whole run an object writes, before any object nested in it
  /// is entered: the first. A field's name is interned as a member's is, so a name never interned
  /// is no member's.
  fn object_fields<S: AsRef<[u8]>>(&mut self, fields: &[ConstObjectField<S>]) -> u32 {
    let first = dense(self.values.fields.len());
    for field in fields {
      let name = field.name();
      let spelled = String::from_utf8_lossy(name.source().as_ref());
      let found = self.builder.find(spelled.as_bytes());
      self.values.fields.push(RawField {
        name: found,
        at: *name.as_span(),
      });
    }
    first
  }

  /// Reads the head `written`, written where `site` says, and every type nested in it: its row of
  /// the heads, or `None` when the name arena refused a path of it. Its own name is resolved in
  /// silence, and each type nested in it as a written type is. Walked with an explicit stack.
  fn head<S: AsRef<[u8]>>(&mut self, site: Site<'_>, written: &TypePath<S>) -> Option<u32> {
    let path = written.path();
    let (root, segments) = self.head_path(path)?;
    let request = Request {
      module: site.module,
      source: site.source,
      wanted: Wanted::Type,
      position: Position::Type,
      params: site.params,
    };
    let (resolved, names) = self.scopes.resolve_head(&*self.builder, &request, path);
    // What a name that is no type is refused for is coercion's to say, by its path.
    let named = if matches!(names, HeadName::Type) {
      None
    } else {
      let start = resolve::root(path, site.source);
      let param = match (start, path.segments().first()) {
        (resolve::Root::Relative, Some(first)) => {
          resolve::param(site.params, first.source().as_ref())
        }
        _ => None,
      };
      let spans = path.segments().iter().map(|name: &Name<S>| *name.as_span());
      let segments = self.segments.iter().copied().zip(spans);
      Some(self.values.push_path(Some(root), start, param, segments))
    };
    // Nothing else says anything of a root of a kind lowering does not know.
    if matches!(resolve::root(path, site.source), resolve::Root::Unknown(_)) {
      self.unknown(site.source.get(), *path.span());
    }
    let mut open = matches!(resolved, Resolved::Param(_));
    let ty = self.push_head_type(
      HeadTypeKind::Path(HeadPath {
        root,
        segments,
        span: *path.span(),
        resolved,
      }),
      false,
      *written.span(),
    );
    let mut pending: Vec<PendingHead<'_, S>> = vec![PendingHead::Leave(ty)];
    if let Some(generics) = written.type_generics() {
      pending.extend(generics.params().iter().rev().map(PendingHead::Argument));
    }
    while let Some(next) = pending.pop() {
      let ty = match next {
        PendingHead::Leave(at) => {
          let after = dense(self.head_types.len());
          if let Some(row) = self.head_types.get_mut(at as usize) {
            row.after = after;
          }
          continue;
        }
        PendingHead::Argument(ty) => {
          self.past_wrappers(site, ty);
          ty
        }
        PendingHead::Element(ty) => ty,
      };
      match ty {
        Type::List(list) => {
          let at = self.push_head_type(HeadTypeKind::List, ty.required(), *ty.span());
          pending.push(PendingHead::Leave(at));
          pending.push(PendingHead::Element(list.ty()));
        }
        Type::Path(written) => {
          let path = written.path();
          let (root, segments) = self.head_path(path)?;
          let resolved = self
            .scopes
            .resolve(&*self.builder, self.reporter, &request, path);
          open |= matches!(resolved, Resolved::Param(_));
          let at = self.push_head_type(
            HeadTypeKind::Path(HeadPath {
              root,
              segments,
              span: *path.span(),
              resolved,
            }),
            ty.required(),
            *ty.span(),
          );
          pending.push(PendingHead::Leave(at));
          if let Some(generics) = written.type_generics() {
            pending.extend(generics.params().iter().rev().map(PendingHead::Argument));
          }
        }
      }
    }
    let head = dense(self.heads.len());
    self.heads.push(Head {
      ty,
      source: site.source.get(),
      names,
      owner: site.owner.map(|def: DefId| HeadOwner {
        def,
        part: site.contribution,
        application: site.application,
      }),
      path: named,
      open,
    });
    Some(head)
  }

  /// Keeps the segments of `path`, one a head writes: its root as the model records it, and their
  /// run. A root of a kind lowering does not know is recorded as none. `None` when the name arena
  /// refused a segment.
  fn head_path<S: AsRef<[u8]>>(&mut self, path: &Path<S>) -> Option<(PathRoot, Run)> {
    let root = self.written_path(path);
    if self.builder.names_refused() {
      return None;
    }
    let start = dense(self.head_segments.len());
    self.head_segments.extend_from_slice(&self.segments);
    let segments = Run {
      start,
      len: dense(self.segments.len()),
    };
    Some((root.unwrap_or(PathRoot::Relative), segments))
  }

  /// Appends a type a head writes over `span`, with nothing nested in it yet: its row.
  fn push_head_type(&mut self, kind: HeadTypeKind, non_null: bool, span: SimpleSpan) -> u32 {
    let row = dense(self.head_types.len());
    self.head_types.push(HeadType {
      kind,
      non_null,
      span,
      after: row.saturating_add(1),
    });
    row
  }

  /// Appends the occurrences of every head read, and hands the heads on with the values. It runs
  /// last: the block is the end of the table, where one function takes it off again, and the rows
  /// before it are in the order the model's walk reaches them.
  fn lower_heads(&mut self) {
    let from = self.builder.type_expr_count();
    // The heads' types are one row of the block each, in their order.
    let id = |row: u32| TypeExprId::new(from.saturating_add(row));
    let types = core::mem::take(&mut self.head_types);
    let segments = core::mem::take(&mut self.head_segments);
    let mut heads: Vec<RawHead> = Vec::with_capacity(self.heads.len());
    for head in core::mem::take(&mut self.heads) {
      let end = types
        .get(head.ty as usize)
        .map_or(head.ty, |ty: &HeadType| ty.after);
      let owner = head.owner.map(|owner: HeadOwner| owner.def);
      for ty in types
        .get(head.ty as usize..end as usize)
        .unwrap_or_default()
      {
        let occurrence = self
          .builder
          .push_type_expr(Location::new(head.source, ty.span), ty.non_null);
        if let HeadTypeKind::Path(path) = ty.kind {
          self.builder.set_type_expr_path(
            occurrence,
            path.root,
            path.segments.of(&segments),
            Location::new(head.source, path.span),
          );
          self.name_occurrence(occurrence, owner, path.resolved);
        }
      }
      heads.push(RawHead {
        occurrence: id(head.ty),
        names: head.names,
        path: head.path,
        said: false,
        owner: head.owner,
      });
    }
    debug_assert_eq!(
      self.builder.type_expr_count(),
      from.saturating_add(dense(types.len())),
      "each type a head writes is one row of the block"
    );
    // An occurrence's arguments and its element are appended after it, so they are given to it once
    // the rows stand.
    let mut args: Vec<TypeExprId> = Vec::new();
    for (row, ty) in (0_u32..).zip(&types) {
      let mut child = row.saturating_add(1);
      args.clear();
      while child < ty.after {
        args.push(id(child));
        child = types
          .get(child as usize)
          .map_or(ty.after, |nested: &HeadType| nested.after);
      }
      match ty.kind {
        HeadTypeKind::List => {
          if let Some(&element) = args.first() {
            self.builder.set_type_expr_list(id(row), element);
          }
        }
        HeadTypeKind::Path(_) => {
          if !args.is_empty() {
            self.builder.set_type_expr_args(id(row), &args);
          }
        }
      }
    }
    self.values.set_heads(heads, id(0));
  }

  /// The tree of `value`, written where `site` says, whose literals are more than the `left` that
  /// `Limits::max_values` has left: `resource-limit` once, at the whole of it, and one node of
  /// `RawKind::Refused` there, which coercion makes one unresolved row. Nothing is charged, and
  /// nothing of it is read: no path in it is interned, and no field's name looked up.
  fn refused_value<S>(
    &mut self,
    site: Site<'_>,
    value: &ConstInputValue<S>,
    left: u32,
    leans: bool,
  ) -> u32 {
    let source = site.source.get();
    let span = *value.as_span();
    let max = self.values.budget.max();
    let kind = DiagnosticKind::ResourceLimit;
    self.reporter.report(
      Diagnostic::builder(kind.code(), Location::new(source, span))
        .severity(kind.severity())
        .message(format!(
          "this value writes more literals than the {left} left of `Limits::max_values`, {max}, \
           the values the analysis may read and make, so none of it is read"
        ))
        .primary_label(kind.title())
        .help("raise the limit with `Limits::with_max_values`, or write smaller values")
        .build(),
    );
    self
      .values
      .push_refused(span, source, site.module, site.owner, leans)
  }

  /// The id of the next direct member of the definition the second walk is in.
  fn next_direct(&mut self) -> MemberId {
    let member = MemberId::new(self.direct);
    self.direct = self.direct.saturating_add(1);
    member
  }

  /// The id of the next argument of a field of the definition the second walk is in.
  fn next_argument(&mut self) -> MemberId {
    let member = MemberId::new(self.argument);
    self.argument = self.argument.saturating_add(1);
    member
  }

  /// Lowers the written type `ty`, standing at `position`, where `site` says: one occurrence for
  /// each type written, each before what it nests, its arguments in order and each with everything
  /// it nests before the next. Answers the outermost.
  fn ty<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    ty: &Type<S>,
    position: Position,
  ) -> Option<TypeExprId> {
    if self.builder.names_refused() {
      return None;
    }
    self.past_wrappers(site, ty);
    let root = self.occurrence(site, ty, position)?;
    let mut pending: Vec<Pending<'_, S>> = Vec::new();
    nested(ty, root, self.type_args.len(), &mut pending);
    while let Some(next) = pending.pop() {
      match next {
        Pending::Type(PendingType { ty, list }) => {
          if self.builder.names_refused() {
            continue;
          }
          // A type argument starts a chain of its own, counted where it is written; a list's
          // element is part of its list's chain.
          if list.is_none() {
            self.past_wrappers(site, ty);
          }
          let Some(id) = self.occurrence(site, ty, Position::Type) else {
            continue;
          };
          match list {
            Some(list) => self.builder.set_type_expr_list(list, id),
            None => self.type_args.push(id),
          }
          nested(ty, id, self.type_args.len(), &mut pending);
        }
        Pending::Args(PendingArgs { occurrence, from }) => {
          self
            .builder
            .set_type_expr_args(occurrence, self.type_args.get(from..).unwrap_or_default());
          self.type_args.truncate(from);
        }
      }
    }
    Some(root)
  }

  /// Reports, once, the field or directive `name`, whose `arguments` the source `source` writes,
  /// when a supplied package writes more than `declared`'s bound admits, at its name, with a label
  /// at the first argument past the bound. Nothing is dropped: the caller appends every argument.
  fn past_arguments<S: AsRef<[u8]>>(
    &mut self,
    declared: Declared,
    name: &Name<S>,
    arguments: &[InputValueDefinition<S>],
    source: u32,
  ) {
    if source < self.supplied {
      return;
    }
    let (what, sigil, bound, max) = match declared {
      Declared::Field => (
        "field",
        "",
        "max_field_arguments",
        self.limits.max_field_arguments(),
      ),
      Declared::Directive => (
        "directive",
        "@",
        "max_directive_arguments",
        self.limits.max_directive_arguments(),
      ),
    };
    let Some(first) = arguments.get(max as usize) else {
      return;
    };
    let count = arguments.len();
    let noun = if count == 1 { "argument" } else { "arguments" };
    let spelling: &[u8] = name.source().as_ref();
    let kind = DiagnosticKind::ResourceLimit;
    self.reporter.report(
      Diagnostic::builder(kind.code(), Location::new(source, *name.as_span()))
        .severity(kind.severity())
        .message(format!(
          "the {what} `{sigil}{}` declares {count} {noun}, more than `Limits::{bound}`, {max}, \
           admits",
          Excerpt(spelling)
        ))
        .primary_label(kind.title())
        .help(format!(
          "raise the bound with `Limits::with_{bound}`, or gather the arguments into one argument \
           of an input object type"
        ))
        .label(
          Location::new(source, *first.name().as_span()),
          "the first argument past the bound",
        )
        .build(),
    );
  }

  /// Reports, once, the written type `ty`, the root of a chain of lists, when a supplied package
  /// writes it with more list and non-null wrappers than `Limits::max_type_wrappers` admits, at the
  /// whole of it. The type is lowered as written all the same.
  fn past_wrappers<S>(&mut self, site: Site<'_>, ty: &Type<S>) {
    let source = site.source.get();
    if source < self.supplied {
      return;
    }
    let max = self.limits.max_type_wrappers();
    let count = wrappers(ty);
    if count <= max {
      return;
    }
    let noun = if count == 1 { "wrapper" } else { "wrappers" };
    let kind = DiagnosticKind::ResourceLimit;
    self.reporter.report(
      Diagnostic::builder(kind.code(), Location::new(source, *ty.span()))
        .severity(kind.severity())
        .message(format!(
          "this type has {count} list and non-null {noun}, more than `Limits::max_type_wrappers`, \
           {max}, admits"
        ))
        .primary_label(kind.title())
        .help("raise the bound with `Limits::with_max_type_wrappers`, or wrap the type less deeply")
        .build(),
    );
  }

  /// Appends the occurrence `ty`, standing at `position` where `site` says, and resolves its path:
  /// what it nests is the caller's. Answers `None` when the name arena refused `ty`'s path before
  /// the occurrence was pushed.
  fn occurrence<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    ty: &Type<S>,
    position: Position,
  ) -> Option<TypeExprId> {
    let resolved = match ty {
      Type::Path(path) => {
        // A root of a kind lowering does not know is recorded as none: name resolution reports it,
        // as `unknown-item`, and leaves the occurrence unresolved.
        let root = self.written_path(path.path());
        if self.builder.names_refused() {
          return None;
        }
        Some((root.unwrap_or(PathRoot::Relative), path.path()))
      }
      _ => None,
    };
    let id = self
      .builder
      .push_type_expr(Location::new(site.source.get(), *ty.span()), ty.required());
    if let Some((root, path)) = resolved {
      self.finish_path(site, id, root, path, position);
    }
    Some(id)
  }

  /// Lowers a written path with type arguments, which is never non-null: an `implements` entry, a
  /// union member, a bound or a root operation's type, standing at `position` where `site` says.
  /// Answers `None` when the name arena refused the outer path before the occurrence was pushed.
  fn type_path<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    path: &TypePath<S>,
    position: Position,
  ) -> Option<TypeExprId> {
    self.path_with_arguments(
      site,
      *path.span(),
      path.path(),
      path.type_generics().map(|generics| generics.params()),
      position,
    )
  }

  /// Lowers the path `path`, written over `span` with the type arguments `arguments`, as an
  /// occurrence that is never non-null: [`Self::type_path`]'s, and a union member's that is a path
  /// written with no `!`. Answers `None` when the name arena refused `path` before the occurrence
  /// was pushed.
  fn path_with_arguments<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    span: SimpleSpan,
    path: &Path<S>,
    arguments: Option<&[Type<S>]>,
    position: Position,
  ) -> Option<TypeExprId> {
    let root = self.written_path(path);
    if self.builder.names_refused() {
      return None;
    }
    let id = self
      .builder
      .push_type_expr(Location::new(site.source.get(), span), false);
    self.finish_path(site, id, root.unwrap_or(PathRoot::Relative), path, position);
    if let Some(arguments) = arguments {
      let from = self.type_args.len();
      for argument in arguments {
        if self.builder.names_refused() {
          break;
        }
        let Some(argument) = self.ty(site, argument, Position::Type) else {
          break;
        };
        self.type_args.push(argument);
      }
      self
        .builder
        .set_type_expr_args(id, self.type_args.get(from..).unwrap_or_default());
      self.type_args.truncate(from);
    }
    Some(id)
  }

  /// Records `path`, whose segments are already interned in `self.segments` under `root`, on `id`,
  /// and resolves it once, standing at `position` where `site` says.
  fn finish_path<S: AsRef<[u8]>>(
    &mut self,
    site: Site<'_>,
    id: TypeExprId,
    root: PathRoot,
    path: &Path<S>,
    position: Position,
  ) {
    self.builder.set_type_expr_path(
      id,
      root,
      &self.segments,
      Location::new(site.source.get(), *path.span()),
    );
    let request = Request {
      module: site.module,
      source: site.source,
      wanted: Wanted::Type,
      position,
      params: site.params,
    };
    let resolved = self
      .scopes
      .resolve(&*self.builder, self.reporter, &request, path);
    self.name_occurrence(id, site.owner, resolved);
  }

  /// Gives the occurrence `id` what its path resolved to, `owner` being the definition whose type
  /// parameters are in scope where it is written.
  fn name_occurrence(&mut self, id: TypeExprId, owner: Option<DefId>, resolved: Resolved) {
    match resolved {
      Resolved::Def(def) => {
        if self.builder.def_kind(def) == Some(DefKind::Alias) {
          self.builder.resolve_alias(id, def);
        } else {
          self.builder.resolve_named(id, def);
        }
      }
      // `NonZeroU32` and its kin name `core`'s `NonZero`, of the primitive they spell. The row is
      // a renamed `NonZero`'s too, so the primitive is noted beside it for instantiation, which
      // expands the alias.
      Resolved::NonZero(NonZeroAlias {
        non_zero,
        primitive,
      }) => {
        self.builder.resolve_named(id, non_zero);
        self.builder.note_non_zero(id, primitive);
      }
      Resolved::Param(index) => {
        if let Some(owner) = owner {
          self.builder.resolve_param(id, owner, index);
        }
      }
      // A path that names no type was reported by name resolution, or is a head's own name; a type
      // is wanted, which no module is.
      Resolved::Module(_) | Resolved::Unresolved => {}
    }
  }

  /// Interns `path`'s segments into `segments`, as written, and answers its root as the model
  /// records it: `None` for a root of a kind lowering does not know, which the caller reports or
  /// leaves to name resolution, or when the name arena refused a segment (leaving `segments`
  /// empty).
  fn written_path<S: AsRef<[u8]>>(&mut self, path: &Path<S>) -> Option<PathRoot> {
    self.segments.clear();
    for segment in path.segments() {
      let Some(sym) = self.intern(segment) else {
        self.segments.clear();
        return None;
      };
      self.segments.push(sym);
    }
    match path.root() {
      ast::PathRoot::Relative => Some(PathRoot::Relative),
      ast::PathRoot::Package(_) => Some(PathRoot::Package),
      ast::PathRoot::Dependency(_) => Some(PathRoot::Dependency),
      ast::PathRoot::Parent(parent) => Some(PathRoot::Parent(
        NonZeroU32::try_from(parent.count()).unwrap_or(NonZeroU32::MAX),
      )),
      // `PathRoot` is `#[non_exhaustive]`.
      _ => None,
    }
  }

  /// Refuses `interface`, the occurrence a bound's right side is, where it is written, unless it
  /// names an interface, a marker among them: a definition of another kind, an alias such as
  /// `NonZeroU32` and a type parameter are `invalid-bound`. One whose path names nothing was
  /// reported by name resolution. The bound is recorded either way.
  fn bound_interface(&mut self, interface: TypeExprId) {
    let Some(occurrence) = self.builder.occurrence(interface) else {
      return;
    };
    let at = occurrence.location;
    let refused = match occurrence.written {
      Written::Named(def) => self.builder.def_kind(def) != Some(DefKind::Interface),
      Written::Param(_) | Written::List(_) => true,
      // A type alias is judged once instantiation expands it.
      Written::Alias(_) | Written::Unresolved => false,
    };
    if refused {
      self.invalid_bound(
        at,
        "a bound's right side is an interface or a marker, which the type parameter must \
         implement",
        "name an interface, as `where T: Node` does, or an interface with type arguments, as \
         `where T: Comparable<T>` does",
      );
    }
  }

  /// Reports, at `at`, a bound the model cannot hold: `message` says why, and `help` what to write.
  fn invalid_bound(&mut self, at: Location, message: &'static str, help: &'static str) {
    let kind = DiagnosticKind::InvalidBound;
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title())
        .help(help)
        .build(),
    );
  }

  /// What a message writes before the name of `def`: `@` for a directive, as every message quotes
  /// one, and nothing for a type.
  fn sigil(&self, def: DefId) -> &'static str {
    if self.builder.def_kind(def) == Some(DefKind::Directive) {
      "@"
    } else {
      ""
    }
  }

  /// Reports the type parameter list written at `at` on `name`, the definition `def` that replaces
  /// a GraphQL built-in: the built-in keeps its identity, which has no type parameter. A directive
  /// is quoted with its `@`, as every message quotes one.
  fn replaced_generics<S: AsRef<[u8]>>(
    &mut self,
    at: Location,
    def: DefId,
    name: &DefinitionName<S>,
  ) {
    let kind = DiagnosticKind::GenericArity;
    let written: &[u8] = name.name().source().as_ref();
    let sigil = self.sigil(def);
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(format!(
          "`{sigil}{}` replaces a GraphQL built-in and keeps its identity, which has no type \
           parameter",
          Excerpt(written)
        ))
        .primary_label("a built-in has no type parameter")
        .help("remove the type parameter list: a definition that replaces a built-in declares none")
        .build(),
    );
  }

  /// Reports the parameter list written at `at` on an extension of `def`, which names `written`
  /// type parameters where `def` has `count`. A directive is quoted with its `@`.
  fn extension_arity(&mut self, def: DefId, at: Location, written: u32, count: u32) {
    let kind = DiagnosticKind::GenericArity;
    let definition = self.builder.def_location(def);
    let sigil = self.sigil(def);
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "an extension's list names its target's type parameters by position, one name each: \
         `{sigil}{}` has {count}, and this list names {written}",
        Excerpt(self.builder.def_name(def))
      ))
      .primary_label("wrong number of type parameters named")
      .help("name every type parameter of the definition, in order, or write no list");
    // A primitive `core` materialises has no position of its own to point at.
    if !definition.is_entire() {
      report = report.label(definition, "the definition it extends");
    }
    self.reporter.report(report.build());
  }

  /// The schema: its contributions, after every definition's, each schema definition by source id
  /// and position, then each schema extension likewise; then what the root package's first schema
  /// definition and its schema extensions give it, the root package's sources being `root`: the
  /// description, the roots, query, mutation and then subscription, and the applications.
  fn schema(&mut self, declarations: &Declarations<'_, '_>, root: IdRange<SourceId>) {
    let mut parts: Vec<SchemaPart<'_>> = Vec::with_capacity(declarations.schemas.len());
    for entry in &declarations.schemas {
      let part = match declarations.items.get(entry.item.source.get() as usize) {
        Some(Some(Items::Text(items))) => self.schema_part(items, *entry),
        // A schema item is one of a source the walk read.
        Some(None) | None => None,
      };
      if let Some(part) = part {
        parts.push(part);
      }
    }
    // A source's items are flattened in source order, so an item's index is its position.
    parts.sort_by_key(|part: &SchemaPart<'_>| {
      (
        part.extension,
        part.entry.item.source,
        part.entry.item.index,
      )
    });
    for part in &mut parts {
      part.contribution = if part.extension {
        self
          .builder
          .push_schema_extension(part.location, part.extent)
      } else {
        self
          .builder
          .push_schema_contribution(part.location, part.extent)
      };
    }

    // The root package's first schema definition, which gives the schema its description.
    let first = parts
      .iter()
      .position(|part: &SchemaPart<'_>| !part.extension && root.contains(part.entry.item.source));
    if let Some(at) = first
      && let Some(part) = parts.get(at)
      && let Some((spelling, location)) = part.description
    {
      self.text.clear();
      // A description the lexer read always decodes; one that did not is left absent.
      if decode_string_value_to_string(spelling, &mut self.text).is_ok() {
        self
          .builder
          .set_schema_description(self.text.as_str(), location);
      }
    }

    // The roots: presumed, with no schema definition, and then as each item writes them.
    let mut kept: [Option<Kept>; 3] = [None; 3];
    if first.is_none() {
      self.presume(declarations, &mut kept);
    }
    for (index, part) in parts.iter().enumerate() {
      if gives(part, index, first, root) {
        self.schema_roots(declarations, index, part.entry, &mut kept);
      }
    }
    let operations = [
      RootOperation::Query,
      RootOperation::Mutation,
      RootOperation::Subscription,
    ];
    for (operation, slot) in operations.into_iter().zip(kept) {
      if self.builder.names_refused() {
        return;
      }
      match slot {
        Some(Kept::Written(WrittenKept { part, index, .. })) => {
          if let Some(written) = parts.get(part)
            && let Some(ty) = self.schema_root(declarations, written.entry, index)
          {
            self.builder.set_schema_root(operation, Root::Written(ty));
          }
        }
        Some(Kept::Presumed(PresumedKept { def, .. })) => {
          self.builder.set_schema_root(operation, Root::Presumed(def));
        }
        None => {}
      }
    }

    for (index, part) in parts.iter().enumerate() {
      if self.builder.names_refused() {
        return;
      }
      if gives(part, index, first, root) {
        self.schema_applications(declarations, part.entry, part.contribution);
      }
    }
  }

  /// Gives `kept` the roots GraphQL presumes with no schema definition: for each operation, the
  /// object type named as its default root among the root package's root module's own
  /// declarations, which a `use` item and the prelude give none of.
  fn presume(&mut self, declarations: &Declarations<'_, '_>, kept: &mut [Option<Kept>; 3]) {
    let Some(&module) = declarations.roots.get(ROOT) else {
      return;
    };
    let defaults: [&[u8]; 3] = [b"Query", b"Mutation", b"Subscription"];
    for (slot, name) in kept.iter_mut().zip(defaults) {
      // A name never interned is declared nowhere.
      let Some(sym) = self.builder.find(name) else {
        continue;
      };
      let key = (module, TYPE, sym);
      let Ok(at) = declarations.names.binary_search_by(|binding: &Binding| {
        (binding.module, binding.namespace, binding.name).cmp(&key)
      }) else {
        continue;
      };
      let Some(def) = declarations
        .names
        .get(at)
        .map(|binding: &Binding| binding.def)
      else {
        continue;
      };
      if declarations
        .defs
        .get(def.get() as usize)
        .is_some_and(|declared: &Declaration| declared.kind == DefKind::Object)
      {
        *slot = Some(Kept::Presumed(PresumedKept {
          def,
          at: self.builder.def_location(def),
        }));
      }
    }
  }

  /// Gives `kept` the roots the schema item `entry`, the schema's contribution `part`, writes, as
  /// written: the first for an operation is kept, and each later one reported.
  fn schema_roots(
    &mut self,
    declarations: &Declarations<'_, '_>,
    part: usize,
    entry: Entry,
    kept: &mut [Option<Kept>; 3],
  ) {
    // A schema item is one of a source the walk read.
    if let Some(Some(Items::Text(items))) = declarations.items.get(entry.item.source.get() as usize)
    {
      self.roots_in(items, part, entry, kept);
    }
  }

  /// Gives `kept` the roots the schema item `entry` addresses among `items`, the items of its
  /// source, writes: it is the schema's contribution `part`.
  fn roots_in<S: AsRef<[u8]>>(
    &mut self,
    items: &[&TypeSystemItem<S>],
    part: usize,
    entry: Entry,
    kept: &mut [Option<Kept>; 3],
  ) {
    let Some(&item) = items.get(entry.item.index as usize) else {
      return;
    };
    let source = entry.item.source.get();
    let Some(shape) = self.schema_shape(item, source) else {
      return;
    };
    for (index, root) in shape.roots.iter().enumerate() {
      let operation = root.operation_type();
      let slot = match operation {
        ast::OperationType::Query(_) => 0,
        ast::OperationType::Mutation(_) => 1,
        ast::OperationType::Subscription(_) => 2,
        // `OperationType` is `#[non_exhaustive]`: a root of an operation lowering does not know
        // is reported, and dropped.
        _ => {
          self.unknown(source, *root.span());
          continue;
        }
      };
      let at = Location::new(source, *root.name().span());
      let Some(held) = kept.get_mut(slot) else {
        continue;
      };
      match held {
        Some(first) => {
          let first = first.at();
          self.duplicate_root(operation.as_str(), at, first);
        }
        None => *held = Some(Kept::Written(WrittenKept { part, index, at })),
      }
    }
  }

  /// Lowers the type of the root operation `index` the schema item `entry` writes.
  fn schema_root(
    &mut self,
    declarations: &Declarations<'_, '_>,
    entry: Entry,
    index: usize,
  ) -> Option<TypeExprId> {
    match declarations.items.get(entry.item.source.get() as usize) {
      Some(Some(Items::Text(items))) => self.root_in(items, entry, index),
      // A schema item is one of a source the walk read.
      Some(None) | None => None,
    }
  }

  /// Lowers the type of the root operation `index` the schema item `entry` addresses among
  /// `items`, the items of its source, writes: resolved where the item is written, with no
  /// generic parameter in scope.
  fn root_in<S: AsRef<[u8]>>(
    &mut self,
    items: &[&TypeSystemItem<S>],
    entry: Entry,
    index: usize,
  ) -> Option<TypeExprId> {
    let &item = items.get(entry.item.index as usize)?;
    let shape = self.schema_shape(item, entry.item.source.get())?;
    let root = shape.roots.get(index)?;
    let site = Site {
      owner: None,
      contribution: 0,
      application: None,
      module: entry.module,
      source: entry.item.source,
      params: &[],
    };
    self.type_path(site, root.name(), Position::RootOperation)
  }

  /// Lowers the applications the schema item `entry`, the schema's contribution `contribution`,
  /// writes.
  fn schema_applications(
    &mut self,
    declarations: &Declarations<'_, '_>,
    entry: Entry,
    contribution: u32,
  ) {
    // A schema item is one of a source the walk read.
    if let Some(Some(Items::Text(items))) = declarations.items.get(entry.item.source.get() as usize)
    {
      self.applications_in(items, entry, contribution);
    }
  }

  /// Lowers the applications the schema item `entry` addresses among `items`, the items of its
  /// source, writes, as the schema's contribution `contribution`'s.
  fn applications_in<S: AsRef<[u8]>>(
    &mut self,
    items: &[&TypeSystemItem<S>],
    entry: Entry,
    contribution: u32,
  ) {
    let Some(&item) = items.get(entry.item.index as usize) else {
      return;
    };
    let Some(shape) = self.schema_shape(item, entry.item.source.get()) else {
      return;
    };
    let Some(directives) = shape.directives else {
      return;
    };
    let site = Site {
      owner: None,
      contribution: 0,
      application: None,
      module: entry.module,
      source: entry.item.source,
      params: &[],
    };
    for directive in directives.directives() {
      let Some(application) = self.application(site, directive, AppliedOn::Other) else {
        return;
      };
      self
        .builder
        .push_schema_application(contribution, application);
      if self.builder.names_refused() {
        return;
      }
    }
  }

  /// What the schema item `item`, written in the source `source`, gives the schema: `None` for an
  /// item that is no schema item, and for one of a kind lowering does not know, which is reported.
  fn schema_shape<'d, S: AsRef<[u8]>>(
    &mut self,
    item: &'d TypeSystemItem<S>,
    source: u32,
  ) -> Option<SchemaShape<'d, S>> {
    match item {
      TypeSystemItem::Definition(described) => match described.node() {
        TypeSystemDefinition::Schema(schema) => Some(SchemaShape {
          directives: schema.directives(),
          roots: schema
            .root_operation_types_definition()
            .root_operation_type_definitions(),
        }),
        TypeSystemDefinition::Type(_) | TypeSystemDefinition::Directive(_) => None,
      },
      TypeSystemItem::Extension(extension) => match extension {
        TypeSystemExtension::Schema(schema) => Some(SchemaShape {
          directives: schema.directives(),
          roots: match schema.root_operation_types_definition() {
            Some(roots) => roots.root_operation_type_definitions(),
            None => &[],
          },
        }),
        TypeSystemExtension::Type(_) | TypeSystemExtension::Directive(_) => None,
      },
      TypeSystemItem::Const(_) | TypeSystemItem::Use(_) | TypeSystemItem::Mod(_) => None,
      // `TypeSystemItem` is `#[non_exhaustive]`: an item of a kind lowering does not know is
      // reported, and nothing of it is lowered.
      _ => {
        self.unknown(source, *item.span());
        None
      }
    }
  }

  /// Reports a second root for `operation`, its type written at `at`, the first named at `first`.
  fn duplicate_root(&mut self, operation: &str, at: Location, first: Location) {
    self.reporter.report(
      Diagnostic::builder(schema::DUPLICATE_ROOT_OPERATION_TYPE, at)
        .message(format!(
          "the schema is given a second `{operation}` root operation type"
        ))
        .primary_label("duplicate root operation type")
        .label(first, "first named here")
        .build(),
    );
  }

  /// The schema item `entry` addresses among `items`, the items of its source, as the schema's
  /// contributions take it; `None` for an item of a kind lowering does not know, which is
  /// reported.
  fn schema_part<'d, S: AsRef<[u8]>>(
    &mut self,
    items: &[&'d TypeSystemItem<S>],
    entry: Entry,
  ) -> Option<SchemaPart<'d>> {
    let &item = items.get(entry.item.index as usize)?;
    let source = entry.item.source.get();
    let extent = Location::new(source, *item.span());
    match item {
      TypeSystemItem::Definition(described) => match described.node() {
        TypeSystemDefinition::Schema(schema) => Some(SchemaPart {
          entry,
          contribution: 0,
          extension: false,
          location: keyword(source, *schema.span()),
          extent,
          description: described.description().map(
            |text: &'d StringValue<S>| -> (&'d [u8], Location) {
              (text.source().as_ref(), Location::new(source, *text.span()))
            },
          ),
        }),
        // An entry of the schema's is a schema definition or extension.
        TypeSystemDefinition::Type(_) | TypeSystemDefinition::Directive(_) => None,
      },
      TypeSystemItem::Extension(extension) => match extension {
        TypeSystemExtension::Schema(schema) => Some(SchemaPart {
          entry,
          contribution: 0,
          extension: true,
          location: keyword(source, *schema.span()),
          extent,
          description: None,
        }),
        TypeSystemExtension::Type(_) | TypeSystemExtension::Directive(_) => None,
      },
      TypeSystemItem::Const(_) | TypeSystemItem::Use(_) | TypeSystemItem::Mod(_) => None,
      // `TypeSystemItem` is `#[non_exhaustive]`: an item of a kind lowering does not know is
      // reported, and nothing of it is lowered.
      _ => {
        self.unknown(source, *item.span());
        None
      }
    }
  }
}

/// Whether the schema item `part`, the schema's contribution `index`, gives the schema anything: it
/// does when it is the root package's first schema definition, `first`, or a schema extension of
/// the root package, whose sources are `root`.
fn gives(
  part: &SchemaPart<'_>,
  index: usize,
  first: Option<usize>,
  root: IdRange<SourceId>,
) -> bool {
  if part.extension {
    root.contains(part.entry.item.source)
  } else {
    first == Some(index)
  }
}

/// Whether `def`, declared as `declaration`, is the definition the root package replaces a GraphQL
/// built-in with: written in the root package's root module, it belongs to the built-in's.
fn replaces_built_in(builder: &ModelBuilder, def: DefId, declaration: &Declaration) -> bool {
  builder.def_module(def) != Some(declaration.module)
}

/// Where the run of `attached`, sorted by target, that extends `def` and starts at `next` ends.
fn run_end(attached: &[Attached], next: usize, def: DefId) -> usize {
  let rest = attached.get(next..).unwrap_or_default();
  next
    + rest
      .iter()
      .take_while(|extension: &&Attached| extension.target == def)
      .count()
}

/// What the second walk reads of an item named `name`, as a definition, or `extension`, as an
/// extension, that writes `implements` and `directives`, and nothing else yet.
fn shape_of<'d, S>(
  name: Option<&'d DefinitionName<S>>,
  extension: Option<&'d ExtensionName<S>>,
  implements: Option<&'d ImplementInterfaces<S>>,
  directives: Option<&'d ConstDirectives<S>>,
) -> Shape<'d, S> {
  Shape {
    name,
    extension,
    clause: None,
    implements,
    union_members: &[],
    aliased: None,
    constant: None,
    directives,
    fields: &[],
    input_values: &[],
    enum_values: &[],
    default: None,
  }
}

/// How many list and non-null wrappers `ty` writes around what it names: one for each list, and
/// one for each `!`, its own, each list's, and that of the path at its core. A path's type
/// arguments are types of their own. Saturating; one step for each list of the chain.
fn wrappers<S>(ty: &Type<S>) -> u32 {
  let mut count: u32 = 0;
  let mut at = ty;
  loop {
    count = count.saturating_add(u32::from(at.required()));
    match at {
      Type::List(list) => {
        count = count.saturating_add(1);
        at = list.ty();
      }
      Type::Path(_) => return count,
    }
  }
}

/// Unwraps transparent `Block` and `Paren` wrappers iteratively.
fn unwrap_transparent<S>(mut value: &ConstInputValue<S>) -> &ConstInputValue<S> {
  loop {
    match value {
      ConstInputValue::Block(block) => value = block.value(),
      ConstInputValue::Paren(paren) => value = paren.value(),
      _ => return value,
    }
  }
}

/// Unwraps `Paren` wrappers alone to test whether `value` is a number literal (`Int` or `Float`),
/// for DC12 sign folding. Does not unwrap `Block` or `Expression`.
fn unwrap_paren_number<S>(mut value: &ConstInputValue<S>) -> Option<&ConstInputValue<S>> {
  loop {
    match value {
      ConstInputValue::Paren(paren) => value = paren.value(),
      ConstInputValue::Int(_) | ConstInputValue::Float(_) => return Some(value),
      _ => return None,
    }
  }
}

/// Whether `ops` and `operand` fold the last prefix `-` into the number literal (DC12).
fn folds_sign<S>(ops: &TermOperators, operand: &ConstInputValue<S>) -> bool {
  ops
    .prefixes()
    .last()
    .is_some_and(|prefix| prefix.kind() == PrefixOperatorKind::Neg)
    && unwrap_paren_number(operand).is_some()
}

/// Converts a parser prefix operator kind to the model's [`UnaryOp`].
fn unary_op(kind: PrefixOperatorKind) -> Option<UnaryOp> {
  match kind {
    PrefixOperatorKind::Neg => Some(UnaryOp::Neg),
    PrefixOperatorKind::Not => Some(UnaryOp::Not),
    _ => None,
  }
}

/// Converts a parser binary operator kind to the model's [`BinaryOp`].
fn binary_op(kind: BinaryOperatorKind) -> Option<BinaryOp> {
  match kind {
    BinaryOperatorKind::Mul => Some(BinaryOp::Mul),
    BinaryOperatorKind::Div => Some(BinaryOp::Div),
    BinaryOperatorKind::Rem => Some(BinaryOp::Rem),
    BinaryOperatorKind::Add => Some(BinaryOp::Add),
    BinaryOperatorKind::Sub => Some(BinaryOp::Sub),
    BinaryOperatorKind::Shl => Some(BinaryOp::Shl),
    BinaryOperatorKind::Shr => Some(BinaryOp::Shr),
    BinaryOperatorKind::BitAnd => Some(BinaryOp::BitAnd),
    BinaryOperatorKind::BitXor => Some(BinaryOp::BitXor),
    BinaryOperatorKind::BitOr => Some(BinaryOp::BitOr),
    _ => None,
  }
}

/// Whether `expr` satisfies the `Expression` terms contract and uses only operators known to this
/// lowering.
fn known_expression<S>(expr: &Expression<S>) -> bool {
  let ops = expr.operators();
  if ops.is_empty() || ops.len() != expr.operands().len() {
    return false;
  }
  if ops[0].binary().is_some() {
    return false;
  }
  for (idx, term) in ops.iter().enumerate() {
    if idx > 0 {
      let Some(bin) = term.binary() else {
        return false;
      };
      if binary_op(bin.kind()).is_none() {
        return false;
      }
    }
    for prefix in term.prefixes() {
      if unary_op(prefix.kind()).is_none() {
        return false;
      }
    }
  }
  true
}

/// Precedence-resolves the flat `expr` into `arena` using `tokora::pratt::PrattResolver` with an
/// explicit heap stack, folding a single prefix `-` directly before a number literal (with or
/// without parentheses, DC12) into the operand. Returns the root index in `arena`.
fn resolve_expression<'v, S>(expr: &'v Expression<S>, arena: &mut Vec<ExprNode<'v, S>>) -> u32 {
  type Reduction = PrattReduction<
    u32,
    (UnaryOp, SimpleSpan),
    (BinaryOp, SimpleSpan),
    Infallible,
    Infallible,
    (),
    u8,
  >;

  type Resolver = PrattResolver<
    u32,
    (UnaryOp, SimpleSpan),
    (BinaryOp, SimpleSpan),
    Infallible,
    Infallible,
    (),
    u8,
    Vec<PrattFrame<u32, (UnaryOp, SimpleSpan), (BinaryOp, SimpleSpan), Infallible, Infallible, u8>>,
  >;

  fn reduce<S>(reduction: Reduction, arena: &mut Vec<ExprNode<'_, S>>) -> u32 {
    match reduction {
      PrattReduction::Prefix(prefix) => {
        let (operand, op) = prefix.into_components();
        let (op, operator) = op.into_data();
        let span = SimpleSpan::new(operator.start(), arena[operand as usize].span().end());
        let idx = dense(arena.len());
        arena.push(ExprNode::Unary {
          op,
          operator,
          operand,
          span,
        });
        idx
      }
      PrattReduction::Infix(infix) => {
        let (left, right, op) = infix.into_components();
        let (op, operator) = match op.into_data() {
          PrattInfix::Left(pair) => pair,
          PrattInfix::Right(never) | PrattInfix::Neither(never) => match never {},
        };
        let span = SimpleSpan::new(
          arena[left as usize].span().start(),
          arena[right as usize].span().end(),
        );
        let idx = dense(arena.len());
        arena.push(ExprNode::Binary {
          op,
          operator,
          left,
          right,
          span,
        });
        idx
      }
      PrattReduction::Postfix(_) => unreachable!("no postfix operators are offered"),
    }
  }

  let mut resolver: Resolver = PrattResolver::with_stack(Vec::new());
  for (ops, operand) in expr.terms() {
    if let Some(bin) = ops.binary() {
      let op = binary_op(bin.kind()).expect("checked by known_expression");
      let power = bin.kind().binding_power();
      let rhs = PrattRHS::Infix(Precedenced::new(PrattInfix::Left(()), power));
      loop {
        match resolver.offer(&rhs) {
          PrattOffer::Take => break,
          PrattOffer::Reduce => {
            resolver
              .close()
              .expect("closing a pending operator in Operator phase");
            match resolver.poll() {
              PrattPoll::Reduce(reduction) => {
                let reduced = reduce(reduction, arena);
                resolver
                  .handle_reduced(reduced)
                  .expect("returning reduced value in Reducing phase");
              }
              _ => unreachable!("close with a pending operator owes a reduction"),
            }
          }
          PrattOffer::Decline | PrattOffer::Chain => {
            unreachable!("binary powers are >= 1 and left-associative")
          }
        }
      }
      resolver
        .handle_infix(Precedenced::new(PrattInfix::Left((op, *bin.span())), power))
        .expect("offer returned Take");
    }
    let prefixes = ops.prefixes();
    let folded_neg = if folds_sign(ops, operand) {
      prefixes.last()
    } else {
      None
    };
    let emit_prefixes = if folded_neg.is_some() {
      &prefixes[..prefixes.len() - 1]
    } else {
      prefixes
    };
    for prefix in emit_prefixes {
      let op = unary_op(prefix.kind()).expect("checked by known_expression");
      let power = prefix.kind().binding_power();
      resolver
        .handle_prefix(Precedenced::new((op, *prefix.span()), power))
        .expect("prefix accepted in Term phase");
    }
    let span = match folded_neg {
      Some(neg) => SimpleSpan::new(neg.span().start(), operand.as_span().end()),
      None => *operand.as_span(),
    };
    let idx = dense(arena.len());
    arena.push(ExprNode::Operand {
      value: operand,
      span,
      negated: folded_neg.is_some(),
    });
    resolver
      .handle_operand(idx)
      .expect("operand accepted in Term phase");
  }
  resolver
    .finish()
    .expect("expression ends in Operator phase");
  loop {
    match resolver.poll() {
      PrattPoll::Reduce(reduction) => {
        let reduced = reduce(reduction, arena);
        resolver
          .handle_reduced(reduced)
          .expect("returning reduced value in Reducing phase");
      }
      PrattPoll::Done(root) => return root,
      _ => unreachable!("finish produces only Reduce then Done"),
    }
  }
}

/// How many literals and operator applications `value` writes, itself and each value nested in it,
/// as `Lowering::value` reads them, a map's entry being its key and its value: `None` when they
/// are more than `cap`. It walks no further than past `cap` nodes, counting in `u64` so that
/// `cap = u32::MAX` cannot overflow, with an explicit stack of the values it is inside, each with
/// its place among what it holds, so it holds no more than the nesting the parser admitted.
fn literals<S>(value: &ConstInputValue<S>, cap: u32) -> Option<u32> {
  if cap == 0 {
    return None;
  }
  let cap = u64::from(cap);
  let mut count: u64 = 0;
  let mut inside: Vec<(&ConstInputValue<S>, usize)> = Vec::new();
  let first = unwrap_transparent(value);
  if let ConstInputValue::Expression(expr) = first {
    if !known_expression(expr) {
      return Some(1);
    }
    inside.push((first, 0));
  } else {
    count = 1;
    inside.push((first, 0));
  }
  while let Some(&(holder, next)) = inside.last() {
    if let ConstInputValue::Expression(expr) = holder {
      let Some(ops) = expr.operators().get(next) else {
        inside.pop();
        continue;
      };
      let operand = &expr.operands()[next];
      if let Some(frame) = inside.last_mut() {
        frame.1 = next.saturating_add(1);
      }
      let folded = usize::from(folds_sign(ops, operand));
      let op_nodes = u64::from(ops.binary().is_some())
        .saturating_add((ops.prefixes().len().saturating_sub(folded)) as u64);
      count = count.saturating_add(op_nodes);
      if count > cap {
        return None;
      }
      let inner = unwrap_transparent(operand);
      if let ConstInputValue::Expression(inner_expr) = inner {
        if !known_expression(inner_expr) {
          count = count.saturating_add(1);
          if count > cap {
            return None;
          }
        } else {
          inside.push((inner, 0));
        }
      } else {
        count = count.saturating_add(1);
        if count > cap {
          return None;
        }
        inside.push((inner, 0));
      }
      continue;
    }
    let Some(child) = held(holder, next) else {
      inside.pop();
      continue;
    };
    if let Some(frame) = inside.last_mut() {
      frame.1 = next.saturating_add(1);
    }
    let inner = unwrap_transparent(child);
    if let ConstInputValue::Expression(inner_expr) = inner {
      if !known_expression(inner_expr) {
        count = count.saturating_add(1);
        if count > cap {
          return None;
        }
      } else {
        inside.push((inner, 0));
      }
    } else {
      count = count.saturating_add(1);
      if count > cap {
        return None;
      }
      inside.push((inner, 0));
    }
  }
  u32::try_from(count).ok()
}

/// The value at `index` among those `value` holds, in the order `Lowering::value` reads them: a
/// list's and a set's elements, a map's entries each its key and then its value, an object's
/// fields' values, a typed object among them, each in written order, and a typed value's one value.
/// `None` past the last, and for a value that holds none.
fn held<S>(value: &ConstInputValue<S>, index: usize) -> Option<&ConstInputValue<S>> {
  match value {
    ConstInputValue::List(list) => list.values().get(index),
    ConstInputValue::Set(set) => set.values().get(index),
    ConstInputValue::Map(map) => {
      let entry = map.entries().get(index / 2)?;
      Some(if index % 2 == 1 {
        entry.value()
      } else {
        entry.key()
      })
    }
    ConstInputValue::Object(object) => {
      let field = object.fields().get(index)?;
      Some(field.value())
    }
    ConstInputValue::Typed(typed) => (index == 0).then(|| typed.value()),
    ConstInputValue::TypedObject(typed) => {
      let field = typed.fields().get(index)?;
      Some(field.value())
    }
    ConstInputValue::Boolean(_)
    | ConstInputValue::String(_)
    | ConstInputValue::Float(_)
    | ConstInputValue::Int(_)
    | ConstInputValue::Enum(_)
    | ConstInputValue::Null(_)
    | ConstInputValue::Char(_)
    | ConstInputValue::Block(_)
    | ConstInputValue::Paren(_)
    | ConstInputValue::Bytes(_)
    | ConstInputValue::Id(_)
    | ConstInputValue::Expression(_) => None,
  }
}

/// Queues what the written type `ty`, lowered as `id`, nests: its element, or its arguments, which
/// are gathered from `from` on.
fn nested<'t, S>(ty: &'t Type<S>, id: TypeExprId, from: usize, pending: &mut Vec<Pending<'t, S>>) {
  match ty {
    Type::List(list) => pending.push(Pending::Type(PendingType {
      ty: list.ty(),
      list: Some(id),
    })),
    Type::Path(path) => {
      if let Some(generics) = path.type_generics() {
        pending.push(Pending::Args(PendingArgs {
          occurrence: id,
          from,
        }));
        // Popped first to last.
        for argument in generics.params().iter().rev() {
          pending.push(Pending::Type(PendingType {
            ty: argument,
            list: None,
          }));
        }
      }
    }
  }
}

/// The keyword an extension of a definition of `kind` is written with.
fn keyword_of(kind: DefKind) -> &'static str {
  match kind {
    DefKind::Scalar => "scalar",
    DefKind::Object => "type",
    DefKind::Interface => "interface",
    DefKind::Union => "union",
    DefKind::Enum => "enum",
    DefKind::InputObject => "input",
    DefKind::Directive => "directive",
    DefKind::Constant => "const",
    DefKind::Alias => "type",
  }
}

/// A definition of `kind`, as a message names it.
fn noun_of(kind: DefKind) -> &'static str {
  match kind {
    DefKind::Scalar => "a scalar",
    DefKind::Object => "an object type",
    DefKind::Interface => "an interface",
    DefKind::Union => "a union",
    DefKind::Enum => "an enum",
    DefKind::InputObject => "an input object",
    DefKind::Directive => "a directive",
    DefKind::Constant => "a constant",
    DefKind::Alias => "a type alias",
  }
}

/// Where the schema item whose node spans `node`, in the source `source`, writes its first keyword:
/// the parser starts a schema definition's node at its `schema` and a schema extension's at its
/// `extend`, and each is six bytes.
fn keyword(source: u32, node: SimpleSpan) -> Location {
  let start = node.start();
  Location::new(
    source,
    SimpleSpan::new(start, start.saturating_add(KEYWORD).min(node.end())),
  )
}

/// The model's directive location for `location`, as a directive definition writes it.
fn directive_location(location: &ast::Location) -> DirectiveLocation {
  match location {
    ast::Location::Executable(executable) => match executable {
      ExecutableDirectiveLocation::Query(_) => DirectiveLocation::Query,
      ExecutableDirectiveLocation::Mutation(_) => DirectiveLocation::Mutation,
      ExecutableDirectiveLocation::Subscription(_) => DirectiveLocation::Subscription,
      ExecutableDirectiveLocation::Field(_) => DirectiveLocation::Field,
      ExecutableDirectiveLocation::FragmentDefinition(_) => DirectiveLocation::FragmentDefinition,
      ExecutableDirectiveLocation::FragmentSpread(_) => DirectiveLocation::FragmentSpread,
      ExecutableDirectiveLocation::InlineFragment(_) => DirectiveLocation::InlineFragment,
      ExecutableDirectiveLocation::VariableDefinition(_) => DirectiveLocation::VariableDefinition,
    },
    ast::Location::TypeSystem(system) => match system {
      TypeSystemDirectiveLocation::Schema(_) => DirectiveLocation::Schema,
      TypeSystemDirectiveLocation::Scalar(_) => DirectiveLocation::Scalar,
      TypeSystemDirectiveLocation::Object(_) => DirectiveLocation::Object,
      TypeSystemDirectiveLocation::FieldDefinition(_) => DirectiveLocation::FieldDefinition,
      TypeSystemDirectiveLocation::ArgumentDefinition(_) => DirectiveLocation::ArgumentDefinition,
      TypeSystemDirectiveLocation::Interface(_) => DirectiveLocation::Interface,
      TypeSystemDirectiveLocation::Union(_) => DirectiveLocation::Union,
      TypeSystemDirectiveLocation::Enum(_) => DirectiveLocation::Enum,
      TypeSystemDirectiveLocation::EnumValue(_) => DirectiveLocation::EnumValue,
      TypeSystemDirectiveLocation::InputObject(_) => DirectiveLocation::InputObject,
      TypeSystemDirectiveLocation::InputFieldDefinition(_) => {
        DirectiveLocation::InputFieldDefinition
      }
      TypeSystemDirectiveLocation::DirectiveDefinition(_) => DirectiveLocation::DirectiveDefinition,
    },
  }
}
