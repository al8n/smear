//! `CodegenOptions`: every switch of a generation run, held as plain values and text, so that
//! options cross threads.

use std::{
  collections::BTreeMap,
  sync::{Arc, Mutex, PoisonError},
};

use proc_macro2::Span;
use quote::ToTokens;
use smear_compiler::graphqlx::{Collection, Tier};
use syn::{
  Attribute, ExprPath, Ident, Path, Type,
  parse::{Parse, Parser},
};
use tokora::diagnostic::Code;

use crate::{
  ExternPackage,
  fragment::{self, Fragment},
  keyword::{self, Names},
  kinds::is_serde_derive,
};

/// The base's switches for one run: where its directives come from, the names of the tree's
/// runtime paths and scope marker, its tier, the waived codes and the derives (design §11, §12).
///
/// Every switch is a runtime option, never a Cargo feature, so that two downstreams that generate
/// in one build cannot change each other's output (design §12).
///
/// Each value is held as text or as a plain value, and a getter hands out a parsed one, so the
/// options are `Send` and `Sync`, which `syn`'s own types are not.
///
/// Options whose base names differ from those the analysis was built with read no `@rust`.
#[derive(Clone, Debug)]
pub struct CodegenOptions {
  base_form: BaseForm,
  base_names: BaseNames,
  /// An identifier, printed.
  scope: String,
  /// A path, printed.
  vitrina: String,
  tier: Option<Tier>,
  waived: Vec<Code>,
  extern_packages: Vec<ExternPackage>,
  derives: Derives,
  interfaces: InterfaceOptions,
  arguments: Option<ArgumentOptions>,
  span_table: bool,
  defined_at: bool,
  type_facts: Vec<TypeFacts>,
  default_impls: bool,
  schema_defaults: bool,
  display: bool,
  serde: Option<SerdeOptions>,
  default_directive_read: bool,
}

impl CodegenOptions {
  /// The design's defaults: the base as a package of its own named `codegen`, the scope marker
  /// `Scope`, vitrina at `::vitrina`, the tree's tier read off what it emits, no code waived, no
  /// package stated, design §11's derives, a span table, and on each item where it is defined.
  pub fn new() -> Self {
    Self {
      base_form: BaseForm::Package,
      base_names: BaseNames::new(),
      scope: String::from("Scope"),
      vitrina: String::from("::vitrina"),
      tier: None,
      waived: Vec::new(),
      extern_packages: Vec::new(),
      derives: Derives::new(),
      interfaces: InterfaceOptions::new(),
      arguments: None,
      span_table: true,
      defined_at: true,
      type_facts: Vec::new(),
      default_impls: false,
      schema_defaults: false,
      display: false,
      serde: None,
      default_directive_read: true,
    }
  }

  /// Whether the base's directives reach a schema as a package of their own or as one more file of
  /// the root package (design §2.4).
  #[inline]
  pub const fn base_form(&self) -> BaseForm {
    self.base_form
  }

  /// The same options, with the base reaching a schema in `form`.
  #[must_use]
  pub fn with_base_form(mut self, form: BaseForm) -> Self {
    self.base_form = form;
    self
  }

  /// The names of the base's package, its file and the definitions it holds.
  #[inline]
  pub const fn base_names(&self) -> &BaseNames {
    &self.base_names
  }

  /// Whether [`build::Schema`](crate::build::Schema) names the base's `@default` to the analysis, so
  /// that `@default(value: …)` on a field of an object or an interface is the field's default, as
  /// `= …` is. On unless it is turned off, and then each `@default` is
  /// `smear::codegen::unsupported`. So is one in the File form whose file
  /// [`BaseNames::with_file`] puts in a module: the analysis reads a directive of a root module.
  #[inline]
  pub const fn reads_default_directive(&self) -> bool {
    self.default_directive_read
  }

  /// The same options, with the base's `@default` read as a field's default or not.
  #[must_use]
  pub fn with_default_directive_read(mut self, read: bool) -> Self {
    self.default_directive_read = read;
    self
  }

  /// The same options, with the base's definitions under `names`.
  #[must_use]
  pub fn with_base_names(mut self, names: BaseNames) -> Self {
    self.base_names = names;
    self
  }

  /// The name of the tree's scope marker, `pub enum Scope {}`, which every tree defines in its root
  /// module (design §5.4, §10.1).
  pub fn scope(&self) -> Ident {
    reparse(&self.scope)
  }

  /// The same options, with the scope marker named `name`, which may be raw, `r#type`.
  ///
  /// # Panics
  ///
  /// If `name` does not parse back from its text as an identifier: a keyword that
  /// `Ident::new` made, which no item can be named. Or if it is `gen`, a keyword of Rust 2024, the
  /// output's edition, which syn reads as an identifier. Write it raw.
  #[must_use]
  pub fn with_scope(mut self, name: Ident) -> Self {
    self.scope = printed(&name, "the scope marker's name");
    self
  }

  /// The path through which the output reaches vitrina's runtime: `::vitrina`, the crate path of
  /// every model the base builds (design §5.6).
  pub fn vitrina(&self) -> Path {
    reparse(&self.vitrina)
  }

  /// The same options, with vitrina's runtime reached through `path`.
  ///
  /// # Panics
  ///
  /// If `path` does not parse back from its text as a path: one with a segment that no source can
  /// spell, a keyword that `Ident::new` made. Or if a segment is `gen`, a keyword of Rust 2024 that
  /// syn reads as an identifier, written bare.
  #[must_use]
  pub fn with_vitrina(mut self, path: Path) -> Self {
    self.vitrina = printed(&path, "vitrina's path");
    self
  }

  /// The tier the tree's heap types are written for, when it is overridden; `None` reads it off
  /// the definitions the tree emits (design §5.6).
  #[inline]
  pub const fn tier(&self) -> Option<Tier> {
    self.tier
  }

  /// The same options, with the tree's tier overridden by `tier`, or read off what the tree emits
  /// when `tier` is `None`.
  #[must_use]
  pub fn with_tier(mut self, tier: Option<Tier>) -> Self {
    self.tier = tier;
    self
  }

  /// The codes of the analysis's errors that this run waives (design §2.2).
  ///
  /// A waiver is honoured only for a code of smear-codegen's waivable class: a code whose refusal
  /// keeps in the model what it refuses, so that generating past it drops nothing in silence, and
  /// that refuses what smear-codegen can write, so that the waiver can buy a file. An error of any
  /// other code stops the run whether it is waived or not, and the
  /// `smear::codegen::analysis-not-ok` it makes says so.
  #[inline]
  pub fn waived(&self) -> &[Code] {
    &self.waived
  }

  /// The same options, waiving `codes` in place of the codes waived before.
  #[must_use]
  pub fn with_waived(mut self, codes: impl IntoIterator<Item = Code>) -> Self {
    self.waived = codes.into_iter().collect();
    self
  }

  /// The packages whose items one crate holds for every other: a supplied one's, which this run
  /// names and does not write, or the root's own, which it writes in the form others read.
  #[inline]
  pub fn extern_packages(&self) -> &[ExternPackage] {
    &self.extern_packages
  }

  /// The same options, stating `packages` in place of those stated before.
  ///
  /// A package the program does not have, one of smear's own, and one stated at two paths are each
  /// `smear::codegen::model-error`.
  #[must_use]
  pub fn with_extern_packages(mut self, packages: impl IntoIterator<Item = ExternPackage>) -> Self {
    self.extern_packages = packages.into_iter().collect();
    self
  }

  /// The derives of each kind of item (design §11).
  #[inline]
  pub const fn derives(&self) -> &Derives {
    &self.derives
  }

  /// The same options, with `derives`.
  #[must_use]
  pub fn with_derives(mut self, derives: Derives) -> Self {
    self.derives = derives;
    self
  }

  /// What the base writes for an interface beside its trait.
  #[inline]
  pub const fn interfaces(&self) -> &InterfaceOptions {
    &self.interfaces
  }

  /// The same options, with `interfaces`.
  #[must_use]
  pub fn with_interfaces(mut self, interfaces: InterfaceOptions) -> Self {
    self.interfaces = interfaces;
    self
  }

  /// What the options say of the structs of fields' arguments. `None` when they say nothing: a plugin
  /// may still turn these on, so ask [`GenCx::arguments_path`](crate::GenCx::arguments_path) whether
  /// a field has one.
  #[inline]
  pub const fn arguments(&self) -> Option<&ArgumentOptions> {
    self.arguments.as_ref()
  }

  /// The same options, writing a struct for the arguments of each field as `arguments` says, or not at
  /// all.
  ///
  /// Each object and each interface that a run writes has one for each of its fields with arguments, one
  /// that the run's plan leaves out too. It is built as an input object of those fields is. An argument
  /// that names a type parameter of the type is `smear::codegen::unsupported` in this release. A plugin that
  /// answers [`needs_arguments`](crate::Plugin::needs_arguments) turns these on by itself.
  #[must_use]
  pub fn with_arguments(mut self, arguments: Option<ArgumentOptions>) -> Self {
    self.arguments = arguments;
    self
  }

  /// Whether a run that writes a file also answers its [`SpanTable`](crate::SpanTable), which the
  /// build helper writes beside the file.
  #[inline]
  pub const fn span_table(&self) -> bool {
    self.span_table
  }

  /// The same options, answering a span table or not.
  #[must_use]
  pub fn with_span_table(mut self, span_table: bool) -> Self {
    self.span_table = span_table;
    self
  }

  /// Whether each item the base makes for a definition ends its docs with where the schema defines
  /// it.
  #[inline]
  pub const fn defined_at(&self) -> bool {
    self.defined_at
  }

  /// The same options, saying on each item where it is defined or not.
  #[must_use]
  pub fn with_defined_at(mut self, defined_at: bool) -> Self {
    self.defined_at = defined_at;
    self
  }

  /// What the Rust API says of Rust types, beside what the schema's `@rust` says of them.
  #[inline]
  pub fn type_facts(&self) -> &[TypeFacts] {
    &self.type_facts
  }

  /// The same options, with `facts` in place of the facts stated before. Two that differ for one
  /// Rust type, or that differ from the schema's, the plan's or the base's, are
  /// `smear::codegen::fact-conflict`.
  #[must_use]
  pub fn with_type_facts(mut self, facts: impl IntoIterator<Item = TypeFacts>) -> Self {
    self.type_facts = facts.into_iter().collect();
    self
  }

  /// Whether each generated type that has a default in the schema implements `Default`, with that
  /// default: a struct each of whose fields has one, its own or its type's, and an enum, an
  /// interface's value enum and a union with no type parameter whose definitions write one. Off unless set.
  ///
  /// With it off, a type's default shows where a value of the schema leans on it, and nowhere else. A
  /// struct's is a call of its `Default`, so a value that leans on one is then
  /// `smear::codegen::unlowered-value`.
  #[inline]
  pub const fn default_impls(&self) -> bool {
    self.default_impls
  }

  /// The same options, writing those impls or not.
  #[must_use]
  pub fn with_default_impls(mut self, default_impls: bool) -> Self {
    self.default_impls = default_impls;
    self
  }

  /// Whether a field with a default gets `default_<field>()`, and `DEFAULT_<FIELD>` when the value
  /// is `const`, which `new` then calls. Off unless set.
  #[inline]
  pub const fn schema_defaults(&self) -> bool {
    self.schema_defaults
  }

  /// The same options, writing those functions and constants or not.
  #[must_use]
  pub fn with_schema_defaults(mut self, schema_defaults: bool) -> Self {
    self.schema_defaults = schema_defaults;
    self
  }

  /// Whether each enum implements `Display`, `FromStr` and `TryFrom<&str>` over the schema's value
  /// names, and has `try_from_str`. Off unless set.
  #[inline]
  pub const fn display(&self) -> bool {
    self.display
  }

  /// The same options, writing those or not.
  #[must_use]
  pub fn with_display(mut self, display: bool) -> Self {
    self.display = display;
    self
  }

  /// How the output reads and writes serde's formats, when it derives serde's traits. `None` unless
  /// set.
  #[inline]
  pub const fn serde(&self) -> Option<&SerdeOptions> {
    self.serde.as_ref()
  }

  /// The same options, deriving serde's traits as `serde` says, or not at all.
  #[must_use]
  pub fn with_serde(mut self, serde: Option<SerdeOptions>) -> Self {
    self.serde = serde;
    self
  }

  /// The derives of an item of `kind`: those [`derives`](Self::derives) holds, and serde's that
  /// [`serde`](Self::serde) asks for and the list does not hold already.
  pub(crate) fn derives_of(&self, kind: DeriveKind) -> Vec<Path> {
    let mut derives = match kind {
      DeriveKind::Struct => self.derives.structs(),
      DeriveKind::UnitEnum => self.derives.unit_enums(),
      DeriveKind::ValueEnum => self.derives.value_enums(),
    };
    if let Some(serde) = &self.serde {
      let path = serde.path();
      for (on, name) in [
        (serde.serialize(), "Serialize"),
        (serde.deserialize(), "Deserialize"),
      ] {
        if on {
          let name = Ident::new(name, Span::call_site());
          let written: Path = syn::parse_quote!(#path::#name);
          if !derives
            .iter()
            .any(|derive| *derive == written || is_serde_derive(derive, &name.to_string()))
          {
            derives.push(written);
          }
        }
      }
    }
    derives
  }
}

/// Which list of derives an item takes.
#[derive(Clone, Copy)]
pub(crate) enum DeriveKind {
  /// A struct's.
  Struct,
  /// A unit enum's.
  UnitEnum,
  /// A value enum's: a `@oneOf`'s, a union's and an interface's.
  ValueEnum,
}

/// How the output reads and writes serde's formats.
///
/// Every name is the schema's: a field, a variant and the `__typename` of a union are written as the
/// schema writes them, whatever Rust calls them. An absent value is written as `null`. A field of an
/// input, or an argument, that has a default in the schema reads a missing value as it; a field of an
/// object does not, since there a missing value means null or not selected.
///
/// A union of objects and an interface's value enum are told by `__typename`, so each holds objects of
/// different schema names. A union with an input object among its members is written as the OneOf
/// input object it stands for: one key, which
/// [`union_member_key`](smear_compiler::graphqlx::union_member_key) answers, and its value. Any other
/// union is refused. A union is checked on its members as the schema
/// writes them: a `union_member` hook that changes a variant's payload is not checked again, and the
/// tag, and the map it stands in, are then the hook's to keep right.
///
/// A map keyed by an integer or a `bool`, inside a union or an interface, does not read back from
/// JSON.
///
/// The including crate turns on serde's feature `derive`, packvec's `serde`, and vitrina's `serde_1`
/// for a `Presence` field.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SerdeOptions {
  serialize: bool,
  deserialize: bool,
  /// A path, printed.
  path: String,
}

impl SerdeOptions {
  /// Both traits, from `::serde`.
  pub fn new() -> Self {
    Self {
      serialize: true,
      deserialize: true,
      path: String::from("::serde"),
    }
  }

  /// Whether the items derive `Serialize`.
  #[inline]
  pub const fn serialize(&self) -> bool {
    self.serialize
  }

  /// The same options, deriving `Serialize` or not.
  #[must_use]
  pub const fn with_serialize(mut self, on: bool) -> Self {
    self.serialize = on;
    self
  }

  /// Whether the items derive `Deserialize`.
  #[inline]
  pub const fn deserialize(&self) -> bool {
    self.deserialize
  }

  /// The same options, deriving `Deserialize` or not.
  #[must_use]
  pub const fn with_deserialize(mut self, on: bool) -> Self {
    self.deserialize = on;
    self
  }

  /// The path the output reaches serde by.
  pub fn path(&self) -> Path {
    reparse(&self.path)
  }

  /// The same options, with serde reached through `path`. Any but `::serde` is written as
  /// `#[serde(crate = "…")]` on each item.
  ///
  /// # Panics
  ///
  /// As [`CodegenOptions::with_vitrina`] does.
  #[must_use]
  pub fn with_path(mut self, path: Path) -> Self {
    self.path = printed(&path, "serde's path");
    self
  }
}

impl Default for SerdeOptions {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

impl Default for CodegenOptions {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

/// What the generator should know about one Rust type, given in Rust: what `@rust` says beside an
/// `@extern`, and two facts that no directive states, `Default` and a field's attributes.
///
/// A fact belongs to the Rust type, and holds at every position of the tree that has it, whatever
/// scalar the schema wrote there.
///
/// Each setter takes Rust text, and reads it as [`fragment::parse`](crate::fragment::parse) does.
///
/// # Panics
///
/// Every setter that takes text panics on text of more than
/// [`fragment::LIMIT`](crate::fragment::LIMIT) bytes, on text that does not parse, and on a keyword
/// of Rust 2024 written bare.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TypeFacts {
  /// The type, or the bare path of a generic one.
  pub(crate) ty: String,
  /// The count of type arguments of a generic type.
  pub(crate) args: Option<usize>,
  /// The view, the function that makes it, and whether that is a `const fn`.
  pub(crate) view: Option<(String, String, bool)>,
  pub(crate) copy: bool,
  /// The literal constructor, and whether it is a `const fn`.
  pub(crate) literal: Option<(String, bool)>,
  pub(crate) collection: Option<Collection>,
  pub(crate) default: bool,
  pub(crate) field_attrs: Vec<String>,
}

impl TypeFacts {
  /// Facts of the Rust type `ty`: `jiff::Timestamp`, `Vec<u8>`.
  ///
  /// # Panics
  ///
  /// As the type's docs say.
  pub fn of(ty: &str) -> Self {
    Self::empty(checked::<Type>(ty, "of"), None)
  }

  /// Facts of the generic Rust type at `path`, `smallvec::SmallVec`, with any `args` type
  /// arguments.
  ///
  /// # Panics
  ///
  /// If `path` has arguments of its own, if `args` is zero, and as the type's docs say.
  pub fn of_generic(path: &str, args: usize) -> Self {
    let checked = checked::<Path>(path, "of_generic");
    let bare: Path = reparse(&checked);
    assert!(
      bare
        .segments
        .iter()
        .all(|segment| segment.arguments.is_none()),
      "`TypeFacts::of_generic({path:?})`: a generic type is named by its bare path"
    );
    assert!(
      args > 0,
      "`TypeFacts::of_generic({path:?}, 0)`: a type with no argument is `TypeFacts::of`'s"
    );
    Self::empty(checked, Some(args))
  }

  fn empty(ty: String, args: Option<usize>) -> Self {
    Self {
      ty,
      args,
      view: None,
      copy: false,
      literal: None,
      collection: None,
      default: false,
      field_attrs: Vec::new(),
    }
  }

  /// The same facts, of a type that views as `view` through the function at `via`.
  ///
  /// # Panics
  ///
  /// After [`of_generic`](Self::of_generic), whose view this release does not read; after
  /// [`with_copy`](Self::with_copy); and as the type's docs say.
  #[must_use]
  pub fn with_view(self, view: &str, via: &str) -> Self {
    self.viewed(view, via, false, "with_view")
  }

  /// [`with_view`](Self::with_view), through a function that is a `const fn`.
  ///
  /// # Panics
  ///
  /// As [`with_view`](Self::with_view) does.
  #[must_use]
  pub fn with_const_view(self, view: &str, via: &str) -> Self {
    self.viewed(view, via, true, "with_const_view")
  }

  fn viewed(mut self, view: &str, via: &str, is_const: bool, setter: &str) -> Self {
    assert!(
      self.args.is_none(),
      "`TypeFacts::{setter}({view:?}, {via:?})`: a view of a generic type is not read by this \
       release"
    );
    assert!(
      !self.copy,
      "`TypeFacts::{setter}({view:?}, {via:?})`: `{}` views by copy already",
      self.ty
    );
    self.view = Some((
      checked::<Type>(view, setter),
      checked::<ExprPath>(via, setter),
      is_const,
    ));
    self
  }

  /// The same facts, of a type that is `Copy`, and views by value.
  ///
  /// # Panics
  ///
  /// After [`with_view`](Self::with_view) or [`with_const_view`](Self::with_const_view): a type
  /// views in one way.
  #[must_use]
  pub fn with_copy(mut self) -> Self {
    assert!(
      self.view.is_none(),
      "`TypeFacts::with_copy`: `{}` views through a function already",
      self.ty
    );
    self.copy = true;
    self
  }

  /// The same facts, of a type whose literal constructor, a `fn(&str) -> T` that returns the value
  /// or panics, is at `path`. It panics when `new` runs.
  ///
  /// # Panics
  ///
  /// As the type's docs say.
  #[must_use]
  pub fn with_literal(mut self, path: &str) -> Self {
    self.literal = Some((checked::<ExprPath>(path, "with_literal"), false));
    self
  }

  /// [`with_literal`](Self::with_literal), with a `const fn`, which panics when the crate is built.
  ///
  /// # Panics
  ///
  /// As the type's docs say.
  #[must_use]
  pub fn with_const_literal(mut self, path: &str) -> Self {
    self.literal = Some((checked::<ExprPath>(path, "with_const_literal"), true));
    self
  }

  /// The same facts, of a type that implements vitrina's `Mapping` or `Set`, so that a non-null
  /// field of it is `map`- or `set`-shaped.
  ///
  /// It says nothing of a schema's literal. An empty one at such a type, or at any map or set that is no
  /// B-tree, is `Default::default()`, and another one is `FromIterator::from_iter`: a type without them
  /// takes no such default.
  #[must_use]
  pub const fn with_collection(mut self, collection: Collection) -> Self {
    self.collection = Some(collection);
    self
  }

  /// The type implements `Default`: a field of it gains `clear_x`, `without_x` and `take_x`.
  #[must_use]
  pub const fn with_default(mut self) -> Self {
    self.default = true;
    self
  }

  /// An attribute on each field of the type, nullable or not: `#[sqlx(json)]`. One that differs
  /// for a nullable field, as `#[serde(with = "…")]` does, is the
  /// [`Generator::field`](crate::Generator::field) hook's to write.
  ///
  /// # Panics
  ///
  /// If `attr` is not one outer attribute, and as the type's docs say.
  #[must_use]
  pub fn with_field_attr(mut self, attr: &str) -> Self {
    assert!(
      attr.len() <= fragment::LIMIT,
      "`TypeFacts::with_field_attr`: the attribute holds {} bytes, past the {} a Rust fragment may \
       hold",
      attr.len(),
      fragment::LIMIT
    );
    let parsed = Attribute::parse_outer
      .parse_str(attr)
      .unwrap_or_else(|error| panic!("`TypeFacts::with_field_attr({attr:?})`: {error}"));
    let [one] = parsed.as_slice() else {
      panic!("`TypeFacts::with_field_attr({attr:?})`: it is not one outer attribute");
    };
    if let Some(bare) = keyword::bare(one) {
      panic!(
        "`TypeFacts::with_field_attr({attr:?})`: it names `{}`, a keyword of Rust 2024: {}",
        bare.word(),
        bare.advice()
      );
    }
    self.field_attrs.push(attr.to_owned());
    self
  }
}

/// `text`, which the setter `setter` of [`TypeFacts`] was given, once it parses as a `T` through
/// the one door of a Rust fragment.
///
/// # Panics
///
/// If it does not.
fn checked<T: Fragment>(text: &str, setter: &str) -> String {
  if let Err(refused) = fragment::parse::<T>(text) {
    panic!("`TypeFacts::{setter}({text:?})`: {refused}");
  }
  text.to_owned()
}

/// `CodegenOptions` is its own `AsRef`, so that the base's own generator, `Base`, holds it as its
/// `Generator::Options`: std has no reflexive `AsRef`.
impl AsRef<CodegenOptions> for CodegenOptions {
  #[inline]
  fn as_ref(&self) -> &CodegenOptions {
    self
  }
}

/// How the base's directives reach a schema (design §2.4).
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub enum BaseForm {
  /// A package of its own, `codegen`, `Flat` and `Alloc`, which every given package declares:
  /// GraphQLx's form.
  #[default]
  Package,
  /// One more file of the root package, `codegen.graphqlx`: GraphQL's form, which has no package
  /// but the root.
  ///
  /// The base's text then joins the root package, so a tier rule that judges metadata
  /// ([`Options::with_judged_metadata`](crate::graphqlx::Options::with_judged_metadata)) judges
  /// its arguments, each `^::alloc::string` or `^::core::bool`, against the root's tier: a root
  /// below `Alloc` takes the Package form there.
  File,
}

/// The names of the base's package, its file, and the definitions it holds, each renameable so
/// that a schema which already has one of them keeps it (design §2.4, §9).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BaseNames {
  package: String,
  file: String,
  rust: String,
  default: String,
  default_literal: String,
  /// The base's text under these names, asked again by each setter that changes one it holds. One
  /// allocation that all options of the same names share: its address is the injection's identity,
  /// which a build binds and `generate` finds again.
  text: Arc<str>,
}

impl BaseNames {
  /// The design's names: the package `codegen`, the file `codegen.graphqlx`, the directives `@rust`
  /// and `@default`, and the scalar `DefaultLiteral`.
  pub fn new() -> Self {
    Self {
      package: String::from("codegen"),
      file: String::from("codegen.graphqlx"),
      rust: String::from("rust"),
      default: String::from("default"),
      default_literal: String::from("DefaultLiteral"),
      text: text_of("rust", "default", "DefaultLiteral"),
    }
  }

  /// The base's text under these names: the definitions `@rust`, `@default` and the scalar of
  /// `@default`'s argument, in GraphQLx, which writes the built-ins its arguments take as paths no
  /// scope shadows (design §9).
  ///
  /// For the design's names it is the file `codegen.graphqlx` itself. Under other names it is
  /// rendered from the same text with only the three names changed: `@rust`'s own argument
  /// `default` is never renamed with `@default`. Each `with_*` that changes a name renders it
  /// again.
  ///
  /// The text is one allocation, which all options of the same three names share, however they were
  /// made: a build injects it, and [`generate`](crate::generate) knows
  /// the base by that allocation, never by a file's path or its contents alone.
  #[inline]
  pub fn text(&self) -> &str {
    &self.text
  }

  /// Asks for the text again, once a name it holds has changed.
  fn render(&mut self) {
    self.text = text_of(&self.rust, &self.default, &self.default_literal);
  }

  /// The name of the base's package, in the package form.
  #[inline]
  pub fn package(&self) -> &str {
    &self.package
  }

  /// The same names, with the base's package named `name`.
  ///
  /// # Panics
  ///
  /// If `name` is not one GraphQL Name, as [`with_rust`](Self::with_rust) says.
  #[must_use]
  pub fn with_package(mut self, name: impl Into<String>) -> Self {
    self.package = one_name(name.into(), "with_package");
    self
  }

  /// The path of the base's file: the package's one file, or, in the file form, the root
  /// package's file that holds the base.
  #[inline]
  pub fn file(&self) -> &str {
    &self.file
  }

  /// The same names, with the base's file at `path`.
  ///
  /// # Panics
  ///
  /// If `path` does not name a `.graphqlx` file: a name before the extension, `.graphqlx` itself,
  /// and nothing after it. The base's text is GraphQLx, which writes its built-ins as paths such as
  /// `^::alloc::string`, and a `.graphql` name would call it GraphQL. smear reads every file of a
  /// package as GraphQLx, so the name decides nothing in the analysis; it is refused so that the
  /// file says what it holds.
  #[must_use]
  pub fn with_file(mut self, path: impl Into<String>) -> Self {
    let path = path.into();
    let named = path
      .rsplit('/')
      .next()
      .and_then(|name| name.strip_suffix(".graphqlx"))
      .is_some_and(|stem| !stem.is_empty());
    assert!(
      named,
      "`BaseNames::with_file({path:?})`: the base's file is a `.graphqlx` file, since its text is \
       GraphQLx: give it a name that ends in `.graphqlx`"
    );
    self.file = path;
    self
  }

  /// The name of the directive `@rust`, without its `@`.
  #[inline]
  pub fn rust(&self) -> &str {
    &self.rust
  }

  /// The same names, with `@rust` named `name`.
  ///
  /// # Panics
  ///
  /// If `name` is not one GraphQL Name, a letter or `_` and then letters, digits and `_`: the
  /// base's text would define a directive of another name than the one given, or none.
  ///
  /// If `name` is one of GraphQL's specified directives: `deprecated`, `specifiedBy`, `oneOf`,
  /// `skip` or `include`. A GraphQL schema's root module that defines a directive of such a name
  /// replaces smear's own, so in the File form the base's directive would take GraphQL's place in
  /// the schema it is given to. The names do not know the form, so the name is refused in both.
  #[must_use]
  pub fn with_rust(mut self, name: impl Into<String>) -> Self {
    let name = unspecified(one_name(name.into(), "with_rust"), "with_rust");
    if name != self.rust {
      self.rust = name;
      self.render();
    }
    self
  }

  /// The name of the directive `@default`, without its `@`.
  #[inline]
  pub fn default_directive(&self) -> &str {
    &self.default
  }

  /// The same names, with `@default` named `name`.
  ///
  /// # Panics
  ///
  /// If `name` is not one GraphQL Name, or is one of GraphQL's specified directives, as
  /// [`with_rust`](Self::with_rust) says.
  #[must_use]
  pub fn with_default_directive(mut self, name: impl Into<String>) -> Self {
    let name = unspecified(
      one_name(name.into(), "with_default_directive"),
      "with_default_directive",
    );
    if name != self.default {
      self.default = name;
      self.render();
    }
    self
  }

  /// The name of the scalar `DefaultLiteral`, the type of `@default`'s argument.
  #[inline]
  pub fn default_literal(&self) -> &str {
    &self.default_literal
  }

  /// The same names, with `DefaultLiteral` named `name`.
  ///
  /// # Panics
  ///
  /// If `name` is not one GraphQL Name, as [`with_rust`](Self::with_rust) says.
  ///
  /// If `name` is one of GraphQL's built-in scalars: `Int`, `Float`, `String`, `Boolean` or `ID`.
  /// In the File form a scalar of such a name replaces GraphQL's own, and gives it the base's
  /// description, and in the Package form it hides GraphQL's within the base's package. The names
  /// do not know the form, so the name is refused in both.
  #[must_use]
  pub fn with_default_literal(mut self, name: impl Into<String>) -> Self {
    let name = one_name(name.into(), "with_default_literal");
    assert!(
      !BUILT_IN_SCALARS.contains(&name.as_str()),
      "`BaseNames::with_default_literal(\"{name}\")`: `{name}` is one of GraphQL's built-in \
       scalars, which a scalar of the base's of that name would replace or hide; give the base's \
       scalar another name"
    );
    if name != self.default_literal {
      self.default_literal = name;
      self.render();
    }
    self
  }
}

/// GraphQL's specified directives. A directive of one of these names that a GraphQL schema's root
/// module defines replaces smear's own (`smear-compiler`'s `SPECIFIED_DIRECTIVES`), and
/// `base::tests` reads the list off the analyzer.
pub(crate) const SPECIFIED_DIRECTIVES: [&str; 5] =
  ["deprecated", "specifiedBy", "oneOf", "skip", "include"];

/// GraphQL's built-in scalars. A scalar of one of these names that a GraphQL schema's root module
/// defines replaces smear's own, and `base::tests` reads the list off the analyzer.
pub(crate) const BUILT_IN_SCALARS: [&str; 5] = ["Int", "Float", "String", "Boolean", "ID"];

/// Whether `name` is one GraphQL Name: a letter or `_`, then letters, digits and `_`.
pub(crate) fn is_name(name: &str) -> bool {
  let mut bytes = name.bytes();
  bytes
    .next()
    .is_some_and(|first| first == b'_' || first.is_ascii_alphabetic())
    && bytes.all(|byte| byte == b'_' || byte.is_ascii_alphanumeric())
}

/// `name`, which the setter `setter` was given, once it is checked to be one GraphQL Name: a
/// letter or `_`, then letters, digits and `_`, nothing before it and nothing after it.
///
/// # Panics
///
/// If it is not, as [`BaseNames::with_rust`] says.
fn one_name(name: String, setter: &str) -> String {
  assert!(
    is_name(&name),
    "`BaseNames::{setter}({name:?})`: a name of the base's is one GraphQL Name, a letter or `_` \
     and then letters, digits and `_`, with nothing before or after it"
  );
  name
}

/// `name`, which the setter `setter` was given for one of the base's directives, once it is checked
/// to name none of GraphQL's specified directives.
///
/// # Panics
///
/// If it names one, as [`BaseNames::with_rust`] says.
fn unspecified(name: String, setter: &str) -> String {
  assert!(
    !SPECIFIED_DIRECTIVES.contains(&name.as_str()),
    "`BaseNames::{setter}(\"{name}\")`: `@{name}` is one of GraphQL's specified directives, and \
     a directive of that name in a GraphQL schema's root module replaces smear's own, so the base's \
     would never be found and its applications never read; give the base's directive another name"
  );
  name
}

/// The base's text under the design's names: design §9's code block, with its arguments' types
/// written as the paths of the built-ins they name, `^::alloc::string` and `^::core::bool`, which
/// no scope shadows.
const DEFAULT_TEXT: &str = include_str!("base/codegen.graphqlx");

/// The same text with the three names as placeholders: `$RUST$`, `$DEFAULT$` and
/// `$DEFAULT_LITERAL$`.
const TEMPLATE: &str = include_str!("base/template.graphqlx");

/// The base's text under the names `rust`, `default` and `default_literal`: one allocation for each
/// three names in the whole process, so that options made apart under the same names know one base.
fn text_of(rust: &str, default: &str, default_literal: &str) -> Arc<str> {
  static TEXTS: Mutex<BTreeMap<[String; 3], Arc<str>>> = Mutex::new(BTreeMap::new());

  let names = [rust, default, default_literal].map(String::from);
  // A text is whole before it is in the map, whatever panicked while the lock was held.
  let mut texts = TEXTS.lock().unwrap_or_else(PoisonError::into_inner);
  let text = texts.entry(names).or_insert_with(|| {
    if [rust, default, default_literal] == ["rust", "default", "DefaultLiteral"] {
      return Arc::from(DEFAULT_TEXT);
    }
    Arc::from(fill(
      TEMPLATE,
      &[
        ("RUST", rust),
        ("DEFAULT", default),
        ("DEFAULT_LITERAL", default_literal),
      ],
    ))
  });
  Arc::clone(text)
}

/// `template`, with each `$NAME$` that `names` holds replaced by its value, in one pass, so that
/// a value is never read as a placeholder.
fn fill(template: &str, names: &[(&str, &str)]) -> String {
  let mut out = String::with_capacity(template.len());
  let mut rest = template;
  while let Some(start) = rest.find('$') {
    out.push_str(&rest[..start]);
    let after = &rest[start + 1..];
    let found = after.find('$').and_then(|end| {
      names
        .iter()
        .find(|(name, _)| *name == &after[..end])
        .map(|(_, value)| (end, *value))
    });
    match found {
      Some((end, value)) => {
        out.push_str(value);
        rest = &after[end + 1..];
      }
      None => {
        out.push('$');
        rest = after;
      }
    }
  }
  out.push_str(rest);
  out
}

impl Default for BaseNames {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

/// The derives of each kind of item the base emits (design §11): `Debug` and `Clone` for a struct
/// and for a value enum, and six for a unit enum. `PartialOrd` and `Ord` are each a downstream's
/// choice.
///
/// Every Rust type that a field of such an item holds implements its derives, or rustc reports the
/// derive.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Derives {
  // Each list holds paths, printed.
  structs: Vec<String>,
  unit_enums: Vec<String>,
  value_enums: Vec<String>,
}

impl Derives {
  /// The design's derives: `Debug, Clone` for structs and value enums, and `Debug, Clone, Copy,
  /// PartialEq, Eq, Hash` for unit enums.
  pub fn new() -> Self {
    let texts = |names: &[&str]| -> Vec<String> { names.iter().map(|&name| name.into()).collect() };
    Self {
      structs: texts(&["Debug", "Clone"]),
      unit_enums: texts(&["Debug", "Clone", "Copy", "PartialEq", "Eq", "Hash"]),
      value_enums: texts(&["Debug", "Clone"]),
    }
  }

  /// The derives of a struct.
  pub fn structs(&self) -> Vec<Path> {
    self.structs.iter().map(|text| reparse(text)).collect()
  }

  /// The same derives, with `paths` for a struct.
  ///
  /// # Panics
  ///
  /// If a path does not parse back from its text, as [`CodegenOptions::with_vitrina`] says.
  #[must_use]
  pub fn with_structs(mut self, paths: impl IntoIterator<Item = Path>) -> Self {
    self.structs = all_printed(paths);
    self
  }

  /// The derives of an enum whose every variant is a unit variant.
  pub fn unit_enums(&self) -> Vec<Path> {
    self.unit_enums.iter().map(|text| reparse(text)).collect()
  }

  /// The same derives, with `paths` for a unit enum.
  ///
  /// The base adds `PartialOrd` and `Ord` to an enum that keys a B-tree map or set of the schema. It reads
  /// no Rust string: an enum that only a position's own `@repr(lang: "rust")` keys one by takes the two
  /// here.
  ///
  /// # Panics
  ///
  /// If a path does not parse back from its text, as [`CodegenOptions::with_vitrina`] says.
  #[must_use]
  pub fn with_unit_enums(mut self, paths: impl IntoIterator<Item = Path>) -> Self {
    self.unit_enums = all_printed(paths);
    self
  }

  /// The derives of an enum with a variant that holds a value, such as a `@oneOf` input object's.
  pub fn value_enums(&self) -> Vec<Path> {
    self.value_enums.iter().map(|text| reparse(text)).collect()
  }

  /// The same derives, with `paths` for a value enum.
  ///
  /// # Panics
  ///
  /// If a path does not parse back from its text, as [`CodegenOptions::with_vitrina`] says.
  #[must_use]
  pub fn with_value_enums(mut self, paths: impl IntoIterator<Item = Path>) -> Self {
    self.value_enums = all_printed(paths);
    self
  }
}

impl Default for Derives {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

/// What the base writes for an interface beside its trait, and how it names it: for `Node`, the
/// extension trait `NodeExt` and the value enum `NodeValue`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct InterfaceOptions {
  ext_trait: bool,
  value_enum: bool,
  ext: String,
  value: String,
}

impl InterfaceOptions {
  /// Both, under the suffixes `Ext` and `Value`.
  pub fn new() -> Self {
    Self {
      ext_trait: true,
      value_enum: true,
      ext: String::from("Ext"),
      value: String::from("Value"),
    }
  }

  /// Whether an interface has an extension trait: the object's name as a constant, and the
  /// conversion into the value enum, which no trait object can carry.
  #[inline]
  pub const fn ext_trait(&self) -> bool {
    self.ext_trait
  }

  /// The same options, writing the extension traits or not.
  #[must_use]
  pub fn with_ext_trait(mut self, on: bool) -> Self {
    self.ext_trait = on;
    self
  }

  /// Whether an interface has a value enum, which holds any object that implements it. Without one a
  /// field typed by an interface is `smear::codegen::value-enum-required`.
  #[inline]
  pub const fn value_enum(&self) -> bool {
    self.value_enum
  }

  /// The same options, writing the value enums or not.
  #[must_use]
  pub fn with_value_enum(mut self, on: bool) -> Self {
    self.value_enum = on;
    self
  }

  /// What follows an interface's name in its extension trait's.
  #[inline]
  pub fn ext_suffix(&self) -> &str {
    &self.ext
  }

  /// The same options, with the extension traits named by `suffix`.
  ///
  /// # Panics
  ///
  /// If `suffix` is not one or more ASCII letters, digits or `_`.
  #[must_use]
  pub fn with_ext_suffix(mut self, suffix: impl Into<String>) -> Self {
    self.ext = one_suffix(suffix.into(), "InterfaceOptions::with_ext_suffix");
    self
  }

  /// What follows an interface's name in its value enum's.
  #[inline]
  pub fn value_suffix(&self) -> &str {
    &self.value
  }

  /// The same options, with the value enums named by `suffix`.
  ///
  /// # Panics
  ///
  /// If `suffix` is not one or more ASCII letters, digits or `_`.
  #[must_use]
  pub fn with_value_suffix(mut self, suffix: impl Into<String>) -> Self {
    self.value = one_suffix(suffix.into(), "InterfaceOptions::with_value_suffix");
    self
  }
}

impl Default for InterfaceOptions {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

/// How the base names the struct of a field's arguments.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ArgumentOptions {
  suffix: String,
}

impl ArgumentOptions {
  /// Named by the suffix `Args`: `UserOrdersArgs` for `User.orders`.
  pub fn new() -> Self {
    Self {
      suffix: String::from("Args"),
    }
  }

  /// What follows the type's name and the field's in the struct's.
  #[inline]
  pub fn suffix(&self) -> &str {
    &self.suffix
  }

  /// The same options, with the structs named by `suffix`.
  ///
  /// # Panics
  ///
  /// If `suffix` is not one or more ASCII letters, digits or `_`.
  #[must_use]
  pub fn with_suffix(mut self, suffix: impl Into<String>) -> Self {
    self.suffix = one_suffix(suffix.into(), "ArgumentOptions::with_suffix");
    self
  }
}

impl Default for ArgumentOptions {
  #[inline]
  fn default() -> Self {
    Self::new()
  }
}

/// `suffix`, which `setter`, a setter with its type, was given, once it is checked to go on a name.
///
/// # Panics
///
/// If it does not, as [`InterfaceOptions::with_ext_suffix`] says.
fn one_suffix(suffix: String, setter: &str) -> String {
  assert!(
    !suffix.is_empty()
      && suffix
        .bytes()
        .all(|byte| byte == b'_' || byte.is_ascii_alphanumeric()),
    "`{setter}({suffix:?})`: a suffix is one or more ASCII letters, digits or `_`, \
     since it ends a Rust name"
  );
  suffix
}

/// `value` printed, as an option holds it, once its text is checked to parse back as a `T` and to
/// hold, where its tree holds a name, no keyword of Rust 2024, the output's edition, written bare.
///
/// # Panics
///
/// If the text does not parse back: a value built from tokens no source spells, such as a keyword
/// that `Ident::new` made. Or if it names `gen`, a keyword of Rust 2024 that syn reads as an
/// identifier, written bare. `what` names the value in the message.
pub(crate) fn printed<T: Parse + ToTokens + Names>(value: &T, what: &str) -> String {
  let text = value.to_token_stream().to_string();
  assert!(
    syn::parse_str::<T>(&text).is_ok(),
    "{what} `{text}` does not parse back from its text: a keyword made with `Ident::new` names \
     nothing, so write it raw"
  );
  if let Some(bare) = keyword::bare(value) {
    panic!(
      "{what} `{text}` names `{}`, a keyword of Rust 2024, the output's edition: {}",
      bare.word(),
      bare.advice()
    );
  }
  text
}

/// Every path of `paths`, printed, as [`printed`] checks each.
fn all_printed(paths: impl IntoIterator<Item = Path>) -> Vec<String> {
  paths
    .into_iter()
    .map(|path| printed(&path, "the derive"))
    .collect()
}

/// The text an option holds, parsed back as a `T`.
pub(crate) fn reparse<T: Parse>(text: &str) -> T {
  // An option holds no text but its default, which parses, and what `printed` checked to parse
  // back when it was stored, so this parse cannot fail.
  syn::parse_str(text).expect("an option's text was checked to parse back when it was stored")
}

#[cfg(test)]
mod tests;
