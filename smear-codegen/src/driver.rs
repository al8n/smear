//! The driver (design §3.5): `generate`, the precondition it checks first, and the walk that builds
//! the tables, calls the hooks, and prints the tree.

use std::{
  collections::{BTreeMap, BTreeSet},
  rc::Rc,
};

use proc_macro2::TokenStream;
use quote::ToTokens;
use smear_compiler::graphqlx::{
  Analysis, ApplicationId, Bound, Cx, DefId, DefKind, Diagnostic, Diagnostics, MemberId, Model,
  ModuleId, Packages, Resolution, SourceId, TyKind, TypeExpr, TypeExprId, TypeExprKind,
  UnboundedInstantiation, ValueId, ValueKind, Visitor, visit,
};
use syn::{
  Ident, Path, Type,
  ext::IdentExt,
  parse::{ParseStream, Parser},
};
use tokora::diagnostic::{Diagnose, Location, Severity};
use vitrina_codegen::{ItemModel, ModelError, Target};

use crate::{
  CodegenOptions, DiagnosticKind, GenCx, Generator, Item, ItemBody, Items, Plan, Plugin, PluginCx,
  Position, Run, RustType, TypeInfo,
  base::{self, Lookups, RustAttrs},
  cx::Reports,
  docs, externs,
  facts::Facts,
  interfaces::{
    Interfaces,
    apart::{Apart, Marks},
    getters::{self, Getters},
    instances, meet,
    places::ThroughInterfaces,
  },
  kinds::{
    alias, arguments,
    ctor::{Ctors, Defaultable},
    derives_serde, enumeration,
    families::Claims,
    interface::typename_trait,
    members::Members,
    value_enum,
  },
  names::{Names, defined},
  options::DeriveKind,
  outline::{self, Outline, Whose, package_of},
  plugin::{self, Added, By, Layouts},
  print::{
    self, Emitted,
    parts::{Part, between},
  },
  rust_type::{Leaf, Lower},
  spans::{Page, SpanKind, SpanTable},
  tree::{self, Tree},
  types::{
    self, Reader, Routes,
    generics::{Generics, emitted_default_flags, generic_traits},
    identity::Identity,
    recursion::Boxes,
    render::Render,
    size::{self, Sizes},
  },
  values, waivers,
  walk::{self, Disposition, Kind, LeftOut, Refusal},
  written::Record,
};

/// Generates the Rust source file of `analysis` with `generator`.
///
/// It checks design §2.2's precondition first: no error may remain in the analysis's diagnostics
/// but one whose code the generator's [`CodegenOptions::waived`] holds and smear-codegen honours,
/// and the list may not be truncated. Otherwise it writes no file, and the [`Output`] holds one
/// `smear::codegen::analysis-not-ok` at the root package's package source, whose help names the
/// code and says what to do.
///
/// It is a run with no plan and no plugin: [`generate_run`](crate::generate_run)
/// takes them.
///
/// Then it walks the root package and every supplied dependency, composed with smear's
/// [`UnboundedInstantiation`]: it builds the tables, calls each definition's hooks in id order, and
/// prints the tree, each item through one printing boundary that lays an item prettyplease cannot
/// print faithfully out from its own tokens. Each unresolved type, value or directive the walk
/// reaches is `smear::codegen::unresolved`, where it stands, on a definition that emits no item too.
/// The file is dropped when the walk found an error, a hook's or the rule's; a warning keeps it. A
/// name, a type or a default that an emitted definition needs and that is missing with no error
/// reported is `smear::codegen::model-error`, so that no file leaves it out in silence. Nothing in
/// the output depends on a hasher or on the order the caller passed the packages in.
///
/// `texts` are the analysis's sources bound to the packages it was made from
/// ([`SourceMap::bind`](crate::graphqlx::SourceMap::bind)). It reads the base's, which identifies
/// the base the build injected, and each definition's, for the line and column that
/// [`CodegenOptions::defined_at`] writes on its item and that the [`Output::spans`] table holds; a
/// definition whose text is not bound has neither. The base is the file at the place the
/// generator's options name whose bound text is the very text those options hold, as
/// [`build::Schema`](crate::build::Schema) adds it; a schema analyzed without that injection, a
/// file of its own at that place included, is read as one without the base. All options of the same
/// names share one text, so two runs over one analysis may each have options of their own.
///
/// # Stack
///
/// The generation parses each `@rust` string, which nests up to a level a byte to its stated limit,
/// and prints each item, which recurses as deep: in the debug profile a build script compiles in,
/// more than a thread's usual 2 MiB. [`build::write_into`](crate::build::write_into) runs it on a
/// thread of [`build::STACK`](crate::build::STACK) bytes, and a caller of this function gives it as
/// much.
///
/// # Examples
///
/// A library has no query root, so its analysis is not ok until that code is waived:
///
/// ```
/// use smear_codegen::{
///   Base, CodegenOptions, generate,
///   graphqlx::{Layout, Limits, Options, Package, SourceFile, Tier, analyze, schema},
/// };
///
/// let root = Package::new("geo", Layout::Flat, Tier::Std)
///   .with_files([SourceFile::new("geo.graphqlx", "scalar Money")]);
/// let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
/// let texts = analysis.sources().bind(&root, &[]);
///
/// let base = Base::new(CodegenOptions::new());
/// assert!(generate(&base, &analysis, &texts).file().is_none());
///
/// let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
/// let output = generate(&Base::new(options), &analysis, &texts);
/// assert!(output.file().is_some_and(|file| file.contains("pub enum Scope {}")));
/// ```
pub fn generate<G: Generator + ?Sized>(
  generator: &G,
  analysis: &Analysis,
  texts: &Bound<'_>,
) -> Output {
  Run::new(generator).output(analysis, texts)
}

/// [`generate_run`](crate::generate_run): the run of `generator` by `plan` over `analysis`, with
/// `plugins` beside it, and what it wrote when `recorded` asks for that and there is a file. `earlier`
/// is what the run before it in its build wrote.
pub(crate) fn run<G: Generator + ?Sized>(
  generator: &G,
  plan: Option<&Plan<'_>>,
  plugins: &[&dyn Plugin],
  analysis: &Analysis,
  texts: &Bound<'_>,
  recorded: bool,
  earlier: Option<&Record>,
) -> (Output, Option<Record>) {
  let options = generator.options().as_ref();
  if let Some(refusal) = precondition(analysis, options) {
    let output = Output {
      file: None,
      spans: None,
      diagnostics: core::iter::once(refusal).collect(),
      warnings: 0,
    };
    return (output, None);
  }

  let injected = base::injected(analysis.model(), analysis.sources(), texts, options);
  let mut walk = (
    UnboundedInstantiation::default(),
    Driver::new(generator, options, plan, plugins, analysis, injected, texts),
  );
  walk.1.recorded = recorded;
  walk.1.earlier = earlier;
  let mut diagnostics = visit(analysis, Packages::Supplied, &mut walk);
  let (_, mut driver) = walk;
  // Any error explains what is missing, and stops the file already.
  if !diagnostics.has_errors()
    && let Some((at, what)) = driver.reports.lost()
  {
    diagnostics.merge(core::iter::once(lost(at, what)).collect());
  }
  let page = if diagnostics.has_errors() {
    None
  } else {
    driver.page
  };
  let (file, spans) = match page {
    Some(mut page) => {
      let tables = driver.tables.as_deref();
      if let Some(tables) = tables.filter(|_| options.span_table()) {
        let model = analysis.model();
        let through = ThroughInterfaces::new(model, tables);
        page
          .mark(&|emitted: &Emitted, part: &Part| place_of(model, tables, &through, emitted, part));
      }
      let (file, marks) = page.into_parts();
      let spans = options
        .span_table()
        .then(|| SpanTable::new(&file, marks, analysis, texts));
      (Some(file), spans)
    }
    None => (None, None),
  };
  let record = driver.record.take().filter(|_| file.is_some());
  let output = Output {
    file,
    spans,
    diagnostics,
    warnings: driver.reports.warnings.get(),
  };
  (output, record)
}

/// The report of `what`, which an emitted definition needs at `at`, when it is missing and nothing
/// reported why.
fn lost(at: Location, what: &str) -> Diagnostic {
  let kind = DiagnosticKind::ModelError;
  Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(format!(
      "{what} is missing, and nothing reported why: no file is written without it"
    ))
    .help(
      "a hook that answers `None` reports an error first; when no hook of the generator's own does \
       that here, this is a defect of smear-codegen",
    )
    .build()
}

/// What [`generate`] answers: the printed file, when no error was found, and the walk's
/// diagnostics.
///
/// The analysis's own diagnostics are not among them: a caller that renders both merges them with
/// [`Diagnostics::merge`].
///
/// The walk's list keeps as many diagnostics as the analysis's ceiling,
/// [`Limits::max_diagnostics`](crate::graphqlx::Limits::max_diagnostics), lets it. When it dropped
/// one, [`Diagnostics::truncated`] says so, [`Diagnostics::error_count`] counts every error kept or
/// dropped, and [`warning_count`](Self::warning_count) every warning.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Output {
  file: Option<String>,
  spans: Option<SpanTable>,
  diagnostics: Diagnostics,
  /// The warnings the walk reported, kept or dropped.
  warnings: usize,
}

impl Output {
  /// The printed file, or `None` when an error was found.
  #[inline]
  pub fn file(&self) -> Option<&str> {
    self.file.as_deref()
  }

  /// Where each part of the file stands, and the schema position it came from: there when the
  /// file is and [`CodegenOptions::span_table`] is on.
  #[inline]
  pub const fn spans(&self) -> Option<&SpanTable> {
    self.spans.as_ref()
  }

  /// The walk's diagnostics, or the one `smear::codegen::analysis-not-ok` of an analysis that is
  /// not ok.
  #[inline]
  pub const fn diagnostics(&self) -> &Diagnostics {
    &self.diagnostics
  }

  /// How many warnings the walk reported, those its list dropped included: none for an analysis
  /// that is not ok, which is not walked.
  #[inline]
  pub const fn warning_count(&self) -> usize {
    self.warnings
  }

  /// The file and the diagnostics.
  #[inline]
  pub fn into_parts(self) -> (Option<String>, Diagnostics) {
    (self.file, self.diagnostics)
  }
}

/// Design §2.2's precondition: `None` when the walk may run, or the one
/// `smear::codegen::analysis-not-ok` that refuses it.
///
/// A truncated list refuses whatever is waived: an error the ceiling dropped cannot be judged,
/// waived or not. Otherwise an error is passed over only when its code is waived and in the
/// waivable class, and the first other error in the list's order refuses.
fn precondition(analysis: &Analysis, options: &CodegenOptions) -> Option<Diagnostic> {
  let diagnostics = analysis.diagnostics();
  let (message, help) = if diagnostics.truncated() {
    (
      String::from(
        "the analysis is not ok: its diagnostics are truncated, so its waived errors cannot be \
         told from the others",
      ),
      String::from(
        "raise `Limits::max_diagnostics` and analyze again: a waiver holds only on a list the \
         ceiling did not cut",
      ),
    )
  } else {
    let code = diagnostics
      .iter()
      .filter(|diagnostic| diagnostic.severity() == Severity::Error)
      .map(Diagnose::code)
      .find(|code| !(options.waived().contains(code) && waivers::waivable(*code)))?;
    let help = if waivers::waivable(code) {
      format!(
        "waive `{code}` with `CodegenOptions::with_waived`: its refusal keeps in the model what it \
         refuses, so smear-codegen can generate past it; or correct the schema and analyze again"
      )
    } else if options.waived().contains(&code) {
      format!(
        "smear-codegen honours no waiver of `{code}`: it honours one only for a code whose refusal \
         keeps in the model what it refuses, and that it can generate past, and what `{code}` \
         refuses may be absent from the model or have no Rust item. Correct the schema and analyze \
         again"
      )
    } else {
      format!(
        "correct the schema and analyze again: smear-codegen honours no waiver of `{code}`, since \
         what it refuses may be absent from the model or have no Rust item"
      )
    };
    (format!("the analysis is not ok: it reports `{code}`"), help)
  };

  let model = analysis.model();
  let kind = DiagnosticKind::AnalysisNotOk;
  Some(
    Diagnostic::builder(
      kind.code(),
      tree::package_source(model, model.root_package()),
    )
    .severity(kind.severity())
    .message(message)
    .help(help)
    .build(),
  )
}

/// What `begin` builds before the first definition is emitted, stage by stage, in this order, so
/// that a hook `begin` calls sees every stage before its own:
///
/// 1. `@rust` and `@default`;
/// 2. the facts recorded about Rust types;
/// 3. the outline: each definition's disposition, design §4's table, by the run's plan, and the
///    members its item has;
/// 4. the Rust names;
/// 5. the tree: its tier, and the paths between its items;
/// 6. the bounded, held-by-value and B-tree-keyed parameters, and those that need a nullable
///    argument, once every position's type is known to be of a size that is written: a type past the ceiling is reported, and no table is built;
/// 7. each position's `RustType`, through `Generator::rust_type`, and what each bound and entry passes
///    to a generic interface;
/// 8. the recursion boxes;
/// 9. the enums' order;
/// 10. the method claims;
/// 11. the constructors: how `new` starts each field, each default lowered once, and which `new` is
///     `const`.
///
/// Which modules are written is not a stage: `end` decides it, once the hooks have run.
///
/// The tables hold ids and owned values only, never a view of the model, so they have no lifetime.
pub(crate) struct Tables {
  /// Stage 1: what `@rust` says.
  rust_attrs: RustAttrs,
  /// Stage 2: the facts recorded about Rust types.
  facts: Facts,
  /// What a position that names a definition holds in place of its item.
  routes: Routes,
  /// The interfaces the tree writes, and what lists them.
  interfaces: Interfaces,
  /// The impls of the markers that this run does not write, for the types that no run writes.
  marks: Marks,
  /// Stage 3: what the run decided before the first name.
  outline: Outline,
  /// Stage 4: the Rust names.
  names: Names,
  /// The line each item says where it is defined with, when it says so: a definition's, and the struct of
  /// a field's arguments.
  defined_at: BTreeMap<Whose, String>,
  /// The members of each definition's item, and of the struct of each field's arguments, by their Rust
  /// names, without `r#`.
  by_name: BTreeMap<Whose, ByName>,
  /// Stage 5: the tree.
  tree: Tree,
  /// Which types are of a size that is written.
  sizes: Sizes,
  /// Stage 6: the four least fixed points over generic definitions.
  generics: Generics,
  /// What a literal asks of the members it names.
  members: Members,
  /// Stage 7: each type parameter default's Rust type.
  param_defaults: BTreeMap<(DefId, u32), RustType>,
  /// Stage 7: the Rust type of each field and input field (with Stage 8 recursion boxes applied), and of
  /// each argument that a struct holds.
  field_types: BTreeMap<MemberId, RustType>,
  /// Stage 7: the type each member of a union holds.
  union_types: BTreeMap<TypeExprId, RustType>,
  /// Stage 7: what each bound and entry passes to a generic interface, by its occurrence.
  trait_args: BTreeMap<TypeExprId, Vec<Rc<Lower>>>,
  /// Stage 7: what each instance of an interface with type parameters passes for them, where it has a
  /// value enum.
  instance_args: BTreeMap<(DefId, u32), Vec<Rc<Lower>>>,
  /// Stage 7: each constant's type.
  constant_types: BTreeMap<DefId, RustType>,
  /// Stage 7: what each type alias stands for, or why Rust has no alias for it.
  aliases: BTreeMap<DefId, Result<RustType, String>>,
  /// Stage 11: each constant's value, lowered at its type, or why it has no expression.
  constants: BTreeMap<DefId, Result<values::Lowered, values::Refused>>,
  /// Root-module identity `vitrina::Nullness<Scope>` impls (design §5.4, §10.1).
  identity: Identity,
  /// Stage 8: the fields and `@oneOf` variants marked for recursion boxing.
  boxes: Boxes,
  /// Well-founded `(value_enum, param_index)` parameter uses across emitted generic value enums.
  used_params: BTreeSet<(DefId, u32)>,
  /// Stage 9: emitted enums that a B-tree collection keys on, which derive `PartialOrd` and `Ord`.
  ordered_enums: BTreeSet<DefId>,
  /// The getters that the trait of each interface declares.
  getters: BTreeMap<DefId, Getters>,
  /// Stage 10: method plans after intra-item name claims.
  claims: Claims,
  /// The constructor of each emitted struct, and each default lowered.
  ctors: Ctors,
  /// The items that implement `Default`.
  defaultable: Defaultable,
  /// Whether the options derive serde's traits for structs.
  derives_serde: bool,
}

impl Tables {
  /// What `@rust` says.
  pub(crate) const fn rust_attrs(&self) -> &RustAttrs {
    &self.rust_attrs
  }

  /// Stage 2's facts table.
  pub(crate) const fn facts(&self) -> &Facts {
    &self.facts
  }

  /// Stage 8's recursion boxes.
  #[cfg_attr(
    not(test),
    expect(dead_code, reason = "tests and later parts query recursion boxes")
  )]
  pub(crate) const fn boxes(&self) -> &Boxes {
    &self.boxes
  }

  /// What a position that names a definition holds in place of its item.
  pub(crate) const fn routes(&self) -> &Routes {
    &self.routes
  }

  /// What the type alias `def` stands for, or why Rust has no alias for it; `None` for one this run does
  /// not write, and after a report.
  pub(crate) fn alias(&self, def: DefId) -> Option<&Result<RustType, String>> {
    self.aliases.get(&def)
  }

  /// What the bound or the entry written at `at` passes to the interface it names: nothing to one with
  /// no type parameter, and after a report.
  pub(crate) fn trait_args(&self, at: TypeExprId) -> &[Rc<Lower>] {
    self.trait_args.get(&at).map_or(&[], Vec::as_slice)
  }

  /// What the instance `at` of `interface` passes for its type parameters: `None` when a type is missing,
  /// which was reported.
  pub(crate) fn instance_args(&self, interface: DefId, at: u32) -> Option<&[Rc<Lower>]> {
    let instance = self.interfaces.instances(interface).get(at as usize)?;
    let args = self.instance_args.get(&(interface, at));
    let args = args.map_or(&[][..], Vec::as_slice);
    (args.len() == instance.args.len()).then_some(args)
  }

  /// The path to the trait that the bound or the entry written at `at` names, `of`'s, with its arguments
  /// as the module `render` writes for spells them; `None` when a name or a type is missing, which was
  /// reported.
  pub(crate) fn trait_at(&self, render: &Render<'_>, of: DefId, at: TypeExprId) -> Option<Path> {
    let args = self.trait_args(at);
    let count = render.model.def(of).type_params().count();
    (args.len() == count)
      .then(|| render.trait_(of, args))
      .flatten()
  }

  /// The interfaces the tree writes, and what lists them.
  pub(crate) const fn interfaces(&self) -> &Interfaces {
    &self.interfaces
  }

  /// The impls of the markers that this run does not write, for the types that no run writes.
  pub(crate) const fn marks(&self) -> &Marks {
    &self.marks
  }

  /// The getters that the trait of the interface `def` declares, in the order of its fields.
  pub(crate) fn getters(&self, def: DefId) -> &Getters {
    const NONE: &Getters = &Getters::new();
    self.getters.get(&def).unwrap_or(NONE)
  }

  /// `def`'s disposition.
  pub(crate) fn disposition(&self, def: DefId) -> Disposition {
    self.outline.disposition(def)
  }

  /// Stage 3's outline.
  pub(crate) const fn outline(&self) -> &Outline {
    &self.outline
  }

  /// Which types are of a size that is written.
  pub(crate) const fn sizes(&self) -> &Sizes {
    &self.sizes
  }

  /// Stage 4's Rust names.
  pub(crate) const fn names(&self) -> &Names {
    &self.names
  }

  /// The line that says where the definition or the field that `whose` item is of is defined, or `None`
  /// when the item says nothing of it.
  pub(crate) fn defined_at(&self, whose: Whose) -> Option<&str> {
    self.defined_at.get(&whose).map(String::as_str)
  }

  /// Whose item the one named `name` is, among those that the hooks of `def` returned; `None` for any other.
  pub(crate) fn whose(&self, def: DefId, name: &Ident) -> Option<Whose> {
    if self.rust_name(def) == Some(name) {
      return Some(Whose::Def(def));
    }
    self.names.arguments_named(def, name).map(Whose::Arguments)
  }

  /// Where in the schema the part `name`, of kind `kind`, of `whose` item stands: the field or variant of
  /// that Rust name, or the member a method's name was claimed for. `None` for the item itself and for a
  /// part that is no member's.
  pub(crate) fn member_of(
    &self,
    model: &Model,
    whose: Whose,
    kind: SpanKind,
    name: &str,
  ) -> Option<Location> {
    if kind == SpanKind::Method {
      return self.claims.method_at(whose, 0, name);
    }
    if kind == SpanKind::Variant
      && let Whose::Def(def) = whose
      && let Some(member) = self.union_member_named(def, name)
    {
      return Some(model.type_expr(member).location());
    }
    let member = self.member_named(whose, kind, name)?;
    Some(model.member(member).location())
  }

  /// The member that the field or the variant `name` of `whose` item is.
  pub(crate) fn member_named(&self, whose: Whose, kind: SpanKind, name: &str) -> Option<MemberId> {
    match kind {
      SpanKind::Item | SpanKind::Method => None,
      SpanKind::Field => self.by_name.get(&whose)?.fields.get(name).copied(),
      SpanKind::Variant => self.by_name.get(&whose)?.variants.get(name).copied(),
    }
  }

  /// The member of the union `def` whose variant has the name `name`.
  pub(crate) fn union_member_named(&self, def: DefId, name: &str) -> Option<TypeExprId> {
    #[cfg(test)]
    crate::steps::tick();
    self.by_name.get(&Whose::Def(def))?.union.get(name).copied()
  }

  /// Whether parameter `index` of the generic value enum `def` has a well-founded non-recursive use.
  pub(crate) fn param_used(&self, def: DefId, index: u32) -> bool {
    self.used_params.contains(&(def, index))
  }

  /// Whether `def` is an emitted enum that a B-tree collection keys on (stage 9).
  pub(crate) fn ordered_enum(&self, def: DefId) -> bool {
    self.ordered_enums.contains(&def)
  }

  /// The items that implement `Default`.
  pub(crate) const fn defaultable(&self) -> &Defaultable {
    &self.defaultable
  }

  /// Stage 10's finalized field and variant plans after method-name claims.
  pub(crate) const fn claims(&self) -> &Claims {
    &self.claims
  }

  /// Stage 11's constructors, and the defaults they start fields at.
  pub(crate) const fn ctors(&self) -> &Ctors {
    &self.ctors
  }

  /// Whether the options derive serde's traits for structs, whose `Presence` fields then take
  /// serde's attribute.
  pub(crate) const fn derives_serde(&self) -> bool {
    self.derives_serde
  }

  /// The tree.
  pub(crate) const fn tree(&self) -> &Tree {
    &self.tree
  }

  /// Stage 6's generic parameter fixed points.
  pub(crate) const fn generics(&self) -> &Generics {
    &self.generics
  }

  /// What a literal asks of the members it names.
  pub(crate) const fn members(&self) -> &Members {
    &self.members
  }

  /// Whether `def` is an emitted input object its package marks `@oneOf`.
  pub(crate) fn is_one_of(&self, def: DefId) -> bool {
    self.disposition(def) == Disposition::Emit(Kind::InputObject { one_of: true })
  }

  /// The Rust type recorded for `def`'s type parameter `index`'s default, if any.
  pub(crate) fn param_default(&self, def: DefId, index: u32) -> Option<&RustType> {
    self.param_defaults.get(&(def, index))
  }

  /// The Rust name recorded for `def`'s item, or `None` when none was recorded or it was refused.
  pub(crate) fn rust_name(&self, def: DefId) -> Option<&Ident> {
    self.names.def(def)
  }

  /// The Rust name recorded for `member`, a field, an input field or an argument that a struct holds, or
  /// `None` after a report.
  pub(crate) fn member_name(&self, member: MemberId) -> Option<&Ident> {
    self.names.member(member)
  }

  /// The Rust name recorded for `member` as a variant, an enum value or a `@oneOf` field, or
  /// `None` after a report.
  pub(crate) fn variant_name(&self, member: MemberId) -> Option<&Ident> {
    self.names.variant(member)
  }

  /// The Rust type recorded at `member`'s position, or `None` after a report.
  pub(crate) fn field_type(&self, member: MemberId) -> Option<&RustType> {
    self.field_types.get(&member)
  }

  /// The Rust type that the variant of `member`, a union's, holds, or `None` after a report.
  pub(crate) fn union_type(&self, member: TypeExprId) -> Option<&RustType> {
    self.union_types.get(&member)
  }

  /// The Rust type of the constant `def`, or `None` after a report.
  pub(crate) fn constant_type(&self, def: DefId) -> Option<&RustType> {
    self.constant_types.get(&def)
  }

  /// The value of the constant `def`, lowered at its type, or why it has no expression.
  pub(crate) fn constant(&self, def: DefId) -> Option<&Result<values::Lowered, values::Refused>> {
    self.constants.get(&def)
  }

  /// What is recorded about the Rust type `ty`, or `None` when nothing is recorded for it.
  pub(crate) fn type_info(&self, ty: &Type) -> Option<&TypeInfo> {
    self.facts.get_type(ty)
  }
}

/// Records on each field whose type is a generated item that implements `Default`, or a `Box` of
/// one, that it does. A type a hook wrote is no such recipe, and keeps what the hook said.
fn mark_defaults(field_types: &mut BTreeMap<MemberId, RustType>, defaultable: &Defaultable) {
  for rust_type in field_types.values_mut() {
    #[cfg(test)]
    crate::steps::tick();
    let held = match rust_type.lower().as_ref() {
      Lower::Box(inner) => inner.as_ref(),
      other => other,
    };
    let has = match held {
      Lower::Leaf(Leaf::Generated { def, .. }) => defaultable.has(*def),
      Lower::Leaf(Leaf::Interface { def, instance, .. }) => {
        instance.is_some_and(|at| defaultable.has_at(*def, at))
      }
      _ => false,
    };
    if has {
      rust_type.set_default(true);
    }
  }
}

/// One item's members by their Rust names, without `r#`: as fields, and as variants.
#[derive(Default)]
struct ByName {
  fields: BTreeMap<String, MemberId>,
  variants: BTreeMap<String, MemberId>,
  /// A union's members.
  union: BTreeMap<String, TypeExprId>,
}

/// The members of each definition's item, and those of the struct of each field's arguments, by the Rust
/// names `names` records for them, the first of a name kept. A member the plan leaves out is not among
/// them: a field of its name is the owner's own.
fn members_by_name(model: &Model, names: &Names, outline: &Outline) -> BTreeMap<Whose, ByName> {
  let mut out = BTreeMap::new();
  for id in model.defs() {
    let mut by_name = ByName::default();
    for &member in outline.members(id) {
      if let Some(name) = names.member(member) {
        by_name
          .fields
          .entry(name.unraw().to_string())
          .or_insert(member);
      }
      if let Some(name) = names.variant(member) {
        by_name
          .variants
          .entry(name.unraw().to_string())
          .or_insert(member);
      }
    }
    for &member in model.def(id).union_members() {
      if let Some(name) = names.union_variant(member) {
        by_name
          .union
          .entry(name.unraw().to_string())
          .or_insert(member);
      }
    }
    out.insert(Whose::Def(id), by_name);
    for &field in outline.arguments(id) {
      let mut by_name = ByName::default();
      for &argument in outline.arguments_of(field) {
        if let Some(name) = names.member(argument) {
          let name = name.unraw().to_string();
          by_name.fields.entry(name).or_insert(argument);
        }
      }
      out.insert(Whose::Arguments(field), by_name);
    }
  }
  out
}

/// Where in the schema `part` of `emitted` came from: its member's position, when the item is its
/// definition's own, or a field's arguments', and the part is a member's, and otherwise the item's.
fn place_of(
  model: &Model,
  tables: &Tables,
  through: &ThroughInterfaces,
  emitted: &Emitted,
  part: &Part,
) -> Location {
  if let Some(at) = through.place(model, tables, emitted, part) {
    return at;
  }
  emitted
    .def
    .zip(own_name(&emitted.item))
    .and_then(|(def, name)| tables.whose(def, name))
    .and_then(|whose| tables.member_of(model, whose, part.kind, &part.name))
    .unwrap_or(emitted.at)
}

/// The name of the type whose parts `item` holds: a struct's or an enum's, or that of the type it is an
/// inherent `impl` of. Another item a hook returned for a definition may share a name with a member by
/// chance.
fn own_name(item: &syn::Item) -> Option<&Ident> {
  match item {
    syn::Item::Struct(item) => Some(&item.ident),
    syn::Item::Enum(item) => Some(&item.ident),
    syn::Item::Impl(item) => self_name(item),
    _ => None,
  }
}

/// The type that `item` is an inherent `impl` of, when it is named by its name alone.
pub(crate) fn self_name(item: &syn::ItemImpl) -> Option<&Ident> {
  match item.self_ty.as_ref() {
    Type::Path(path)
      if item.trait_.is_none()
        && path.qself.is_none()
        && path.path.leading_colon.is_none()
        && path.path.segments.len() == 1 =>
    {
      path.path.segments.first().map(|segment| &segment.ident)
    }
    _ => None,
  }
}

/// The first thing an emitted definition needs that no stage recorded: where, and what. Each stage reports why it records nothing, so what this answers is only told when no error
/// was reported.
fn missing(model: &Model, tables: &Tables) -> Option<(Location, &'static str)> {
  for id in model.defs() {
    let Disposition::Emit(kind) = tables.disposition(id) else {
      continue;
    };
    let read = match kind {
      Kind::Object | Kind::InputObject { .. } | Kind::Enum | Kind::Union => true,
      Kind::Interface => tables.interfaces().is_written(id),
      Kind::Alias => match tables.alias(id) {
        None => {
          return Some((
            model.def(id).location(),
            "the Rust type that this alias stands for",
          ));
        }
        // One that is left out needs no name.
        Some(alias) => alias.is_ok(),
      },
      Kind::Constant => {
        let at = model.def(id).location();
        if tables.names().constant(id).is_none() {
          return Some((at, "the Rust names of this constant"));
        }
        if tables.constant_type(id).is_none() {
          return Some((at, "the Rust type of this constant"));
        }
        false
      }
      Kind::Other => false,
    };
    if !read {
      continue;
    }
    let def = model.def(id);
    if tables.rust_name(id).is_none() {
      return Some((def.location(), "the Rust name of this definition"));
    }
    if kind == Kind::Enum {
      for &value in tables.outline().members(id) {
        if tables.variant_name(value).is_none() {
          return Some((
            model.member(value).location(),
            "the Rust name of this enum value",
          ));
        }
      }
      continue;
    }

    for (param, emitted) in def
      .type_params()
      .zip(emitted_default_flags(model, def, tables.sizes()))
    {
      if tables.names().type_param(id, param.index()).is_none() {
        return Some((param.location(), "the Rust name of this type parameter"));
      }
      if emitted && tables.param_default(id, param.index()).is_none() {
        return Some((
          param.location(),
          "the Rust type of this type parameter's default",
        ));
      }
    }
    let one_of = tables.is_one_of(id);
    for &member in tables.outline().members(id) {
      let at = model.member(member).location();
      let named = if one_of {
        tables.variant_name(member).is_some()
      } else {
        tables.member_name(member).is_some()
      };
      if !named {
        return Some((at, "the Rust name of this field"));
      }
      if tables.field_type(member).is_none() {
        return Some((at, "the Rust type of this field"));
      }
      if !one_of && kind != Kind::Interface && tables.claims().plan(member).is_none() {
        return Some((at, "the method plan of this field"));
      }
    }
    for &member in def.union_members() {
      let at = model.type_expr(member).location();
      if tables.names().union_variant(member).is_none() {
        return Some((at, "the Rust name of this member"));
      }
      if tables.union_type(member).is_none() {
        return Some((at, "the Rust type of this member"));
      }
    }
  }
  for (whose, arguments) in tables.outline().structs() {
    let Whose::Arguments(field) = whose else {
      continue;
    };
    if tables.names().arguments(field).is_none() {
      let at = model.member(field).location();
      return Some((at, "the Rust name of the struct of this field's arguments"));
    }
    for &argument in arguments {
      let at = model.member(argument).location();
      if tables.member_name(argument).is_none() {
        return Some((at, "the Rust name of this argument"));
      }
      if tables.field_type(argument).is_none() {
        return Some((at, "the Rust type of this argument"));
      }
      if tables.claims().plan(argument).is_none() {
        return Some((at, "the method plan of this argument"));
      }
    }
  }
  None
}

/// The visitor that does the work of one run: it builds the tables in `begin`, calls each
/// definition's hooks in `enter_def`, and assembles and prints the tree in `end`.
pub(crate) struct Driver<'g, G: ?Sized> {
  generator: &'g G,
  options: &'g CodegenOptions,
  plan: Option<&'g Plan<'g>>,
  /// The plugins beside the generator, in the run's order.
  plugins: &'g [&'g dyn Plugin],
  /// The base's file, when the build injected it.
  injected: Option<SourceId>,
  /// The input objects that can hold a `TypeRef` value, in id order: smear's answer, which stage 3
  /// reads.
  holders: Vec<(DefId, MemberId)>,
  /// The line that says where each definition is defined, and each field whose arguments may have a
  /// struct, when the options ask for it, which `begin` puts in the tables: the texts it is read from are
  /// the caller's.
  defined_at: BTreeMap<Whose, String>,
  /// Built in `begin`.
  tables: Option<Box<Tables>>,
  /// The items the hooks returned for each definition, by its id, in the order they are printed.
  filed: Vec<Vec<Item>>,
  /// The printed file and its marks, once `end` has run.
  page: Option<Page>,
  /// Whether what the run writes is asked for.
  recorded: bool,
  /// What the run before it in its build wrote, which holds what those before that one did.
  earlier: Option<&'g Record>,
  /// What the run wrote, once `end` has run, when it is asked for and no hook failed.
  record: Option<Record>,
  /// What the run keeps beside smear's list, which every hook's context shares.
  reports: Reports,
}

impl<'g, G: Generator + ?Sized> Driver<'g, G> {
  /// The driver of a run of `generator` by `plan` over `analysis`, with `plugins` beside it, under
  /// `options`, its options' `CodegenOptions`, and `texts`, its sources' texts.
  pub(crate) fn new(
    generator: &'g G,
    options: &'g CodegenOptions,
    plan: Option<&'g Plan<'g>>,
    plugins: &'g [&'g dyn Plugin],
    analysis: &Analysis,
    injected: Option<SourceId>,
    texts: &Bound<'_>,
  ) -> Self {
    Self {
      generator,
      options,
      plan,
      plugins,
      injected,
      holders: analysis.type_ref_holders(),
      defined_at: if options.defined_at() {
        let fields = outline::argument_options(options, plugins).is_some();
        docs::defined_at(analysis, texts, fields)
      } else {
        BTreeMap::new()
      },
      tables: None,
      filed: Vec::new(),
      page: None,
      recorded: false,
      earlier: None,
      record: None,
      reports: Reports::default(),
    }
  }

  /// Reports `smear::codegen::unresolved` at `at`, with `message`, unless it was reported there.
  fn report_unresolved(&mut self, cx: &mut Cx<'_>, at: Location, message: &'static str) {
    let key = (
      at.source(),
      at.span().map(|span| (span.start(), span.end())),
    );
    if !self.reports.unresolved.borrow_mut().insert(key) {
      return;
    }
    let kind = DiagnosticKind::Unresolved;
    cx.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .help(
          "the analysis refused it under a code this run waives, and smear-codegen writes no Rust \
           for what did not resolve: correct the schema and analyze again",
        )
        .build(),
    );
  }

  /// Runs every plugin over `layouts`, the layout owner's items: each plugin's hooks for every
  /// definition, in id order, then its hook for the whole program.
  fn run_plugins(&self, cx: &mut Cx<'_>, tables: &Tables, layouts: &Layouts<'_>) -> Added {
    let model = cx.model();
    let mut added = Added {
      by_def: vec![Vec::new(); model.defs().len() as usize],
      root: Vec::new(),
    };
    for (index, plugin) in self.plugins.iter().enumerate() {
      let by = By::Plugin {
        index,
        name: plugin.name().into(),
      };
      for (id, slot) in model.defs().into_iter().zip(&mut added.by_def) {
        if tables.disposition(id) == Disposition::Skip {
          continue;
        }
        let def = model.def(id);
        let module = tables
          .outline()
          .has_module(model, def)
          .then(|| def.module());
        let items = plugin.items(
          &mut self.plugin_cx(cx, tables, layouts, plugin.name(), module),
          def,
        );
        slot.extend(items.into_iter().map(|item| (by.clone(), item)));
      }
      let items = plugin.root_items(&mut self.plugin_cx(cx, tables, layouts, plugin.name(), None));
      added
        .root
        .extend(items.into_iter().map(|item| (by.clone(), item)));
    }
    added
  }

  /// The context of a hook of the plugin `name` whose items go in `module`, `None` for the tree's
  /// root.
  fn plugin_cx<'w, 'a>(
    &'w self,
    cx: &'w mut Cx<'a>,
    tables: &'w Tables,
    layouts: &'w Layouts<'w>,
    name: &'w str,
    module: Option<ModuleId>,
  ) -> PluginCx<'w, 'a> {
    let cx = GenCx::new(cx, tables, self.options, module, &self.reports);
    PluginCx::new(cx, tables, self.options, layouts, name)
  }

  /// The tables `begin` built.
  #[cfg(test)]
  pub(crate) fn into_tables(self) -> Option<Tables> {
    self.tables.map(|tables| *tables)
  }
}

impl<G: Generator + ?Sized> Visitor for Driver<'_, G> {
  fn begin(&mut self, cx: &mut Cx<'_>) {
    let model = cx.model();
    self.reports = Reports::default();
    // Its ids would name other definitions, so nothing of it is read.
    if self.plan.is_some_and(|plan| !plan.is_of(model)) {
      cx.report(outline::foreign_plan(model));
      self.tables = None;
      return;
    }
    // 1. `@rust` and `@default`: the base's definitions, by identity, checked to mean what the base
    // wrote, then every application of them.
    let lookups = Lookups::find(model, self.injected, self.options);
    base::verify(cx, lookups);
    let rust_attrs = RustAttrs::read(cx, lookups);
    // 3. What the run decided: every later stage reads it, the names first.
    let program = walk::dispositions(model, cx.sources(), &self.holders);
    let outline = Outline::settle(cx, program, self.plan, self.options, self.plugins);
    // 4. The Rust names, and every namespace's collisions.
    let (mut names, scopes) = Names::build(cx, &outline, &rust_attrs, self.options);
    // 5. The tree: its tier, and the paths between its items.
    let tree = Tree::build(model, &outline, &names, self.options);
    // 2. What a position that names a definition holds, and the facts recorded about Rust types
    // (using the tree's tier for std alternatives), which the routes' types and the plan's bring.
    let routes = Routes::read(cx, &tree, &outline, self.plan);
    let facts = Facts::build(
      cx,
      &tree,
      &outline,
      &routes,
      self.plan,
      &rust_attrs,
      self.options,
    );
    // Which interfaces have a trait here, and what lists them.
    let mut interfaces = Interfaces::build(
      model,
      &outline,
      routes.seen_by(Reader::Run),
      self.options.interfaces(),
    );
    let apart = Apart {
      render: Render {
        model,
        tree: &tree,
        names: &names,
        options: self.options,
        from: None,
        qualified: None,
      },
      outline: &outline,
      interfaces: &interfaces,
      routes: &routes,
      root: self.plan.and_then(Plan::root),
    };
    let left_out = apart.left_out();
    let (marks, refused) = apart.marks(self.earlier);
    for report in left_out.into_iter().chain(refused) {
      self.reports.report(cx, report);
    }
    // Before anything walks a type: a type past the ceiling was reported, and no table is built.
    let sizes = Sizes::default();
    if !size::positions_fit(cx, &outline, &sizes) {
      self.tables = None;
      return;
    }
    externs::check_items(cx, &outline, &routes);
    // 6. Bounded, held-by-value and B-tree-keyed type parameters across generic definitions.
    let derives_keys = crate::kinds::serde::switched(self.options).is_some();
    let generics = Generics::build(
      model,
      &outline,
      &rust_attrs,
      &routes,
      &facts,
      &sizes,
      derives_keys,
    );
    // What each interface has beside its trait, one value enum for each instantiation, and the names of
    // that, which the definitions' come before.
    let routed = routes.seen_by(Reader::Run);
    let named = instances::named(model, &outline, &interfaces, &generics, routed, &sizes);
    interfaces.instantiate(model, &generics, named);
    names.derive(cx, scopes, &outline, &interfaces, &rust_attrs, self.options);
    let by_name = members_by_name(model, &names, &outline);
    let members = Members::build(model, &outline, &rust_attrs);
    let mut tables = Box::new(Tables {
      rust_attrs,
      facts,
      routes,
      interfaces,
      marks,
      outline,
      names,
      defined_at: self.defined_at.clone(),
      by_name,
      tree,
      sizes,
      generics,
      members,
      param_defaults: BTreeMap::new(),
      field_types: BTreeMap::new(),
      union_types: BTreeMap::new(),
      trait_args: BTreeMap::new(),
      instance_args: BTreeMap::new(),
      constant_types: BTreeMap::new(),
      aliases: BTreeMap::new(),
      constants: BTreeMap::new(),
      identity: Identity::empty(),
      boxes: Boxes::empty(),
      used_params: BTreeSet::new(),
      ordered_enums: BTreeSet::new(),
      getters: BTreeMap::new(),
      claims: Claims::empty(),
      ctors: Ctors::empty(),
      defaultable: Defaultable::empty(),
      derives_serde: derives_serde(&self.options.derives_of(DeriveKind::Struct)),
    });
    // 7. Each type parameter default and field's `RustType`, through `Generator::rust_type`.
    let mut param_defaults = BTreeMap::new();
    let mut field_types = BTreeMap::new();
    let mut union_types = BTreeMap::new();
    let mut constant_types = BTreeMap::new();
    let mut trait_args = BTreeMap::new();
    let mut aliases = BTreeMap::new();
    for id in model.defs() {
      if !(tables.interfaces.is_written(id)
        || matches!(
          tables.disposition(id),
          Disposition::Emit(
            Kind::Object | Kind::InputObject { .. } | Kind::Union | Kind::Constant | Kind::Alias
          )
        ))
      {
        continue;
      }
      let def = model.def(id);
      for param in def.type_params() {
        if param.default().is_none() {
          continue;
        }
        let mut gen_cx = GenCx::new(cx, &tables, self.options, Some(def.module()), &self.reports);
        let at = Position::TypeParamDefault { def, param };
        if let Some(rust_type) = gen_cx.in_hook(|cx| self.generator.rust_type(cx, at)) {
          param_defaults.insert((id, param.index()), rust_type);
        }
      }
      for &member_id in tables.outline().members(id) {
        let member = model.member(member_id);
        let mut gen_cx = GenCx::new(cx, &tables, self.options, Some(def.module()), &self.reports);
        let at = Position::Member(member);
        if let Some(rust_type) = gen_cx.in_hook(|cx| self.generator.rust_type(cx, at)) {
          field_types.insert(member_id, rust_type);
        }
      }
      for &member_id in def.union_members() {
        let member = model.type_expr(member_id);
        let mut gen_cx = GenCx::new(cx, &tables, self.options, Some(def.module()), &self.reports);
        let at = Position::UnionMember { union: def, member };
        if let Some(rust_type) = gen_cx.in_hook(|cx| self.generator.rust_type(cx, at)) {
          union_types.insert(member_id, rust_type);
        }
      }
      if def.constant().is_some() {
        let mut gen_cx = GenCx::new(cx, &tables, self.options, Some(def.module()), &self.reports);
        let at = Position::Constant(def);
        if let Some(rust_type) = gen_cx.in_hook(|cx| self.generator.rust_type(cx, at)) {
          constant_types.insert(id, rust_type);
        }
      }
      if tables.disposition(id) == Disposition::Emit(Kind::Alias) {
        let mut gen_cx = GenCx::new(cx, &tables, self.options, Some(def.module()), &self.reports);
        if let Some(alias) = alias::read(&mut gen_cx, self.generator, def) {
          aliases.insert(id, alias);
        }
      }
    }
    // Each argument that a struct holds, one of a field that the plan leaves out too.
    for id in model.defs() {
      let def = model.def(id);
      for &field in tables.outline().arguments(id) {
        let mut gen_cx = GenCx::new(cx, &tables, self.options, Some(def.module()), &self.reports);
        let refused = arguments::refused(&mut gen_cx, def, model.member(field));
        for &argument in tables.outline().arguments_of(field) {
          if refused.contains(&argument) {
            continue;
          }
          let at = Position::Member(model.member(argument));
          if let Some(rust_type) = gen_cx.in_hook(|cx| self.generator.rust_type(cx, at)) {
            field_types.insert(argument, rust_type);
          }
        }
      }
    }
    for id in model.defs() {
      let def = model.def(id);
      let routed = tables.routes.seen_by(Reader::Run);
      for (at, of) in generic_traits(model, def) {
        // One that no trait is named for is refused where it stands, or is the plan's to pass over.
        if tables.interfaces.passes(&tables.outline, routed, id, of) {
          // Of a definition with no item, held as another type, nothing has asked for the size.
          let written = model.type_expr(at);
          if let Some(excess) = tables.sizes().excess(model, written.ty()) {
            let report = size::refusal(excess, written.location());
            self.reports.report(cx, report);
            continue;
          }
          let mut gen_cx = GenCx::new(cx, &tables, self.options, Some(def.module()), &self.reports);
          if let Some(args) = types::trait_args(&mut gen_cx, at) {
            trait_args.insert(at, args);
          }
        }
      }
    }
    tables.trait_args = trait_args;
    let mut instance_args = BTreeMap::new();
    for id in tables.interfaces.ids() {
      for (at, instance) in tables.interfaces.enums(id) {
        let args = match instance.implementors.first() {
          Some(&(_, entry)) => Some(tables.trait_args(entry).to_vec()),
          // An error was told where the type stands.
          None if self.reports.failed() => None,
          None => {
            let module = Some(model.def(id).module());
            let mut gen_cx = GenCx::new(cx, &tables, self.options, module, &self.reports);
            types::args_of(&mut gen_cx, id, &instance.args, instance.at)
          }
        };
        instance_args.extend(args.map(|args| ((id, at), args)));
      }
    }
    tables.instance_args = instance_args;
    let mut gen_cx = GenCx::new(cx, &tables, self.options, None, &self.reports);
    let again = meet::joined(&mut gen_cx);
    tables.interfaces.join(&again);
    // The impls of the markers with type parameters that this run does not write.
    let root = self.plan.and_then(Plan::root);
    let (added, refused) = Apart::of(&tables, self.options, model, root).marks_with_args(&tables);
    for report in refused {
      self.reports.report(cx, report);
    }
    tables.marks.add(added);
    // Identity `vitrina::Nullness<Scope>` impls collected in Stage-7 first-reached order.
    let identity = Identity::build(
      model,
      &tables,
      &param_defaults,
      &field_types,
      &union_types,
      &constant_types,
      &aliases,
      self.options,
    );
    // 8. Recursion boxes: iterative DFS over structs and `@oneOf` enums.
    let boxes = Boxes::build(
      cx,
      &tables.outline,
      &tables.interfaces,
      &tables.facts,
      &tables.tree,
      &tables.names,
      self.options,
      &mut field_types,
      &union_types,
    );
    // Well-founded parameter usage across mutually recursive generic value enums.
    let used_params =
      value_enum::compute_used_params(model, &tables.outline, &field_types, &union_types);
    // 9. Enums ordered by declaration because a B-tree collection keys on them.
    let ordered_enums = enumeration::ordered_enums(
      model,
      &tables.outline,
      tables.routes.seen_by(Reader::Program),
      &tables.generics,
      &tables.sizes,
    );
    tables.param_defaults = param_defaults;
    tables.field_types = field_types;
    tables.union_types = union_types;
    tables.constant_types = constant_types;
    tables.aliases = aliases;
    tables.identity = identity;
    tables.boxes = boxes;
    tables.used_params = used_params;
    tables.ordered_enums = ordered_enums;
    // How `new` starts each field, which items implement `Default` by that, and so which fields
    // do: the claims read it.
    tables.ctors = Ctors::starts(model, &tables);
    let gen_cx = GenCx::new(cx, &tables, self.options, None, &self.reports);
    let defaultable = Defaultable::read(&gen_cx);
    tables.defaultable = defaultable;
    mark_defaults(&mut tables.field_types, &tables.defaultable);
    // What each trait asks of the objects that implement it, whose fields have their boxes by now.
    let mut gen_cx = GenCx::new(cx, &tables, self.options, None, &self.reports);
    let getters = getters::settle(&mut gen_cx);
    tables.getters = getters;
    // 10. Method plans, `@rust(item:)` applicability and intra-item method-name claims.
    let claims = Claims::build(cx, &tables, self.options, &self.reports, self.generator);
    tables.claims = claims;
    // 11. Each default lowered once, and what the lowerings say of `new`'s `const` and of its
    // cycles.
    let mut defaults = BTreeMap::new();
    for (member, value) in tables.ctors.schema_defaults() {
      let Some(rust_type) = tables.field_type(member) else {
        continue;
      };
      let owner = model.def(model.member(member).owner());
      let gen_cx = GenCx::new(
        cx,
        &tables,
        self.options,
        Some(owner.module()),
        &self.reports,
      );
      defaults.insert(member, values::lower(&gen_cx, value, rust_type));
    }
    tables.ctors.settle(model, &tables.names, defaults);
    let mut constants = BTreeMap::new();
    for (&id, rust_type) in &tables.constant_types {
      let def = model.def(id);
      if let Some(constant) = def.constant() {
        let gen_cx = GenCx::new(cx, &tables, self.options, Some(def.module()), &self.reports);
        let lowered = values::lower(&gen_cx, constant.value(), rust_type);
        constants.insert(id, lowered);
      }
    }
    tables.constants = constants;
    if let Some((at, what)) = missing(model, &tables) {
      self.reports.lose(at, what);
    }
    self.tables = Some(tables);
    self.filed = vec![Vec::new(); model.defs().len() as usize];
    self.page = None;
  }

  fn enter_def(&mut self, cx: &mut Cx<'_>, id: DefId) {
    let (generator, options) = (self.generator, self.options);
    let Some(tables) = self.tables.as_deref() else {
      return;
    };
    let def = cx.model().def(id);
    // Its package's own run calls the hooks for it, and reports what is left out.
    if tables.outline().is_elsewhere(package_of(cx.model(), def)) {
      return;
    }
    let mut cx = GenCx::new(cx, tables, options, Some(def.module()), &self.reports);
    let mut items = match tables.disposition(id) {
      Disposition::Skip | Disposition::LeftOut(LeftOut::Metadata) | Disposition::Extern(_) => {
        return;
      }
      // It has no item, and what its owner puts beside it.
      Disposition::LeftOut(LeftOut::Planned) => Items::new(),
      Disposition::LeftOut(LeftOut::TypeRef) => {
        let what = if def.kind() == DefKind::Union {
          "union"
        } else {
          "input object"
        };
        let kind = DiagnosticKind::LeftOut;
        cx.report(
          Diagnostic::builder(kind.code(), def.location())
            .severity(kind.severity())
            .message(format!(
              "this {what} is left out: it can hold a `TypeRef` value, which has no Rust value"
            ))
            .help(
              "smear's `typeref-misuse` keeps it out of every value a field's argument can hold, so \
               only a directive's argument, or another input object left out, reaches it, and \
               nothing generated names it",
            )
            .build(),
        );
        return;
      }
      Disposition::NoItem => {
        if def.kind() == DefKind::Scalar {
          crate::kinds::check_implements(&mut cx, def, true);
        }
        Items::new()
      }
      Disposition::Unsupported(Refusal::Origin) => {
        let kind = DiagnosticKind::Unsupported;
        cx.report(
          Diagnostic::builder(kind.code(), def.location())
            .severity(kind.severity())
            .message("a definition of this origin is not generated by this release")
            .build(),
        );
        Items::new()
      }
      Disposition::Emit(kind) => cx.in_hook(|cx| match kind {
        Kind::Object => generator.object(cx, def),
        Kind::InputObject { .. } => generator.input_object(cx, def),
        Kind::Enum => generator.enumeration(cx, def),
        Kind::Interface => generator.interface(cx, def),
        Kind::Union => generator.union(cx, def),
        Kind::Constant => generator.constant(cx, def),
        Kind::Alias => generator.alias(cx, def),
        Kind::Other => generator.other(cx, def),
      }),
    };
    if tables.disposition(id) == Disposition::Emit(Kind::Union) {
      // vitrina would refuse its methods a second time.
      if !value_enum::check_names(&mut cx, def, &items) {
        items = Items::new();
      }
    }
    for &field in tables.outline().arguments(id) {
      let field = cx.model().member(field);
      for item in cx.in_hook(|cx| generator.arguments(cx, def, field)) {
        items.push(item);
      }
    }
    for item in cx.in_hook(|cx| generator.extra_items(cx, def)) {
      items.push(item);
    }
    if let Some(filed) = self.filed.get_mut(id.get() as usize) {
      filed.extend(items);
    }
  }

  // Each unresolved shape the walk reaches, wherever it stands: a waived code that left one in a
  // definition no hook reads, a scalar's or a directive's, would leave it unread otherwise.

  fn type_expr(&mut self, cx: &mut Cx<'_>, ty: TypeExprId) {
    let model = cx.model();
    let occurrence = model.type_expr(ty);
    // A tree that holds an unresolved occurrence has the unresolved type all the way up, so an
    // occurrence that resolved is reported only when nothing written in it has that type.
    let unresolved = |ty| matches!(model.ty(ty).kind(), TyKind::Unresolved);
    let own = matches!(occurrence.kind(), TypeExprKind::Unresolved)
      || (unresolved(occurrence.ty())
        && !written_in(occurrence).any(|child| unresolved(model.type_expr(child).ty())));
    if own {
      self.report_unresolved(cx, occurrence.location(), "this type did not resolve");
    }
  }

  fn value(&mut self, cx: &mut Cx<'_>, value: ValueId) {
    let value = cx.model().value(value);
    if matches!(value.kind(), ValueKind::Unresolved) {
      self.report_unresolved(cx, value.location(), "this value did not resolve");
    }
  }

  fn application(&mut self, cx: &mut Cx<'_>, application: ApplicationId) {
    let application = cx.model().application(application);
    if matches!(application.directive(), Resolution::Unresolved) {
      self.report_unresolved(
        cx,
        application.path_location(),
        "this directive did not resolve",
      );
    }
  }

  fn end(&mut self, cx: &mut Cx<'_>) {
    let (generator, options) = (self.generator, self.options);
    let Some(tables) = self.tables.as_deref() else {
      return;
    };
    let model = cx.model();
    let program = GenCx::new(cx, tables, options, None, &self.reports)
      .in_hook(|cx| generator.program(cx, model));
    let filed = core::mem::take(&mut self.filed);
    let sound = self.reports.sound();
    // Every plugin runs before an item is emitted, which takes it: they read the owner's models.
    let plugged = !self.plugins.is_empty();
    let layouts = (sound && (plugged || self.recorded)).then(|| {
      let cx = GenCx::new(cx, tables, options, None, &self.reports);
      Layouts::build(&cx, &filed)
    });
    let added = layouts
      .as_ref()
      .filter(|_| plugged)
      .map(|layouts| self.run_plugins(cx, tables, layouts));
    let record = layouts
      .as_ref()
      .filter(|_| self.recorded)
      .map(|layouts| Record::read(model, tables, self.plan, self.plugins, layouts, &filed));
    drop(layouts);

    let root_at = tree::package_source(model, model.root_package());
    let mut identity_emitted = Vec::with_capacity(tables.identity.items().len());
    if tables.interfaces.any() {
      let item = typename_trait(&GenCx::new(cx, tables, options, None, &self.reports));
      emit(cx, tables, None, By::Owner, item, &mut identity_emitted);
    }
    for item in tables.identity.items() {
      emit(
        cx,
        tables,
        None,
        By::Owner,
        Item::syn(root_at, item.clone()),
        &mut identity_emitted,
      );
    }
    let marked = GenCx::new(cx, tables, options, None, &self.reports).render();
    let marked = tables.marks.items(&marked, tables);
    for item in marked {
      let item = Item::syn(root_at, item);
      emit(cx, tables, None, By::Owner, item, &mut identity_emitted);
    }
    let mut modules: Vec<Vec<Emitted>> = (0..model.modules().len()).map(|_| Vec::new()).collect();
    let mut root = Vec::with_capacity(program.len());
    for item in program {
      emit(cx, tables, None, By::Owner, item, &mut root);
    }
    let plugged = added.is_some();
    let (mut added, last) = added.map_or_else(Default::default, |added| {
      (added.by_def.into_iter(), added.root)
    });
    for (id, items) in model.defs().into_iter().zip(filed) {
      let def = model.def(id);
      // A definition whose package is elsewhere has no module here.
      let module = if tables.outline().has_module(model, def) {
        &mut modules[def.module().get() as usize]
      } else {
        &mut root
      };
      let owned = items.into_iter().map(|item| (By::Owner, item));
      for (by, item) in owned.chain(added.next().into_iter().flatten()) {
        emit(cx, tables, Some(id), by, item, module);
      }
    }
    for (by, item) in last {
      emit(cx, tables, None, by, item, &mut root);
    }
    if plugged {
      defined::check(cx, tables, &options.scope(), &modules, &root);
    }
    // After an error of a hook, what would add the item did not run.
    if sound && let Some(plan) = self.plan {
      defined::check_held(cx, tables, plan, &modules);
    }

    self.page = Some(tables.tree().assemble(
      cx,
      options,
      identity_emitted,
      modules,
      root,
      options.span_table(),
    ));
    self.record = record;
  }
}

/// What [`emit_tokens`] answers.
enum EmittedTokens {
  Tokens {
    at: Location,
    tokens: TokenStream,
    whose: &'static str,
  },
  Refused {
    at: Location,
    message: String,
  },
}

#[inline(never)]
fn emit_tokens(
  model: &Model,
  tables: &Tables,
  owner: Option<DefId>,
  by: &By,
  item: Item,
) -> EmittedTokens {
  let at = definition(model, tables, owner, &item);
  match item.into_body() {
    ItemBody::Syn(item) => EmittedTokens::Tokens {
      at,
      tokens: item.to_token_stream(),
      whose: "the tokens of this item",
    },
    ItemBody::Model(model_item) => {
      let emitted = match &model_item {
        ItemModel::Struct(model_item) => model_item.emit_item(),
        ItemModel::Enum(model_item) => model_item.emit_item(),
      };
      match emitted {
        Ok(tokens) => EmittedTokens::Tokens {
          at,
          tokens,
          whose: "the tokens vitrina emitted for this item",
        },
        Err(error) => EmittedTokens::Refused {
          // A field of a plugin's struct is no member's, whatever its name.
          at: match by {
            By::Owner => site(model, tables, owner, at, &model_item, &error),
            By::Plugin { .. } => at,
          },
          message: format!("vitrina refused the model of this item: {error}"),
        },
      }
    }
  }
}

/// Emits `item`, which a hook of `by` returned for `owner`, into `out`, as the items its tokens
/// spell, each with its own tokens as emitted: a `syn::Item`'s, and a vitrina model's through
/// `emit_item`. A model vitrina refuses, tokens that hold what no source spells
/// ([`print::unspellable`]), a group with no delimiter, proc-macro2's error literal or an identifier
/// not in NFC, looked for before syn parses them, and tokens that do not parse as items at all are
/// `smear::codegen::model-error`, and emit nothing.
///
/// What parses is published through [`print::item`], the one boundary every item crosses.
#[inline(never)]
fn emit(
  cx: &mut Cx<'_>,
  tables: &Tables,
  owner: Option<DefId>,
  by: By,
  item: Item,
  out: &mut Vec<Emitted>,
) {
  let (at, message) = match emit_tokens(cx.model(), tables, owner, &by, item) {
    EmittedTokens::Refused { at, message } => (at, message),
    EmittedTokens::Tokens { at, tokens, whose }
      if let Some(unspellable) = print::unspellable(&tokens) =>
    {
      (at, unspellable.describe(whose))
    }
    EmittedTokens::Tokens { at, tokens, whose } => match parse_items(tokens) {
      Ok(items) => {
        out.extend(items.into_iter().map(|(item, tokens)| Emitted {
          item,
          tokens,
          at,
          def: owner,
          by: by.clone(),
        }));
        return;
      }
      Err(error) => (at, format!("{whose} do not parse as Rust items: {error}")),
    },
  };
  let kind = DiagnosticKind::ModelError;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .help(by.help(
        "a hook returned the item: one the base's defaults build is smear-codegen's to correct, and \
         one an override builds is that generator's",
      ))
      .build(),
  );
}

/// The occurrences written in `occurrence`: its arguments as written, or a list's element.
fn written_in(occurrence: TypeExpr<'_>) -> impl Iterator<Item = TypeExprId> + '_ {
  let element = match occurrence.kind() {
    TypeExprKind::List(element) => Some(element),
    _ => None,
  };
  occurrence.written_args().iter().copied().chain(element)
}

/// `tokens` as the items they spell, in order, each with its own tokens: those between where its
/// parse begins and where it ends, as they were emitted. The tokens hold no group with no
/// delimiter, so each item is whole trees of them.
#[inline(never)]
fn parse_items(tokens: TokenStream) -> syn::Result<Vec<(syn::Item, TokenStream)>> {
  let items = |input: ParseStream<'_>| -> syn::Result<Vec<(syn::Item, TokenStream)>> {
    let mut items = Vec::new();
    while !input.is_empty() {
      let begin = input.cursor();
      let item: syn::Item = input.parse()?;
      items.push((item, between(begin, input.cursor())));
    }
    Ok(items)
  };
  items.parse2(tokens)
}

/// Where `item`, which `owner`'s hooks returned, and a report about it stand: the definition, or the field
/// whose arguments the item is of; for an item `program` returned, its origin.
fn definition(model: &Model, tables: &Tables, owner: Option<DefId>, item: &Item) -> Location {
  let Some(def) = owner else {
    return item.origin();
  };
  let name = match item.body() {
    ItemBody::Syn(item) => own_name(item),
    ItemBody::Model(item) => Some(plugin::ident(item)),
  };
  match name.and_then(|name| tables.whose(def, name)) {
    Some(Whose::Arguments(field)) => model.member(field).location(),
    _ => model.def(def).location(),
  }
}

/// The schema position of the site of `error` in `item` (design §3.3): a field site's member, found by the
/// field's Rust name among the members of whose item it is; a variant site's, by the variant's; and
/// otherwise `at`, where the item stands. An item of another name is read as the definition's own, which a
/// hook may have renamed.
fn site(
  model: &Model,
  tables: &Tables,
  owner: Option<DefId>,
  at: Location,
  item: &ItemModel,
  error: &ModelError,
) -> Location {
  let Some(def) = owner else {
    return at;
  };
  let whose = tables.whose(def, plugin::ident(item));
  let whose = whose.unwrap_or(Whose::Def(def));
  let found = match error.site().target() {
    Target::Field(field) => field.name().and_then(|name| {
      let name = name.unraw().to_string();
      tables.member_of(model, whose, SpanKind::Field, &name)
    }),
    Target::Variant(variant) => {
      let name = variant.name().unraw().to_string();
      tables.member_of(model, whose, SpanKind::Variant, &name)
    }
    _ => None,
  };
  found.unwrap_or(at)
}

#[cfg(test)]
mod tests;
