//! The driver (design §3.5): `generate`, the precondition it checks first, and the walk that builds
//! the tables, calls the hooks, and prints the tree.

use core::cell::Cell;
use std::collections::BTreeSet;

use proc_macro2::{Spacing, TokenStream, TokenTree};
use quote::ToTokens;
use smear_compiler::graphqlx::{
  Analysis, ApplicationId, Bound, Cx, DefId, Diagnostic, Diagnostics, MemberId, Model, Packages,
  Resolution, TyKind, TypeExpr, TypeExprId, TypeExprKind, UnboundedInstantiation, ValueId,
  ValueKind, Visitor, visit,
};
use syn::{
  Ident, ItemMacro, Type,
  parse::{ParseStream, Parser},
  visit::{self, Visit},
};
use tokora::diagnostic::{Diagnose, Location, Severity};
use vitrina_codegen::{ItemModel, ModelError, Target};

use crate::{
  CodegenOptions, DiagnosticKind, GenCx, Generator, Item, ItemBody, Items, RustType, TypeInfo,
  base::{self, Lookups, RustAttrs},
  tree::{self, Tree},
  waivers,
  walk::{self, Disposition, Kind, LeftOut, Refusal},
};

/// Generates the Rust source file of `analysis` with `generator`.
///
/// It checks design §2.2's precondition first: no error may remain in the analysis's diagnostics
/// but one whose code the generator's [`CodegenOptions::waived`] holds and smear-codegen honours,
/// and the list may not be truncated. Otherwise it writes no file, and the [`Output`] holds one
/// `smear::codegen::analysis-not-ok` at the root package's package source, whose help names the
/// code and says what to do.
///
/// Then it walks the root package and every supplied dependency, composed with smear's
/// [`UnboundedInstantiation`]: it builds the tables, calls each definition's hooks in id order, and
/// prints the tree with prettyplease. Each unresolved type, value or directive the walk reaches is
/// `smear::codegen::unresolved`, where it stands, on a definition that emits no item too. The file
/// is dropped when the walk found an error, a hook's or the rule's; a warning keeps it. Nothing in
/// the output depends on a hasher or on the order the caller passed the packages in.
///
/// `texts` are the analysis's sources bound to the packages it was made from
/// ([`SourceMap::bind`](crate::graphqlx::SourceMap::bind)). This release reads none of them.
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
  let _ = texts;
  let options = generator.options().as_ref();
  if let Some(refusal) = precondition(analysis, options) {
    return Output {
      file: None,
      diagnostics: core::iter::once(refusal).collect(),
      warnings: 0,
    };
  }

  let mut walk = (
    UnboundedInstantiation::default(),
    Driver::new(generator, options, analysis),
  );
  let diagnostics = visit(analysis, Packages::Supplied, &mut walk);
  let (_, driver) = walk;
  let file = if diagnostics.has_errors() {
    None
  } else {
    driver.file
  };
  Output {
    file,
    diagnostics,
    warnings: driver.warnings.get(),
  }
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
         keeps in the model what it refuses, and what `{code}` refuses may be absent from the \
         model, so generating past it would drop that in silence. Correct the schema and analyze \
         again"
      )
    } else {
      format!(
        "correct the schema and analyze again: smear-codegen honours no waiver of `{code}`, since \
         what it refuses may be absent from the model"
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
/// 3. each definition's disposition, design §4's table;
/// 4. the Rust names;
/// 5. the tree: its tier, and the paths between its items;
/// 6. the bounded, held-by-value and B-tree-keyed parameters;
/// 7. each position's `RustType`, through `Generator::rust_type`;
/// 8. the recursion boxes;
/// 9. the enums' order;
/// 10. the method claims.
///
/// Which modules are written is not a stage: `end` decides it, once the hooks have run.
///
/// The tables hold ids and owned values only, never a view of the model, so they have no lifetime.
pub(crate) struct Tables {
  /// Stage 1: what `@rust` says.
  rust_attrs: RustAttrs,
  /// Stage 3: each definition's disposition, by id.
  dispositions: Vec<Disposition>,
  /// Stage 5: the tree.
  tree: Tree,
}

impl Tables {
  /// What `@rust` says.
  pub(crate) const fn rust_attrs(&self) -> &RustAttrs {
    &self.rust_attrs
  }

  /// `def`'s disposition.
  pub(crate) fn disposition(&self, def: DefId) -> Disposition {
    // The dispositions are built for every definition of the model the walk reads.
    self.dispositions[def.get() as usize]
  }

  /// The tree.
  pub(crate) const fn tree(&self) -> &Tree {
    &self.tree
  }

  /// The Rust name recorded for `def`'s item: none is recorded yet.
  pub(crate) fn rust_name(&self, _def: DefId) -> Option<&Ident> {
    None
  }

  /// The Rust name recorded for `member`, a field or an input field: none is recorded yet.
  pub(crate) fn member_name(&self, _member: MemberId) -> Option<&Ident> {
    None
  }

  /// The Rust name recorded for `member` as a variant, an enum value or a `@oneOf` field: none is
  /// recorded yet.
  pub(crate) fn variant_name(&self, _member: MemberId) -> Option<&Ident> {
    None
  }

  /// The Rust type recorded at `member`'s position: none is recorded yet.
  pub(crate) fn field_type(&self, _member: MemberId) -> Option<&RustType> {
    None
  }

  /// What is recorded about the Rust type `ty`: nothing is recorded yet.
  pub(crate) fn type_info(&self, _ty: &Type) -> Option<&TypeInfo> {
    None
  }
}

/// One item a hook returned, with the definition it was returned for: `None` for `program`'s.
struct Filed {
  owner: Option<DefId>,
  item: Item,
}

/// The visitor that does the work of one run: it builds the tables in `begin`, calls each
/// definition's hooks in `enter_def`, and assembles and prints the tree in `end`.
pub(crate) struct Driver<'g, G: ?Sized> {
  generator: &'g G,
  options: &'g CodegenOptions,
  /// The input objects that can hold a `TypeRef` value, in id order: smear's answer, which stage 3
  /// reads.
  holders: Vec<(DefId, MemberId)>,
  /// Built in `begin`.
  tables: Option<Tables>,
  /// The items filed under each module, by module id, in the order they are printed.
  filed: Vec<Vec<Filed>>,
  /// The printed file, once `end` has run.
  file: Option<String>,
  /// Each location an unresolved shape was reported at, so that the copies of one default report
  /// it once.
  unresolved: BTreeSet<(u32, Option<(usize, usize)>)>,
  /// The warnings the walk reported, which every hook's context counts.
  warnings: Cell<usize>,
}

impl<'g, G: Generator + ?Sized> Driver<'g, G> {
  /// The driver of a run of `generator` over `analysis`, under `options`, its options'
  /// `CodegenOptions`.
  pub(crate) fn new(generator: &'g G, options: &'g CodegenOptions, analysis: &Analysis) -> Self {
    Self {
      generator,
      options,
      holders: analysis.type_ref_holders(),
      tables: None,
      filed: Vec::new(),
      file: None,
      unresolved: BTreeSet::new(),
      warnings: Cell::new(0),
    }
  }

  /// Reports `smear::codegen::unresolved` at `at`, with `message`, unless it was reported there.
  fn report_unresolved(&mut self, cx: &mut Cx<'_>, at: Location, message: &'static str) {
    let key = (
      at.source(),
      at.span().map(|span| (span.start(), span.end())),
    );
    if !self.unresolved.insert(key) {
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

  /// The tables `begin` built.
  #[cfg(test)]
  pub(crate) fn into_tables(self) -> Option<Tables> {
    self.tables
  }
}

impl<G: Generator + ?Sized> Visitor for Driver<'_, G> {
  fn begin(&mut self, cx: &mut Cx<'_>) {
    let model = cx.model();
    // 1. `@rust` and `@default`: the base's definitions, by identity, checked to mean what the base
    // wrote, then every application of them.
    let lookups = Lookups::find(model, cx.sources(), self.options);
    base::verify(cx, lookups);
    let rust_attrs = RustAttrs::read(cx, lookups);
    // 3. Each definition's disposition.
    let dispositions = walk::dispositions(model, &self.holders);
    // 5. The tree: its tier, and the names of its modules and items.
    let tree = Tree::build(model, &dispositions, self.options);
    self.tables = Some(Tables {
      rust_attrs,
      dispositions,
      tree,
    });
    self.filed = (0..model.modules().len()).map(|_| Vec::new()).collect();
    self.file = None;
    self.unresolved = BTreeSet::new();
    self.warnings.set(0);
  }

  fn enter_def(&mut self, cx: &mut Cx<'_>, id: DefId) {
    let (generator, options) = (self.generator, self.options);
    let Some(tables) = self.tables.as_ref() else {
      return;
    };
    let def = cx.model().def(id);
    let mut cx = GenCx::new(cx, tables, options, Some(def.module()), &self.warnings);
    let mut items = match tables.disposition(id) {
      Disposition::Skip | Disposition::LeftOut(LeftOut::Metadata) => return,
      Disposition::LeftOut(LeftOut::TypeRef) => {
        let kind = DiagnosticKind::LeftOut;
        cx.report(
          Diagnostic::builder(kind.code(), def.location())
            .severity(kind.severity())
            .message(
              "this input object is left out: it can hold a `TypeRef` value, which has no Rust \
               value",
            )
            .help(
              "smear's `typeref-misuse` keeps it out of every value a field's argument can hold, so \
               only a directive's argument, or another input object left out, reaches it, and \
               nothing generated names it",
            )
            .build(),
        );
        return;
      }
      Disposition::NoItem => Items::new(),
      Disposition::Unsupported(refusal) => {
        let message = match refusal {
          Refusal::Generic => "a generic definition is not generated by this release",
          Refusal::Origin => "a definition of this origin is not generated by this release",
        };
        let kind = DiagnosticKind::Unsupported;
        cx.report(
          Diagnostic::builder(kind.code(), def.location())
            .severity(kind.severity())
            .message(message)
            .build(),
        );
        Items::new()
      }
      Disposition::Emit(Kind::Object) => generator.object(&mut cx, def),
      Disposition::Emit(Kind::InputObject) => generator.input_object(&mut cx, def),
      Disposition::Emit(Kind::Enum) => generator.enumeration(&mut cx, def),
      Disposition::Emit(Kind::Interface) => generator.interface(&mut cx, def),
      Disposition::Emit(Kind::Union) => generator.union(&mut cx, def),
      Disposition::Emit(Kind::Other) => generator.other(&mut cx, def),
    };
    for item in generator.extra_items(&mut cx, def) {
      items.push(item);
    }
    if let Some(module) = self.filed.get_mut(def.module().get() as usize) {
      module.extend(items.into_iter().map(|item| Filed {
        owner: Some(id),
        item,
      }));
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
    let Some(tables) = self.tables.as_ref() else {
      return;
    };
    let model = cx.model();
    let program = generator.program(
      &mut GenCx::new(cx, tables, options, None, &self.warnings),
      model,
    );

    let mut modules: Vec<Vec<syn::Item>> = Vec::with_capacity(self.filed.len());
    for items in core::mem::take(&mut self.filed) {
      let mut emitted = Vec::with_capacity(items.len());
      for Filed { owner, item } in items {
        emit(cx, tables, owner, item, &mut emitted);
      }
      modules.push(emitted);
    }
    let mut root = Vec::with_capacity(program.len());
    for item in program {
      emit(cx, tables, None, item, &mut root);
    }

    let tree = tables.tree().assemble(cx, options, modules, root);
    self.file = Some(prettyplease::unparse(&tree));
  }
}

/// Emits `item`, which a hook returned for `owner`, into `out`, as the items syn parses its tokens
/// back into: a `syn::Item`'s own, and a vitrina model's through `emit_item`. A model vitrina
/// refuses, or tokens that do not parse, are `smear::codegen::model-error`, and emit nothing.
///
/// prettyplease prints, through its `verbatim` feature, every node syn makes of the Rust it
/// parses, a `Verbatim` one among them such as `use {::core::fmt, ::core::mem};`, and panics on a
/// `Verbatim` node built of tokens it cannot read, and on a `macro_rules!` whose rules it cannot
/// read. Parsing a hook's item back means that every item the file is printed from is one syn
/// parsed, and a hook's item that no parse makes, or that defines such rules at any depth, is
/// refused before the file is printed.
fn emit(
  cx: &mut Cx<'_>,
  tables: &Tables,
  owner: Option<DefId>,
  item: Item,
  out: &mut Vec<syn::Item>,
) {
  let model = cx.model();
  let origin = item.origin();
  let (at, message) = match item.into_body() {
    ItemBody::Syn(item) => match parse_items(item.to_token_stream()) {
      Ok(items) => match items.iter().find_map(unprintable_rules) {
        None => {
          out.extend(items);
          return;
        }
        Some(name) => (
          definition(model, owner, origin),
          format!(
            "this item defines `macro_rules! {name}` with rules that are not `(…) => {{…}}` apart \
             by `;`, which prettyplease cannot print"
          ),
        ),
      },
      Err(error) => (
        definition(model, owner, origin),
        format!("the tokens of this item do not parse as Rust items: {error}"),
      ),
    },
    ItemBody::Model(model_item) => {
      let emitted = match &model_item {
        ItemModel::Struct(model_item) => model_item.emit_item(),
        ItemModel::Enum(model_item) => model_item.emit_item(),
      };
      match emitted {
        Ok(tokens) => match parse_items(tokens) {
          Ok(items) => {
            out.extend(items);
            return;
          }
          Err(error) => (
            definition(model, owner, origin),
            format!("the tokens vitrina emitted for this item do not parse as Rust items: {error}"),
          ),
        },
        Err(error) => (
          site(model, tables, owner, origin, &error),
          format!("vitrina refused the model of this item: {error}"),
        ),
      }
    }
  };
  let kind = DiagnosticKind::ModelError;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .help(
        "a hook returned the item: one the base's defaults build is smear-codegen's to correct, and \
         one an override builds is that generator's",
      )
      .build(),
  );
}

/// The name of the first `macro_rules!` that `item` defines, at any depth, whose rules
/// prettyplease cannot print; `None` when it defines none.
///
/// syn parses a `macro_rules!` whatever its braces hold, and prettyplease prints its rules only as
/// rustc reads them, each a group, `=>` and a group, apart by `;`, and panics on anything else.
fn unprintable_rules(item: &syn::Item) -> Option<Ident> {
  /// The first `macro_rules!` with rules prettyplease cannot print.
  struct Rules(Option<Ident>);

  impl<'ast> Visit<'ast> for Rules {
    fn visit_item_macro(&mut self, item: &'ast ItemMacro) {
      if self.0.is_none()
        && item.mac.path.is_ident("macro_rules")
        && let Some(name) = &item.ident
        && !printable_rules(item.mac.tokens.clone())
      {
        self.0 = Some(name.clone());
      }
      visit::visit_item_macro(self, item);
    }
  }

  let mut rules = Rules(None);
  rules.visit_item(item);
  rules.0
}

/// Whether prettyplease's printer of rules reads `tokens` without a panic: a group, `=>` and a
/// group, then `;` before the next rule, as rustc reads rules, and it stops anywhere.
fn printable_rules(tokens: TokenStream) -> bool {
  /// Where in a rule the walk stands, as prettyplease's printer of rules counts.
  #[derive(Clone, Copy)]
  enum State {
    Start,
    Matcher,
    Equal,
    Greater,
    Expander,
  }

  let mut state = State::Start;
  for tree in tokens {
    state = match (state, &tree) {
      (State::Start, TokenTree::Group(_)) => State::Matcher,
      (State::Matcher, TokenTree::Punct(punct))
        if punct.as_char() == '=' && punct.spacing() == Spacing::Joint =>
      {
        State::Equal
      }
      (State::Equal, TokenTree::Punct(punct))
        if punct.as_char() == '>' && punct.spacing() == Spacing::Alone =>
      {
        State::Greater
      }
      (State::Greater, TokenTree::Group(_)) => State::Expander,
      (State::Expander, TokenTree::Punct(punct))
        if punct.as_char() == ';' && punct.spacing() == Spacing::Alone =>
      {
        State::Start
      }
      _ => return false,
    };
  }
  true
}

/// The occurrences written in `occurrence`: its arguments as written, or a list's element.
fn written_in(occurrence: TypeExpr<'_>) -> impl Iterator<Item = TypeExprId> + '_ {
  let element = match occurrence.kind() {
    TypeExprKind::List(element) => Some(element),
    _ => None,
  };
  occurrence.written_args().iter().copied().chain(element)
}

/// `tokens` as the items they spell, in order.
fn parse_items(tokens: TokenStream) -> syn::Result<Vec<syn::Item>> {
  let items = |input: ParseStream<'_>| -> syn::Result<Vec<syn::Item>> {
    let mut items = Vec::new();
    while !input.is_empty() {
      items.push(input.parse()?);
    }
    Ok(items)
  };
  items.parse2(tokens)
}

/// Where a report about an item `owner`'s hooks returned stands: the definition, or, for an item
/// `program` returned, its origin.
fn definition(model: &Model, owner: Option<DefId>, origin: Location) -> Location {
  owner.map_or(origin, |def| model.def(def).location())
}

/// The schema position of `error`'s site (design §3.3): a field site's member, found by the field's
/// Rust name among the definition's members; a variant site's, by the variant's; and otherwise the
/// definition.
fn site(
  model: &Model,
  tables: &Tables,
  owner: Option<DefId>,
  origin: Location,
  error: &ModelError,
) -> Location {
  let at_definition = definition(model, owner, origin);
  let Some(def) = owner.map(|id| model.def(id)) else {
    return at_definition;
  };
  let mut members = def
    .fields()
    .into_iter()
    .chain(def.input_fields())
    .chain(def.enum_values());
  let found = match error.site().target() {
    Target::Field(field) => field
      .name()
      .and_then(|name| members.find(|member| tables.member_name(*member) == Some(name))),
    Target::Variant(variant) => {
      members.find(|member| tables.variant_name(*member) == Some(variant.name()))
    }
    _ => None,
  };
  found.map_or(at_definition, |member| model.member(member).location())
}

#[cfg(test)]
mod tests;
