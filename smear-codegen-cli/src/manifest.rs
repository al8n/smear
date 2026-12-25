//! The manifest: the packages, the outputs, and how each is generated. Every mistake in it is
//! answered with its line, or names its entry.

use std::{collections::BTreeSet, ops::Range};

use serde::Deserialize;
use smear_codegen::{
  ArgumentOptions, BaseForm, BaseNames, CodegenOptions, Derives, DiagnosticKind as CodegenKind,
  ExternPackage, InterfaceOptions, SerdeOptions,
  diagnostic::Code,
  fragment::{self, Fragment},
  graphqlx::{DiagnosticKind, IntegerArithmetic, Layout, Limits, Lowering, Options, Tier, schema},
  syn::{Ident, Path},
};
use toml::Spanned;

/// The directives of GraphQL's own, none of which names one of the base's.
const SPECIFIED_DIRECTIVES: [&str; 5] = ["deprecated", "specifiedBy", "oneOf", "skip", "include"];

/// GraphQL's built-in scalars, none of which names the base's literal scalar.
const BUILT_IN_SCALARS: [&str; 5] = ["Int", "Float", "String", "Boolean", "ID"];

/// A manifest that has no mistake.
pub(crate) struct Manifest {
  /// The limits of every analysis.
  pub(crate) limits: Limits,
  /// The options of every analysis.
  pub(crate) analysis: Options,
  /// The packages, as they stand.
  pub(crate) packages: Vec<PackageSpec>,
  /// The outputs, in the manifest's order.
  pub(crate) outputs: Vec<OutputSpec>,
  /// The lowered GraphQL outputs, in the manifest's order.
  pub(crate) graphql: Vec<GraphqlSpec>,
}

impl Manifest {
  /// The indices of `root` and of every package it reaches through `dependencies`, `root` first,
  /// each once.
  pub(crate) fn reached(&self, root: usize) -> Vec<usize> {
    let mut reached = vec![root];
    let mut seen = BTreeSet::from([root]);
    let mut next = 0;
    while let Some(&at) = reached.get(next) {
      for &dependency in &self.packages[at].dependencies {
        if seen.insert(dependency) {
          reached.push(dependency);
        }
      }
      next += 1;
    }
    reached
  }
}

/// A `[[package]]`.
pub(crate) struct PackageSpec {
  pub(crate) name: String,
  /// As written, relative to the manifest's directory.
  pub(crate) dir: String,
  pub(crate) layout: Layout,
  pub(crate) tier: Tier,
  /// The indices of the packages it declares, and their names.
  pub(crate) dependencies: Vec<usize>,
  pub(crate) declares: Vec<String>,
}

/// An `[[output]]`.
pub(crate) struct OutputSpec {
  /// As written, relative to the manifest's directory.
  pub(crate) file: String,
  /// The index of the package that is the program.
  pub(crate) root: usize,
  pub(crate) options: CodegenOptions,
}

/// A `[[graphql]]`.
pub(crate) struct GraphqlSpec {
  /// As written, relative to the manifest's directory.
  pub(crate) file: String,
  /// The index of the package that is the program.
  pub(crate) root: usize,
  /// Holds the base form and names for building the [`Schema`](smear_codegen::build::Schema).
  pub(crate) options: CodegenOptions,
  /// The lowering budgets.
  pub(crate) lowering: Lowering,
}

/// Reads the manifest `text`.
///
/// # Errors
///
/// Every mistake it has, to be written after the manifest's path and a `:`: each with its line,
/// `3: …`, or, from the TOML reader, with its line, column and the line's text.
pub(crate) fn read(text: &str) -> Result<Manifest, Vec<String>> {
  let raw: Raw = toml::from_str(text).map_err(|error| vec![format!(" {error}")])?;
  let mut mistakes = Mistakes {
    text,
    found: Vec::new(),
  };

  let limits = limits(raw.analysis.as_ref());
  let analysis = analysis(raw.analysis.as_ref());
  let packages = packages(&raw.package, &mut mistakes);
  let outputs = raw
    .output
    .iter()
    .filter_map(|output| output_spec(output, &packages, &mut mistakes))
    .collect();
  let graphql = raw
    .graphql
    .iter()
    .filter_map(|entry| graphql_spec(entry, &packages, &mut mistakes))
    .collect();

  if mistakes.found.is_empty() {
    Ok(Manifest {
      limits,
      analysis,
      packages,
      outputs,
      graphql,
    })
  } else {
    Err(mistakes.found)
  }
}

/// The mistakes found so far in `text`.
struct Mistakes<'t> {
  text: &'t str,
  found: Vec<String>,
}

impl Mistakes<'_> {
  /// Records `message` at `span`, a span of the manifest.
  fn at(&mut self, span: Range<usize>, message: impl std::fmt::Display) {
    let before = self.text.get(..span.start).unwrap_or(self.text);
    let line = before.matches('\n').count() + 1;
    self.found.push(format!("{line}: {message}"));
  }

  /// `value`, the string of `key`, parsed as a `T`, or nothing after a mistake at its line: no
  /// setter is given a string it would panic on.
  fn parsed<T: Fragment>(&mut self, value: &Spanned<String>, key: &str) -> Option<T> {
    match fragment::parse::<T>(value.get_ref()) {
      Ok(parsed) => Some(parsed),
      Err(refused) => {
        let message = format!("`{key}` is not one: `{}`: {refused}", value.get_ref());
        self.at(value.span(), message);
        None
      }
    }
  }

  /// Every string of `values` parsed as [`parsed`](Self::parsed) parses one, or nothing when one is
  /// refused.
  fn all<T: Fragment>(&mut self, values: &[Spanned<String>], key: &str) -> Option<Vec<T>> {
    let parsed: Vec<T> = values
      .iter()
      .filter_map(|value| self.parsed(value, key))
      .collect();
    (parsed.len() == values.len()).then_some(parsed)
  }

  /// `value`, when `allowed` allows it; `what` says what `key` takes.
  fn checked(
    &mut self,
    value: &Spanned<String>,
    key: &str,
    allowed: impl Fn(&str) -> bool,
    what: &str,
  ) -> Option<String> {
    let text = value.get_ref();
    if allowed(text) {
      return Some(text.clone());
    }
    self.at(value.span(), format!("`{key}` is {what}, not `{text}`"));
    None
  }
}

/// The analysis's limits, the library's but for the keys `[analysis]` writes.
fn limits(written: Option<&RawAnalysis>) -> Limits {
  let mut limits = Limits::new();
  let Some(written) = written else {
    return limits;
  };
  macro_rules! set {
    ($($key:ident => $setter:ident),* $(,)?) => {
      $(if let Some(max) = written.$key {
        limits = limits.$setter(max);
      })*
    };
  }
  set!(
    max_definitions => with_max_definitions,
    max_modules => with_max_modules,
    max_module_depth => with_max_module_depth,
    max_path_segments => with_max_path_segments,
    max_use_depth => with_max_use_depth,
    max_glob_iterations => with_max_glob_iterations,
    max_globs => with_max_globs,
    max_field_arguments => with_max_field_arguments,
    max_directive_arguments => with_max_directive_arguments,
    max_type_wrappers => with_max_type_wrappers,
    max_generic_depth => with_max_generic_depth,
    max_instantiations => with_max_instantiations,
    max_substitutions => with_max_substitutions,
    max_bound_steps => with_max_bound_steps,
    max_value_steps => with_max_value_steps,
    max_expression_steps => with_max_expression_steps,
    max_values => with_max_values,
    max_implementation_steps => with_max_implementation_steps,
    max_source_bytes => with_max_source_bytes,
    max_diagnostics => with_max_diagnostics,
    max_near_miss_comparisons => with_max_near_miss_comparisons,
  );
  limits
}

/// The analysis's options, the library's but for the keys `[analysis]` writes.
fn analysis(written: Option<&RawAnalysis>) -> Options {
  let mut options = Options::new();
  let Some(written) = written else {
    return options;
  };
  if let Some(allow) = written.extern_collections_as_written {
    options = options.with_extern_collections_as_written(allow);
  }
  if let Some(judge) = written.judged_metadata {
    options = options.with_judged_metadata(judge);
  }
  if let Some(allow) = written.char_from_string {
    options = options.with_char_from_string(allow);
  }
  if let Some(allow) = written.rounded_float_constants {
    options = options.with_rounded_float_constants(allow);
  }
  if let Some(allow) = written.integer_operands_in_floats {
    options = options.with_integer_operands_in_floats(allow);
  }
  if let Some(arithmetic) = written.integer_arithmetic {
    options = options.with_integer_arithmetic(arithmetic.into());
  }
  options
}

/// The packages `written`, each name once and each dependency one of them.
fn packages(written: &[RawPackage], mistakes: &mut Mistakes<'_>) -> Vec<PackageSpec> {
  let mut names: Vec<&str> = Vec::with_capacity(written.len());
  for package in written {
    let name = package.name.get_ref().as_str();
    if names.contains(&name) {
      mistakes.at(
        package.name.span(),
        format!("two packages are named `{name}`"),
      );
    }
    names.push(name);
  }
  written
    .iter()
    .map(|package| {
      let mut dependencies = Vec::new();
      let mut declares = Vec::new();
      for dependency in &package.dependencies {
        let name = dependency.get_ref();
        match names.iter().position(|one| *one == name.as_str()) {
          Some(index) => {
            dependencies.push(index);
            declares.push(name.clone());
          }
          None => mistakes.at(
            dependency.span(),
            format!(
              "the package `{}` depends on `{name}`, which is no package of the manifest",
              package.name.get_ref()
            ),
          ),
        }
      }
      PackageSpec {
        name: package.name.get_ref().clone(),
        dir: package.dir.clone(),
        layout: package.layout.into(),
        tier: package.tier.into(),
        dependencies,
        declares,
      }
    })
    .collect()
}

/// The output `written`, or nothing after a mistake.
fn output_spec(
  written: &RawOutput,
  packages: &[PackageSpec],
  mistakes: &mut Mistakes<'_>,
) -> Option<OutputSpec> {
  let root = written.root.get_ref();
  let found = packages.iter().position(|package| &package.name == root);
  if found.is_none() {
    mistakes.at(
      written.root.span(),
      format!(
        "the output `{}` has the root `{root}`, which is no package of the manifest",
        written.file.get_ref()
      ),
    );
  }
  let options = options(written, mistakes);
  Some(OutputSpec {
    file: written.file.get_ref().clone(),
    root: found?,
    options,
  })
}

/// The GraphQL output `written`, or nothing after a mistake.
fn graphql_spec(
  written: &RawGraphql,
  packages: &[PackageSpec],
  mistakes: &mut Mistakes<'_>,
) -> Option<GraphqlSpec> {
  let root = written.root.get_ref();
  let found = packages.iter().position(|package| &package.name == root);
  if found.is_none() {
    mistakes.at(
      written.root.span(),
      format!(
        "the graphql output `{}` has the root `{root}`, which is no package of the manifest",
        written.file.get_ref()
      ),
    );
  }
  let mut options = CodegenOptions::new();
  if let Some(form) = written.base_form {
    options = options.with_base_form(form.into());
  }
  if let Some(names) = &written.base_names {
    options = options.with_base_names(base_names(names, mistakes));
  }
  let mut lowering = Lowering::new();
  if let Some(max) = written.max_rows {
    lowering = lowering.with_max_rows(max);
  }
  if let Some(max) = written.max_text_bytes {
    lowering = lowering.with_max_text_bytes(max);
  }
  if let Some(max) = written.max_nesting_depth {
    lowering = lowering.with_max_nesting_depth(max);
  }
  Some(GraphqlSpec {
    file: written.file.get_ref().clone(),
    root: found?,
    options,
    lowering,
  })
}

/// The options of the output `written`: the library's, but for `defined-at`, which is off unless
/// written, and for every other key the output writes.
fn options(written: &RawOutput, mistakes: &mut Mistakes<'_>) -> CodegenOptions {
  // In a file that is checked in, the line would change with every edit above an item.
  let mut options = CodegenOptions::new().with_defined_at(written.defined_at.unwrap_or(false));

  let codes: Vec<Code> = written
    .waive
    .iter()
    .filter_map(|code| {
      let found = catalogue().find(|one| one.as_str() == code.get_ref());
      if found.is_none() {
        mistakes.at(
          code.span(),
          format!("`waive`: smear has no code `{}`", code.get_ref()),
        );
      }
      found
    })
    .collect();
  options = options.with_waived(codes);

  if let Some(form) = written.base_form {
    options = options.with_base_form(form.into());
  }
  if let Some(names) = &written.base_names {
    options = options.with_base_names(base_names(names, mistakes));
  }
  if let Some(scope) = &written.scope
    && let Some(scope) = mistakes.parsed::<Ident>(scope, "scope")
  {
    options = options.with_scope(scope);
  }
  if let Some(vitrina) = &written.vitrina
    && let Some(vitrina) = mistakes.parsed::<Path>(vitrina, "vitrina")
  {
    options = options.with_vitrina(vitrina);
  }
  if let Some(tier) = written.tier {
    options = options.with_tier(Some(tier.into()));
  }
  if let Some(derives) = &written.derives {
    options = options.with_derives(self::derives(derives, mistakes));
  }
  if let Some(interfaces) = &written.interfaces {
    options = options.with_interfaces(self::interfaces(interfaces, mistakes));
  }
  if let Some(arguments) = &written.arguments {
    options = options.with_arguments(Some(self::arguments(arguments, mistakes)));
  }
  let stated: Vec<ExternPackage> = written
    .extern_packages
    .iter()
    .filter_map(|entry| extern_package(entry, mistakes))
    .collect();
  options = options.with_extern_packages(stated);
  if let Some(span_table) = written.span_table {
    options = options.with_span_table(span_table);
  }
  if let Some(default_impls) = written.default_impls {
    options = options.with_default_impls(default_impls);
  }
  if let Some(schema_defaults) = written.schema_defaults {
    options = options.with_schema_defaults(schema_defaults);
  }
  if let Some(display) = written.display {
    options = options.with_display(display);
  }
  if let Some(read) = written.default_directive_read {
    options = options.with_default_directive_read(read);
  }
  if let Some(serde) = &written.serde {
    options = options.with_serde(Some(self::serde(serde, mistakes)));
  }
  options
}

/// Every code smear reports with. Which of them a waiver can waive is the generator's to say.
fn catalogue() -> impl Iterator<Item = Code> {
  DiagnosticKind::ALL
    .iter()
    .map(DiagnosticKind::code)
    .chain(schema::ALL.iter().copied())
    .chain(CodegenKind::ALL.iter().map(CodegenKind::code))
}

/// Whether `name` is one GraphQL Name.
fn is_name(name: &str) -> bool {
  let mut bytes = name.bytes();
  bytes
    .next()
    .is_some_and(|first| first == b'_' || first.is_ascii_alphabetic())
    && bytes.all(|byte| byte == b'_' || byte.is_ascii_alphanumeric())
}

/// The base's names, the library's but for the keys `[output.base-names]` writes.
fn base_names(written: &RawBaseNames, mistakes: &mut Mistakes<'_>) -> BaseNames {
  let mut names = BaseNames::new();
  if let Some(package) = &written.package
    && let Some(package) = mistakes.checked(package, "package", is_name, "a GraphQL name")
  {
    names = names.with_package(package);
  }
  let file = |path: &str| {
    path
      .rsplit('/')
      .next()
      .and_then(|name| name.strip_suffix(".graphqlx"))
      .is_some_and(|stem| !stem.is_empty())
  };
  if let Some(path) = &written.file
    && let Some(path) = mistakes.checked(path, "file", file, "a `.graphqlx` file")
  {
    names = names.with_file(path);
  }
  let directive = |name: &str| is_name(name) && !SPECIFIED_DIRECTIVES.contains(&name);
  let what = "a GraphQL name that is none of GraphQL's own directives";
  if let Some(rust) = &written.rust
    && let Some(rust) = mistakes.checked(rust, "rust", directive, what)
  {
    names = names.with_rust(rust);
  }
  if let Some(default) = &written.default_directive
    && let Some(default) = mistakes.checked(default, "default-directive", directive, what)
  {
    names = names.with_default_directive(default);
  }
  let literal = |name: &str| is_name(name) && !BUILT_IN_SCALARS.contains(&name);
  if let Some(scalar) = &written.default_literal
    && let Some(scalar) = mistakes.checked(
      scalar,
      "default-literal",
      literal,
      "a GraphQL name that is none of GraphQL's built-in scalars",
    )
  {
    names = names.with_default_literal(scalar);
  }
  names
}

/// The derives, the library's but for the keys `[output.derives]` writes.
fn derives(written: &RawDerives, mistakes: &mut Mistakes<'_>) -> Derives {
  let mut derives = Derives::new();
  if let Some(paths) = &written.structs
    && let Some(paths) = mistakes.all::<Path>(paths, "structs")
  {
    derives = derives.with_structs(paths);
  }
  if let Some(paths) = &written.unit_enums
    && let Some(paths) = mistakes.all::<Path>(paths, "unit-enums")
  {
    derives = derives.with_unit_enums(paths);
  }
  if let Some(paths) = &written.value_enums
    && let Some(paths) = mistakes.all::<Path>(paths, "value-enums")
  {
    derives = derives.with_value_enums(paths);
  }
  derives
}

/// What the base writes for an interface, the library's but for the keys `[output.interfaces]`
/// writes.
fn interfaces(written: &RawInterfaces, mistakes: &mut Mistakes<'_>) -> InterfaceOptions {
  let mut interfaces = InterfaceOptions::new();
  if let Some(on) = written.ext_trait {
    interfaces = interfaces.with_ext_trait(on);
  }
  if let Some(on) = written.value_enum {
    interfaces = interfaces.with_value_enum(on);
  }
  if let Some(ext) = &written.ext_suffix
    && let Some(ext) = mistakes.checked(ext, "ext-suffix", is_suffix, SUFFIX)
  {
    interfaces = interfaces.with_ext_suffix(ext);
  }
  if let Some(value) = &written.value_suffix
    && let Some(value) = mistakes.checked(value, "value-suffix", is_suffix, SUFFIX)
  {
    interfaces = interfaces.with_value_suffix(value);
  }
  interfaces
}

/// How the structs of fields' arguments are named, the library's but for the key `[output.arguments]`
/// writes.
fn arguments(written: &RawArguments, mistakes: &mut Mistakes<'_>) -> ArgumentOptions {
  let mut arguments = ArgumentOptions::new();
  if let Some(suffix) = &written.suffix
    && let Some(suffix) = mistakes.checked(suffix, "suffix", is_suffix, SUFFIX)
  {
    arguments = arguments.with_suffix(suffix);
  }
  arguments
}

/// What a suffix of a made name is.
const SUFFIX: &str = "one or more ASCII letters, digits or `_`";

/// Whether `suffix` is [`SUFFIX`].
fn is_suffix(suffix: &str) -> bool {
  !suffix.is_empty()
    && suffix
      .bytes()
      .all(|byte| byte == b'_' || byte.is_ascii_alphanumeric())
}

/// How the output reads and writes serde's formats, the library's but for the keys `[output.serde]`
/// writes.
fn serde(written: &RawSerde, mistakes: &mut Mistakes<'_>) -> SerdeOptions {
  let mut serde = SerdeOptions::new();
  if let Some(on) = written.serialize {
    serde = serde.with_serialize(on);
  }
  if let Some(on) = written.deserialize {
    serde = serde.with_deserialize(on);
  }
  if let Some(path) = &written.path
    && let Some(path) = mistakes.parsed::<Path>(path, "path")
  {
    serde = serde.with_path(path);
  }
  serde
}

/// The package whose items another crate holds, or nothing after a mistake.
fn extern_package(written: &RawExtern, mistakes: &mut Mistakes<'_>) -> Option<ExternPackage> {
  let path = mistakes.parsed::<Path>(&written.path, "path")?;
  let first = path.segments.first().map(|first| first.ident.to_string());
  let rooted = match first.as_deref() {
    Some("crate") => path.leading_colon.is_none(),
    Some("self" | "super") | None => false,
    Some(_) => path.leading_colon.is_some(),
  };
  let bare = path
    .segments
    .iter()
    .all(|segment| segment.arguments.is_none());
  if !(rooted && bare) {
    mistakes.at(
      written.path.span(),
      format!(
        "`path` is a module's path that starts with `::` or `crate`, with no arguments, not `{}`",
        written.path.get_ref()
      ),
    );
    return None;
  }
  Some(ExternPackage::new(written.package.clone(), path))
}

/// The manifest as it is written.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct Raw {
  #[serde(default)]
  package: Vec<RawPackage>,
  #[serde(default)]
  output: Vec<RawOutput>,
  #[serde(default)]
  graphql: Vec<RawGraphql>,
  analysis: Option<RawAnalysis>,
}

/// A `[[package]]` as it is written.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawPackage {
  name: Spanned<String>,
  dir: String,
  layout: RawLayout,
  tier: RawTier,
  #[serde(default)]
  dependencies: Vec<Spanned<String>>,
}

/// An `[[output]]` as it is written.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawOutput {
  file: Spanned<String>,
  root: Spanned<String>,
  #[serde(default)]
  waive: Vec<Spanned<String>>,
  base_form: Option<RawForm>,
  base_names: Option<RawBaseNames>,
  scope: Option<Spanned<String>>,
  vitrina: Option<Spanned<String>>,
  tier: Option<RawTier>,
  derives: Option<RawDerives>,
  interfaces: Option<RawInterfaces>,
  arguments: Option<RawArguments>,
  #[serde(default)]
  extern_packages: Vec<RawExtern>,
  span_table: Option<bool>,
  defined_at: Option<bool>,
  default_impls: Option<bool>,
  schema_defaults: Option<bool>,
  display: Option<bool>,
  default_directive_read: Option<bool>,
  serde: Option<RawSerde>,
}

/// A `[[graphql]]` as it is written.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawGraphql {
  file: Spanned<String>,
  root: Spanned<String>,
  base_form: Option<RawForm>,
  base_names: Option<RawBaseNames>,
  max_rows: Option<u32>,
  max_text_bytes: Option<u32>,
  max_nesting_depth: Option<usize>,
}

/// `[output.base-names]`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawBaseNames {
  package: Option<Spanned<String>>,
  file: Option<Spanned<String>>,
  rust: Option<Spanned<String>>,
  default_directive: Option<Spanned<String>>,
  default_literal: Option<Spanned<String>>,
}

/// `[output.derives]`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawDerives {
  structs: Option<Vec<Spanned<String>>>,
  unit_enums: Option<Vec<Spanned<String>>>,
  value_enums: Option<Vec<Spanned<String>>>,
}

/// `[output.interfaces]`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawInterfaces {
  ext_trait: Option<bool>,
  value_enum: Option<bool>,
  ext_suffix: Option<Spanned<String>>,
  value_suffix: Option<Spanned<String>>,
}

/// `[output.arguments]`, which turns the structs on.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawArguments {
  suffix: Option<Spanned<String>>,
}

/// `[output.serde]`, which turns the switch on.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawSerde {
  serialize: Option<bool>,
  deserialize: Option<bool>,
  path: Option<Spanned<String>>,
}

/// One of `[[output.extern-packages]]`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawExtern {
  package: String,
  path: Spanned<String>,
}

/// `[analysis]`: smear's options and limits.
#[derive(Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
struct RawAnalysis {
  extern_collections_as_written: Option<bool>,
  judged_metadata: Option<bool>,
  char_from_string: Option<bool>,
  rounded_float_constants: Option<bool>,
  integer_operands_in_floats: Option<bool>,
  integer_arithmetic: Option<RawArithmetic>,
  max_definitions: Option<u32>,
  max_modules: Option<u32>,
  max_module_depth: Option<u32>,
  max_path_segments: Option<u32>,
  max_use_depth: Option<u32>,
  max_glob_iterations: Option<u32>,
  max_globs: Option<u32>,
  max_field_arguments: Option<u32>,
  max_directive_arguments: Option<u32>,
  max_type_wrappers: Option<u32>,
  max_generic_depth: Option<u32>,
  max_instantiations: Option<u32>,
  max_substitutions: Option<u32>,
  max_bound_steps: Option<u32>,
  max_value_steps: Option<u32>,
  max_expression_steps: Option<u32>,
  max_values: Option<u32>,
  max_implementation_steps: Option<u32>,
  max_source_bytes: Option<u32>,
  max_diagnostics: Option<u32>,
  max_near_miss_comparisons: Option<u32>,
}

/// `layout`.
#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "kebab-case")]
enum RawLayout {
  Flat,
  Directory,
}

impl From<RawLayout> for Layout {
  fn from(layout: RawLayout) -> Self {
    match layout {
      RawLayout::Flat => Self::Flat,
      RawLayout::Directory => Self::Directory,
    }
  }
}

/// `integer-arithmetic`.
#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "kebab-case")]
enum RawArithmetic {
  FinalValue,
  EveryStep,
  Rust,
}

impl From<RawArithmetic> for IntegerArithmetic {
  fn from(arithmetic: RawArithmetic) -> Self {
    match arithmetic {
      RawArithmetic::FinalValue => Self::FinalValue,
      RawArithmetic::EveryStep => Self::EveryStep,
      RawArithmetic::Rust => Self::Rust,
    }
  }
}

/// `tier`.
#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "kebab-case")]
enum RawTier {
  Core,
  Alloc,
  Std,
}

impl From<RawTier> for Tier {
  fn from(tier: RawTier) -> Self {
    match tier {
      RawTier::Core => Self::Core,
      RawTier::Alloc => Self::Alloc,
      RawTier::Std => Self::Std,
    }
  }
}

/// `base-form`.
#[derive(Clone, Copy, Deserialize)]
#[serde(rename_all = "kebab-case")]
enum RawForm {
  Package,
  File,
}

impl From<RawForm> for BaseForm {
  fn from(form: RawForm) -> Self {
    match form {
      RawForm::Package => Self::Package,
      RawForm::File => Self::File,
    }
  }
}
