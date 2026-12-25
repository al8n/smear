//! What a downstream registers from Rust, as the GraphQLx source it stands for.
//!
//! A [`Downstream`] writes text, and nothing here reads it back: smear's analysis reads it as it
//! reads any file, so a mistake in what was registered has a file, a line and a column.
//! [`build::Schema::with_downstreams`](crate::build::Schema::with_downstreams) adds it to a build.

use std::fmt::Write as _;

use smear_compiler::graphqlx::{Collection, Tier};

use crate::{BaseForm, CodegenOptions, options::is_name};

/// What one downstream adds to every schema: a package of its own, with definitions and with
/// scalars bound to Rust types, and routes for types that exist already.
///
/// Each is GraphQLx source, which this value writes and owns. It applies the base's directive by the
/// name, and in the form, that the options it was made from give: options changed after it, to
/// another name or form, give a directive that nobody defines, which smear reports as
/// `undefined-directive` in the registered file.
///
/// In the Package form the definitions and scalars are a package named [`package`](Self::package),
/// which every package of the program declares, so a schema writes `use ^::<package>::<Name>`, or
/// `^::<package>::<Name>`. In the File form they are one more file of the root package, so a root
/// that defines a name of theirs is a duplicate.
///
/// # Examples
///
/// ```
/// use smear_codegen::{Base, CodegenOptions, Downstream, Scalar, build::Schema, graphqlx::{
///   Layout, Limits, Options, Package, SourceFile, Tier,
/// }};
///
/// let options = CodegenOptions::new();
/// let query = Downstream::new("query", &options)
///   .with_scalar(Scalar::new("Money", "rust_decimal::Decimal", Tier::Alloc).with_literal("query::money"))
///   .with_route("^::alloc::string", "String");
/// let generator = Base::new(options);
/// let root = Package::new("app", Layout::Flat, Tier::Std).with_files([SourceFile::new(
///   "schema.graphqlx",
///   "type Query { total: ^::query::Money  name: string }",
/// )]);
/// let downstreams = [&query];
/// let schema = Schema::new(&generator, &root, &[]).with_downstreams(&downstreams);
/// let analysis = schema.analyze(&Limits::new(), &Options::new());
/// let output = schema.generate(&analysis);
/// let file = output.file().expect("a file");
/// assert!(file.contains("rust_decimal::Decimal"));
/// ```
#[derive(Clone, Debug)]
pub struct Downstream {
  package: String,
  file: String,
  /// The base's directive, as a path from any file: `^::codegen::rust`, or `~::rust`.
  directive: String,
  /// The definitions, then the scalars, which [`text`](Self::text) joins.
  definitions: String,
  scalars: String,
  text: String,
  routes_file: String,
  routes: String,
}

impl Downstream {
  /// The downstream `package`, for a run under `options`: its text applies the base's directive by
  /// the name, and in the form, that `options` give.
  ///
  /// # Panics
  ///
  /// If `package` is not one GraphQL Name.
  #[must_use]
  pub fn new(package: impl Into<String>, options: &CodegenOptions) -> Self {
    let package = named(package.into(), "Downstream::new");
    let names = options.base_names();
    let (file, directive) = match options.base_form() {
      BaseForm::Package => (
        String::from("builtin.graphqlx"),
        format!("^::{}::{}", names.package(), names.rust()),
      ),
      BaseForm::File => (
        format!("{package}-builtin.graphqlx"),
        format!("~::{}", names.rust()),
      ),
    };
    Self {
      routes_file: format!("{package}-routes.graphqlx"),
      package,
      file,
      directive,
      definitions: String::new(),
      scalars: String::new(),
      text: String::new(),
      routes: String::new(),
    }
  }

  /// The same downstream, with its definitions and scalars in the file `path`, in place of
  /// `builtin.graphqlx`, or, in the File form, `<package>-builtin.graphqlx`: there the files of two
  /// downstreams stand in one package.
  #[must_use]
  pub fn with_file(mut self, path: impl Into<String>) -> Self {
    self.file = path.into();
    self
  }

  /// The same downstream, with the GraphQLx definitions of `text` after the definitions given
  /// before, kept as written. They stand before the scalars.
  ///
  /// A type defined here is written into the tree of every consumer, as any supplied package's is,
  /// unless [`CodegenOptions::with_extern_packages`] states where its items are held.
  #[must_use]
  pub fn with_definitions(mut self, text: &str) -> Self {
    self.definitions.push_str(text);
    self.definitions.push('\n');
    self.join();
    self
  }

  /// The same downstream, with `scalar` after the scalars given before.
  #[must_use]
  pub fn with_scalar(mut self, scalar: Scalar) -> Self {
    scalar.write(&self.directive, &mut self.scalars);
    self.join();
    self
  }

  /// The same downstream, where every position of the type `of` has the Rust type `rust_type`,
  /// unless the position says otherwise. `of` is a path as the root package's own files would write
  /// it: `string`, `^::geo::Point`.
  ///
  /// # Panics
  ///
  /// If `of` is not names apart by `::`, after `^::`, `~::` or nothing.
  #[must_use]
  pub fn with_route(mut self, of: &str, rust_type: &str) -> Self {
    let path = of
      .strip_prefix("^::")
      .or_else(|| of.strip_prefix("~::"))
      .unwrap_or(of);
    assert!(
      path.split("::").all(is_name),
      "`Downstream::with_route({of:?})`: the type is a path, names apart by `::`, after `^::`, \
       `~::` or nothing"
    );
    self.routes.push_str("extend schema @repr(for: ");
    self.routes.push_str(of);
    self.routes.push_str(", lang: \"rust\", type: ");
    string(rust_type, &mut self.routes);
    self.routes.push_str(")\n");
    self
  }

  /// The downstream's name.
  #[inline]
  pub fn package(&self) -> &str {
    &self.package
  }

  /// The file the definitions and scalars stand in.
  #[inline]
  pub fn file(&self) -> &str {
    &self.file
  }

  /// The definitions' and scalars' text, empty with neither.
  #[inline]
  pub fn text(&self) -> &str {
    &self.text
  }

  /// The root package's file that holds the routes, and its text; `None` with no route.
  #[inline]
  pub fn routes(&self) -> Option<(&str, &str)> {
    (!self.routes.is_empty()).then_some((self.routes_file.as_str(), self.routes.as_str()))
  }

  fn join(&mut self) {
    self.text.clear();
    self.text.push_str(&self.definitions);
    self.text.push_str(&self.scalars);
  }
}

/// A scalar bound to a Rust type.
///
/// The type and what is said of it are kept as given: the analysis and the generator judge them
/// where they read them, at their place in the registered file.
#[derive(Clone, Debug)]
pub struct Scalar {
  name: String,
  rust_type: String,
  tier: Tier,
  description: Option<String>,
  params: Vec<String>,
  map_key: bool,
  collection: Option<Collection>,
  /// The view's type, its function, and whether that is a `const fn`.
  view: Option<(String, String, bool)>,
  copy: bool,
  /// The literal's function, and whether it is a `const fn`.
  literal: Option<(String, bool)>,
}

impl Scalar {
  /// The scalar `name`, held by the Rust type `rust_type`, which needs `tier`.
  ///
  /// # Panics
  ///
  /// If `name` is not one GraphQL Name.
  #[must_use]
  pub fn new(name: &str, rust_type: &str, tier: Tier) -> Self {
    Self {
      name: named(name.into(), "Scalar::new"),
      rust_type: rust_type.into(),
      tier,
      description: None,
      params: Vec::new(),
      map_key: false,
      collection: None,
      view: None,
      copy: false,
      literal: None,
    }
  }

  /// The same scalar, described by `text`.
  #[must_use]
  pub fn with_description(mut self, text: &str) -> Self {
    self.description = Some(text.into());
    self
  }

  /// The same scalar, with the type parameters `names`: its Rust type is then a bare path.
  ///
  /// # Panics
  ///
  /// If one of `names` is not one GraphQL Name.
  #[must_use]
  pub fn with_params(mut self, names: &[&str]) -> Self {
    self.params = names
      .iter()
      .map(|&name| named(name.into(), "Scalar::with_params"))
      .collect();
    self
  }

  /// The same scalar, which may be a map's key and a set's member: `implements MapKey`.
  #[must_use]
  pub fn with_map_key(mut self) -> Self {
    self.map_key = true;
    self
  }

  /// The same scalar, a map or a set, whose Rust type implements vitrina's trait for one.
  #[must_use]
  pub fn with_collection(mut self, collection: Collection) -> Self {
    self.collection = Some(collection);
    self
  }

  /// The same scalar, viewed as the Rust type `view`, which the function `via` makes.
  #[must_use]
  pub fn with_view(mut self, view: &str, via: &str) -> Self {
    self.view = Some((view.into(), via.into(), false));
    self
  }

  /// [`with_view`](Self::with_view), where `via` is a `const fn`.
  #[must_use]
  pub fn with_const_view(mut self, view: &str, via: &str) -> Self {
    self.view = Some((view.into(), via.into(), true));
    self
  }

  /// The same scalar, whose Rust type is `Copy`, and views by value.
  #[must_use]
  pub fn with_copy(mut self) -> Self {
    self.copy = true;
    self
  }

  /// The same scalar, whose value the function at `path` makes from a schema literal.
  #[must_use]
  pub fn with_literal(mut self, path: &str) -> Self {
    self.literal = Some((path.into(), false));
    self
  }

  /// [`with_literal`](Self::with_literal), where the function is a `const fn`.
  #[must_use]
  pub fn with_const_literal(mut self, path: &str) -> Self {
    self.literal = Some((path.into(), true));
    self
  }

  /// Writes the scalar's definition to `out`, one line, with the base's directive at `directive`.
  fn write(&self, directive: &str, out: &mut String) {
    if let Some(description) = &self.description {
      string(description, out);
      out.push(' ');
    }
    out.push_str("scalar ");
    out.push_str(&self.name);
    if !self.params.is_empty() {
      out.push('<');
      out.push_str(&self.params.join(", "));
      out.push('>');
    }
    if self.map_key {
      out.push_str(" implements MapKey");
    }
    match self.collection {
      Some(Collection::Set) => out.push_str(" @set"),
      Some(_) => out.push_str(" @map"),
      None => {}
    }
    out.push_str(" @extern(lang: \"rust\", type: ");
    string(&self.rust_type, out);
    out.push_str(", tier: ");
    out.push_str(match self.tier {
      Tier::Core => "CORE",
      Tier::Alloc => "ALLOC",
      _ => "STD",
    });
    out.push(')');

    let mut facts: Vec<String> = Vec::new();
    let quoted = |key: &str, value: &str| {
      let mut fact = format!("{key}: ");
      string(value, &mut fact);
      fact
    };
    if let Some((view, via, constant)) = &self.view {
      facts.push(quoted("view", view));
      facts.push(quoted("via", via));
      if *constant {
        facts.push(String::from("viaConst: true"));
      }
    }
    if self.copy {
      facts.push(String::from("copy: true"));
    }
    if let Some((path, constant)) = &self.literal {
      facts.push(quoted("literal", path));
      if *constant {
        facts.push(String::from("literalConst: true"));
      }
    }
    if self.collection.is_some() {
      facts.push(String::from("collection: true"));
    }
    if !facts.is_empty() {
      out.push_str(" @");
      out.push_str(directive);
      out.push('(');
      out.push_str(&facts.join(", "));
      out.push(')');
    }
    out.push('\n');
  }
}

/// `name`, which `setter` was given, once it is checked to be one GraphQL Name.
///
/// # Panics
///
/// If it is not.
fn named(name: String, setter: &str) -> String {
  assert!(
    is_name(&name),
    "`{setter}({name:?})`: a name is one GraphQL Name, a letter or `_` and then letters, digits \
     and `_`, with nothing before or after it"
  );
  name
}

/// Writes `value` to `out` as a GraphQL string: quoted, with `"`, `\` and every control character
/// escaped.
fn string(value: &str, out: &mut String) {
  out.push('"');
  for character in value.chars() {
    match character {
      '"' | '\\' => {
        out.push('\\');
        out.push(character);
      }
      control if control.is_control() => {
        // Writing to a `String` cannot fail; every control character is below U+0100.
        let _ = write!(out, "\\u{:04X}", u32::from(control));
      }
      other => out.push(other),
    }
  }
  out.push('"');
}

#[cfg(test)]
mod tests;
