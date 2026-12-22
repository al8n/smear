//! The file's module tree (design §10.1): its tier, the Rust names of its modules and items, the
//! paths between them (design §5.6), and the tree itself, assembled once every hook has run.

use std::collections::BTreeMap;

use proc_macro2::{Literal, Span};
use quote::ToTokens;
use smear_compiler::graphqlx::{Cx, DefId, Diagnostic, Model, ModuleId, PackageId, Tier};
use syn::{
  AttrStyle, Attribute, Expr, ExprLit, Ident, ItemEnum, Lit, Meta, MetaNameValue, Path, Visibility,
  ext::IdentExt,
};
use tokora::diagnostic::Location;

use crate::{
  CodegenOptions, DiagnosticKind,
  print::{self, Emitted},
  safe_ident::SafeIdent,
  walk::{Disposition, Kind},
};

/// The tree's tier, and the Rust names its paths are made of: each module's, and each emitted
/// definition's item's.
pub(crate) struct Tree {
  /// The tier the heap types are written for (design §5.6).
  #[expect(
    dead_code,
    reason = "the heap types' paths follow the tier, and the type mapping writes none yet"
  )]
  tier: Tier,
  /// Each module's name, by id: the package's name in snake_case for a package's root module, and
  /// its last path segment's otherwise.
  modules: Vec<ModuleName>,
  /// The name of each emitted definition's item: as written, since a type keeps its schema name.
  items: BTreeMap<DefId, SafeIdent>,
}

/// A module's Rust name, or why it has none.
enum ModuleName {
  /// Its name, spelled.
  Named(SafeIdent),
  /// A name no identifier spells, which this release does not write.
  Unwritable,
  /// A spelling a sibling's name has already, refused as `smear::codegen::model-error`.
  Taken,
}

impl Tree {
  /// The tree of the model's definitions, as `dispositions` emit them, under `options`.
  ///
  /// The tier is `options`' override, or else the greatest tier among the definitions emitted,
  /// `Core` when there is none.
  ///
  /// Each name is a [`SafeIdent`]. Rust holds a module's child modules and its items in one
  /// namespace, and the file's root holds the scope marker and each package's module: a name that
  /// reaches the spelling of one before it in the same scope, in id order, raw or not, is
  /// `smear::codegen::model-error` at itself, and has no name. `r#foo` and `foo` are one name.
  pub(crate) fn build(
    cx: &mut Cx<'_>,
    dispositions: &[Disposition],
    options: &CodegenOptions,
  ) -> Self {
    let model = cx.model();
    // Each scope's spellings, unraw, a scope by the module that holds it, and the file's root by
    // `None`.
    let mut taken: BTreeMap<(Option<ModuleId>, String), String> = BTreeMap::new();
    taken.insert(
      (None, options.scope().unraw().to_string()),
      String::from("the scope marker"),
    );

    let mut modules = Vec::with_capacity(model.modules().len() as usize);
    for id in model.modules() {
      let module = model.module(id);
      let name = match module.path().last() {
        Some(&segment) => model.name(segment),
        None => model.package(module.package()).name(),
      };
      let Some(name) = SafeIdent::snake_case(name) else {
        modules.push(ModuleName::Unwritable);
        continue;
      };
      let key = (module.parent(), name.ident().unraw().to_string());
      if let Some(sibling) = taken.get(&key) {
        let at = module
          .location()
          .unwrap_or_else(|| package_source(model, module.package()));
        collision(cx, at, &name, sibling);
        modules.push(ModuleName::Taken);
        continue;
      }
      taken.insert(key, format!("the module `{}`", name.original()));
      modules.push(ModuleName::Named(name));
    }

    let mut emitted: Option<Tier> = None;
    let mut items = BTreeMap::new();
    for id in model.defs() {
      let Some(Disposition::Emit(kind)) = dispositions.get(id.get() as usize).copied() else {
        continue;
      };
      let def = model.def(id);
      emitted = emitted.max(Some(def.tier()));
      // A kind this release does not know has no naming rule, and so no item a path reaches.
      if kind == Kind::Other {
        continue;
      }
      let Some(name) = SafeIdent::as_written(def.name()) else {
        continue;
      };
      let key = (Some(def.module()), name.ident().unraw().to_string());
      if let Some(sibling) = taken.get(&key) {
        collision(cx, def.location(), &name, sibling);
        continue;
      }
      taken.insert(key, format!("the definition `{}`", name.original()));
      items.insert(id, name);
    }

    Self {
      tier: options.tier().or(emitted).unwrap_or(Tier::Core),
      modules,
      items,
    }
  }

  /// `module`'s Rust name, or `None` when it has none.
  pub(crate) fn module_name(&self, module: ModuleId) -> Option<&Ident> {
    match self.modules.get(module.get() as usize)? {
      ModuleName::Named(name) => Some(name.ident()),
      ModuleName::Unwritable | ModuleName::Taken => None,
    }
  }

  /// Whether `module`'s name is one no identifier spells: a collision was refused already.
  fn unwritable(&self, module: ModuleId) -> bool {
    matches!(
      self.modules.get(module.get() as usize),
      Some(ModuleName::Unwritable)
    )
  }

  /// The path to `def`'s item from the module `from`, or from the tree's root module when `from` is
  /// `None` (design §5.6). It climbs to the root, with `self::` from the root itself and a `super::`
  /// for `from` and each module above it, and goes down through the package's module and the
  /// module path, even into `from` itself. `None` when `def` has no Rust item, or a name on the way
  /// cannot be written.
  pub(crate) fn path_to(&self, model: &Model, from: Option<ModuleId>, def: DefId) -> Option<Path> {
    let mut down = vec![self.items.get(&def)?.ident().clone()];
    let mut module = Some(model.def(def).module());
    while let Some(at) = module {
      down.push(self.module_name(at)?.clone());
      module = model.module(at).parent();
    }
    let mut segments = climb(model, from);
    segments.extend(down.into_iter().rev());
    Some(path(segments))
  }

  /// Assembles and prints the tree (design §10.1). Its root module holds the scope marker; then the
  /// identity impls, of which this release writes none; then each package's module that is written,
  /// in package order; then the `program` items. `modules` holds each module's items by id, in the
  /// order they are printed, and `program` the root module's own.
  ///
  /// A module is written when it holds an item, or a module below it does. A module this release
  /// cannot name is `smear::codegen::unsupported` at it, and is not written.
  ///
  /// Each item, the scope marker's included, crosses the one printing boundary, [`print::item`],
  /// at the depth it stands at: an item whose tokens no published text reads back as is
  /// `smear::codegen::model-error` at its origin, and is not written. A module's own lines, its
  /// description's doc comments, its `pub mod` line and its closing brace, are the base's, and are
  /// written here.
  pub(crate) fn assemble(
    &self,
    cx: &mut Cx<'_>,
    options: &CodegenOptions,
    mut modules: Vec<Vec<Emitted>>,
    program: Vec<Emitted>,
  ) -> String {
    let model = cx.model();
    let count = model.modules().len() as usize;

    // A module comes before every module below it in id order, so walking the ids backwards
    // reaches each module after all of those.
    let mut written = vec![false; count];
    for module in model.modules().into_iter().rev() {
      let index = module.get() as usize;
      if modules.get(index).is_some_and(|items| !items.is_empty()) {
        written[index] = true;
      }
      if written[index]
        && let Some(parent) = model.module(module).parent()
      {
        written[parent.get() as usize] = true;
      }
    }

    // Each written module's text, built after every module below it, at its depth.
    let mut built: Vec<Option<String>> = (0..count).map(|_| None).collect();
    for module in model.modules().into_iter().rev() {
      let index = module.get() as usize;
      if !written[index] {
        continue;
      }
      let view = model.module(module);
      let Some(name) = self.module_name(module) else {
        if !self.unwritable(module) {
          continue;
        }
        let at = view
          .location()
          .unwrap_or_else(|| package_source(model, view.package()));
        let kind = DiagnosticKind::Unsupported;
        cx.report(
          Diagnostic::builder(kind.code(), at)
            .severity(kind.severity())
            .message("this release writes no Rust name for this module")
            .build(),
        );
        continue;
      };
      let depth = view.path().len();
      let indent = print::INDENT.repeat(depth);
      let mut text = String::new();
      if let Some(description) = view.description() {
        for line in description.text().lines() {
          text.push_str(&doc_line(&indent, line));
        }
      }
      let mut body = String::new();
      let items = modules
        .get_mut(index)
        .map(core::mem::take)
        .unwrap_or_default();
      for item in &items {
        body.push_str(&published(cx, item, depth + 1));
      }
      for child in view.children() {
        if let Some(child) = built[child.get() as usize].take() {
          body.push_str(&child);
        }
      }
      // A module whose every child this release cannot name holds nothing, and is written on one
      // line, as prettyplease writes an empty module.
      if body.is_empty() {
        text.push_str(&format!("{indent}pub mod {name} {{}}\n"));
      } else {
        text.push_str(&format!("{indent}pub mod {name} {{\n{body}{indent}}}\n"));
      }
      built[index] = Some(text);
    }

    let scope = syn::Item::Enum(scope_item(options));
    let scope = Emitted {
      tokens: scope.to_token_stream(),
      item: scope,
      at: package_source(model, model.root_package()),
    };
    // The scope marker's name is the options', and no hook's: it is checked as every item's tokens
    // are before they are emitted, so that a name rustc would normalize is refused here.
    let mut out = if let Some(unspellable) = print::unspellable(&scope.tokens) {
      let kind = DiagnosticKind::ModelError;
      cx.report(
        Diagnostic::builder(kind.code(), scope.at)
          .severity(kind.severity())
          .message(unspellable.describe("the tokens of the scope marker"))
          .help("the scope marker's name is `CodegenOptions::with_scope`'s")
          .build(),
      );
      String::new()
    } else {
      published(cx, &scope, 0)
    };
    for package in model.packages() {
      let root = model.package(package).root_module();
      if let Some(module) = built[root.get() as usize].take() {
        out.push_str(&module);
      }
    }
    for item in &program {
      out.push_str(&published(cx, item, 0));
    }
    out
  }
}

/// The path from the module `from` to the tree's scope marker, `scope`, as
/// [`Tree::path_to`] climbs.
pub(crate) fn scope_path(model: &Model, from: Option<ModuleId>, scope: Ident) -> Path {
  let mut segments = climb(model, from);
  segments.push(scope);
  path(segments)
}

/// The whole of `package`'s package source: where a report about the package stands.
pub(crate) fn package_source(model: &Model, package: PackageId) -> Location {
  // Every package's sources start with its package source.
  let source = model.package(package).sources().into_iter().next();
  Location::entire(source.map_or(0, |source| source.get()))
}

/// The climb from `from` to the tree's root module: `self` from the root, and otherwise one `super`
/// for the module and each one above it, its package's module included.
fn climb(model: &Model, from: Option<ModuleId>) -> Vec<Ident> {
  match from {
    None => vec![Ident::new("self", Span::call_site())],
    Some(module) => {
      let depth = 1 + model.module(module).path().len();
      (0..depth)
        .map(|_| Ident::new("super", Span::call_site()))
        .collect()
    }
  }
}

/// The relative path of `segments`.
fn path(segments: Vec<Ident>) -> Path {
  Path {
    leading_colon: None,
    segments: segments.into_iter().map(syn::PathSegment::from).collect(),
  }
}

/// Reports `name`, whose spelling `sibling` holds in the same scope already, at `at`.
fn collision(cx: &mut Cx<'_>, at: Location, name: &SafeIdent, sibling: &str) {
  let kind = DiagnosticKind::ModelError;
  cx.report(
    Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(format!(
        "`{}` is spelled `{}` in Rust, which {sibling} is spelled in the same scope already",
        name.original(),
        name.ident()
      ))
      .help(
        "Rust holds a module's modules and items in one namespace: rename one of them in the \
         schema",
      )
      .build(),
  );
}

/// `emitted`'s published text at `depth`, or nothing, `smear::codegen::model-error` at its origin
/// reported, when no text reads back as its tokens.
fn published(cx: &mut Cx<'_>, emitted: &Emitted, depth: usize) -> String {
  if let Some(text) = print::item(&emitted.item, &emitted.tokens, depth) {
    return text;
  }
  let kind = DiagnosticKind::ModelError;
  cx.report(
    Diagnostic::builder(kind.code(), emitted.at)
      .severity(kind.severity())
      .message(
        "no text of this item reads back as its tokens, prettyplease's or their own: rustc's \
         lexer refuses the text under Rust 2024, or reads other tokens from it, so no source \
         spells them",
      )
      .help(
        "a hook returned the item: build its tokens so that their text reads back as them; a \
         joint `/` before `*`, `##`, a mark joint before a token that is no mark, and a literal \
         that holds a bidi control or a carriage return written out, are among what does not",
      )
      .build(),
  );
  String::new()
}

/// One line of a module's description as a doc comment at `indent`, as prettyplease writes a doc
/// attribute: `/// line`; or `#[doc = "…"]`, its value escaped, for a line that holds a carriage
/// return, which no line comment may, or a bidi control, which rustc refuses written out in a
/// comment.
fn doc_line(indent: &str, line: &str) -> String {
  let value = if line.is_empty() {
    String::new()
  } else {
    format!(" {line}")
  };
  if print::holds_controls(&value) {
    format!("{indent}#[doc = {}]\n", Literal::string(&value))
  } else {
    format!("{indent}///{value}\n")
  }
}

/// The scope marker, `pub enum Scope {}` under the name `options` give it, with design §10.1's
/// docs, which name `vitrina::Nullness` in code font and never as a link.
fn scope_item(options: &CodegenOptions) -> ItemEnum {
  let scope = options.scope();
  let docs = [
    String::from("The scope of this tree's `vitrina::Nullness` impls."),
    String::new(),
    String::from(
      "A type that Rust code passes to a parameter this schema reads as `T!`, and that this tree \
       does",
    ),
    format!(
      "not implement, takes `impl vitrina::Nullness<{scope}> for MyType {{ type NonNull = Self; }}` \
       in"
    ),
    String::from("this crate, or in the crate that defines `MyType`."),
  ];
  ItemEnum {
    attrs: docs.iter().map(|line| doc(line)).collect(),
    vis: Visibility::Public(Default::default()),
    enum_token: Default::default(),
    ident: scope,
    generics: syn::Generics::default(),
    brace_token: Default::default(),
    variants: syn::punctuated::Punctuated::new(),
  }
}

/// `#[doc = " line"]`, which prints as `/// line`, its literal escaped as rustc hands that doc
/// comment to a procedural macro ([`print::lexer::doc_literal`]); an empty line prints as `///`.
fn doc(line: &str) -> Attribute {
  let text = if line.is_empty() {
    String::new()
  } else {
    format!(" {line}")
  };
  Attribute {
    pound_token: Default::default(),
    style: AttrStyle::Outer,
    bracket_token: Default::default(),
    meta: Meta::NameValue(MetaNameValue {
      path: Path::from(Ident::new("doc", Span::call_site())),
      eq_token: Default::default(),
      value: Expr::Lit(ExprLit {
        attrs: Vec::new(),
        lit: Lit::new(print::lexer::doc_literal(&text)),
      }),
    }),
  }
}

#[cfg(test)]
mod tests;
