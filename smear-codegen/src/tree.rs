//! The file's module tree (design §10.1): its tier, the Rust names of its modules and items, the
//! paths between them (design §5.6), and the tree itself, assembled once every hook has run.

use std::collections::BTreeMap;

use heck::ToSnakeCase;
use proc_macro2::Span;
use smear_compiler::graphqlx::{
  Cx, DefId, Description, Diagnostic, Model, ModuleId, PackageId, Tier,
};
use syn::{
  AttrStyle, Attribute, Expr, ExprLit, Ident, ItemEnum, ItemMod, Lit, LitStr, Meta, MetaNameValue,
  Path, Visibility,
};
use tokora::diagnostic::Location;

use crate::{
  CodegenOptions, DiagnosticKind, keyword,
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
  /// its last path segment's otherwise. `None` for a name this release cannot write in Rust.
  modules: Vec<Option<Ident>>,
  /// The name of each emitted definition's item: as written, since a type keeps its schema name.
  items: BTreeMap<DefId, Ident>,
}

impl Tree {
  /// The tree of `model`'s definitions, as `dispositions` emit them, under `options`.
  ///
  /// The tier is `options`' override, or else the greatest tier among the definitions emitted,
  /// `Core` when there is none.
  pub(crate) fn build(
    model: &Model,
    dispositions: &[Disposition],
    options: &CodegenOptions,
  ) -> Self {
    let modules = model
      .modules()
      .into_iter()
      .map(|id| {
        let module = model.module(id);
        let name = match module.path().last() {
          Some(&segment) => model.name(segment),
          None => model.package(module.package()).name(),
        };
        identifier(&name.to_snake_case())
      })
      .collect();

    let mut emitted: Option<Tier> = None;
    let mut items = BTreeMap::new();
    for id in model.defs() {
      let Some(Disposition::Emit(kind)) = dispositions.get(id.get() as usize).copied() else {
        continue;
      };
      let def = model.def(id);
      emitted = emitted.max(Some(def.tier()));
      // A kind this release does not know has no naming rule, and so no item a path reaches.
      if kind != Kind::Other
        && let Some(name) = identifier(def.name())
      {
        items.insert(id, name);
      }
    }

    Self {
      tier: options.tier().or(emitted).unwrap_or(Tier::Core),
      modules,
      items,
    }
  }

  /// `module`'s Rust name, or `None` when this release cannot write it.
  pub(crate) fn module_name(&self, module: ModuleId) -> Option<&Ident> {
    self.modules.get(module.get() as usize)?.as_ref()
  }

  /// The path to `def`'s item from the module `from`, or from the tree's root module when `from` is
  /// `None` (design §5.6). It climbs to the root, with `self::` from the root itself and a `super::`
  /// for `from` and each module above it, and goes down through the package's module and the
  /// module path, even into `from` itself. `None` when `def` has no Rust item, or a name on the way
  /// cannot be written.
  pub(crate) fn path_to(&self, model: &Model, from: Option<ModuleId>, def: DefId) -> Option<Path> {
    let mut down = vec![self.items.get(&def)?.clone()];
    let mut module = Some(model.def(def).module());
    while let Some(at) = module {
      down.push(self.module_name(at)?.clone());
      module = model.module(at).parent();
    }
    let mut segments = climb(model, from);
    segments.extend(down.into_iter().rev());
    Some(path(segments))
  }

  /// Assembles the tree (design §10.1). Its root module holds the scope marker; then the identity
  /// impls, of which this release writes none; then each package's module that is written, in
  /// package order; then the `program` items. `modules` holds each module's items by id, in the
  /// order they are printed, and `program` the root module's own.
  ///
  /// A module is written when it holds an item, or a module below it does. A module this release
  /// cannot name is `smear::codegen::unsupported` at it, and is not written.
  pub(crate) fn assemble(
    &self,
    cx: &mut Cx<'_>,
    options: &CodegenOptions,
    mut modules: Vec<Vec<syn::Item>>,
    program: Vec<syn::Item>,
  ) -> syn::File {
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

    let mut built: Vec<Option<ItemMod>> = (0..count).map(|_| None).collect();
    for module in model.modules().into_iter().rev() {
      let index = module.get() as usize;
      if !written[index] {
        continue;
      }
      let view = model.module(module);
      let Some(name) = self.module_name(module) else {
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
      let mut items = modules
        .get_mut(index)
        .map(core::mem::take)
        .unwrap_or_default();
      for child in view.children() {
        if let Some(child) = built[child.get() as usize].take() {
          items.push(syn::Item::Mod(child));
        }
      }
      built[index] = Some(module_item(
        name.clone(),
        description_docs(view.description()),
        items,
      ));
    }

    let mut items = vec![syn::Item::Enum(scope_item(options))];
    for package in model.packages() {
      let root = model.package(package).root_module();
      if let Some(module) = built[root.get() as usize].take() {
        items.push(syn::Item::Mod(module));
      }
    }
    items.extend(program);
    syn::File {
      shebang: None,
      frontmatter: None,
      attrs: Vec::new(),
      items,
    }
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

/// `text` as a Rust identifier of Rust 2024, the output's edition: as it is, or raw when it is a
/// keyword that a raw identifier may spell, `gen` among them, which syn reads as an identifier.
/// `None` when it can be neither, as `self` and `_` cannot.
fn identifier(text: &str) -> Option<Ident> {
  let raw = || syn::parse_str::<Ident>(&format!("r#{text}")).ok();
  if keyword::unread(text) {
    return raw();
  }
  syn::parse_str::<Ident>(text).ok().or_else(raw)
}

/// `pub mod name { items }`, with `attrs`.
fn module_item(name: Ident, attrs: Vec<Attribute>, items: Vec<syn::Item>) -> ItemMod {
  ItemMod {
    attrs,
    vis: Visibility::Public(Default::default()),
    unsafety: None,
    mod_token: Default::default(),
    ident: name,
    content: Some((Default::default(), items)),
    semi: None,
  }
}

/// A module's description, as its docs: one doc line for each of its lines.
fn description_docs(description: Option<Description<'_>>) -> Vec<Attribute> {
  description.map_or_else(Vec::new, |description| {
    description.text().lines().map(doc).collect()
  })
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

/// `#[doc = " line"]`, which prints as `/// line`; an empty line prints as `///`.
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
        lit: Lit::Str(LitStr::new(&text, Span::call_site())),
      }),
    }),
  }
}

#[cfg(test)]
mod tests;
