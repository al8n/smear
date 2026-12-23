//! The file's module tree (design §10.1): its tier, the Rust names of its modules and items, the
//! paths between them (design §5.6), and the tree itself, assembled once every hook has run.

use std::collections::BTreeMap;

use proc_macro2::{Literal, Span};
use quote::ToTokens;
use smear_compiler::graphqlx::{Cx, DefId, Diagnostic, Model, ModuleId, PackageId, Tier};
use syn::{Ident, ItemEnum, Path, Visibility, ext::IdentExt, parse_quote};
use tokora::diagnostic::Location;

use crate::{
  CodegenOptions, DiagnosticKind, WrittenDef,
  docs::attribute,
  names::Names,
  outline::{Outline, Whose, package_of},
  plugin::By,
  print::{self, Emitted},
  spans::Page,
  walk::Disposition,
};

/// One standard heap type or macro whose path follows the tree's tier (design §5.6).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Heap {
  /// `Vec`.
  Vec,
  /// `Box`.
  Box,
  /// `vec!` macro path.
  VecMacro,
  /// `BTreeMap`.
  BTreeMap,
  /// `BTreeSet`.
  BTreeSet,
  /// `HashMap`.
  HashMap,
  /// `HashSet`.
  HashSet,
  /// `String`.
  String,
}

impl Heap {
  /// The name a program writes.
  pub(crate) const fn name(self) -> &'static str {
    match self {
      Self::Vec => "Vec",
      Self::Box => "Box",
      Self::VecMacro => "vec!",
      Self::BTreeMap => "BTreeMap",
      Self::BTreeSet => "BTreeSet",
      Self::HashMap => "HashMap",
      Self::HashSet => "HashSet",
      Self::String => "String",
    }
  }
}

/// The tree's tier, and the Rust names its paths are made of: each module's, and each emitted
/// definition's item's.
pub(crate) struct Tree {
  /// The tier the heap types are written for (design §5.6).
  tier: Tier,
  /// Each module's Rust name, by id, taken from stage 4 (`Names`).
  modules: Vec<Option<Ident>>,
  /// Each emitted definition's Rust item name, taken from stage 4 (`Names`).
  items: BTreeMap<DefId, Ident>,
  /// The path to the item of each definition of a package whose items are elsewhere.
  elsewhere: BTreeMap<DefId, Path>,
  /// The path to the value enum of each interface that another run of this build wrote with one.
  values: BTreeMap<DefId, Path>,
  /// Whether each item that another run of this build wrote is `Copy`.
  copies: BTreeMap<DefId, bool>,
}

impl Tree {
  /// Stage 5: the tree of the model's definitions, as `outline` places them and `names` name
  /// them, under `options`.
  ///
  /// The tier is `options`' override, or else the greater of the root package's declared tier and
  /// the greatest `Def::tier()` among the definitions emitted (design §5.6).
  pub(crate) fn build(
    model: &Model,
    outline: &Outline,
    names: &Names,
    options: &CodegenOptions,
  ) -> Self {
    let modules = model
      .modules()
      .into_iter()
      .map(|id| names.module(id).cloned())
      .collect();

    let mut inferred = model.package(model.root_package()).tier();
    let mut items = BTreeMap::new();
    let mut elsewhere = BTreeMap::new();
    let mut values = BTreeMap::new();
    let mut copies = BTreeMap::new();
    for id in model.defs() {
      match outline.disposition(id) {
        Disposition::Emit(_) => {}
        Disposition::Extern(_) => {
          let found = outline.found(id);
          if let Some(copy) = found.and_then(|item| item.derives("Copy")) {
            copies.insert(id, copy);
          }
          if let Some(value) = found.and_then(WrittenDef::value_path) {
            values.insert(id, value);
          }
          let path = found
            .map(WrittenDef::path)
            .or_else(|| path_elsewhere(model, outline, names, id));
          if let Some(path) = path {
            elsewhere.insert(id, path);
          }
          continue;
        }
        _ => continue,
      }
      inferred = inferred.max(model.def(id).tier());
      if let Some(name) = names.def(id) {
        items.insert(id, name.clone());
      }
    }

    Self {
      tier: options.tier().unwrap_or(inferred),
      modules,
      items,
      elsewhere,
      values,
      copies,
    }
  }

  /// The tier the tree's heap paths follow (design §5.6).
  #[inline]
  pub(crate) const fn tier(&self) -> Tier {
    self.tier
  }

  /// The absolute path to `heap` for the tree's tier, or `None` when the tier has none (plan §1
  /// row 22, PG7): `Core` has no heap paths, and `Alloc` has none for `HashMap` or `HashSet`.
  pub(crate) fn heap(&self, heap: Heap) -> Option<Path> {
    heap_path(self.tier, heap)
  }

  /// `module`'s Rust name, or `None` when it has none.
  pub(crate) fn module_name(&self, module: ModuleId) -> Option<&Ident> {
    self.modules.get(module.get() as usize)?.as_ref()
  }

  /// The path to `def`'s item from the module `from`, or from the tree's root module when `from` is
  /// `None` (design §5.6). It climbs to the root, with `self::` from the root itself and a `super::`
  /// for `from` and each module above it, and goes down through the package's module and the
  /// module path, even into `from` itself. `None` when `def` has no Rust item, or a name on the way
  /// cannot be written.
  ///
  /// An item elsewhere is at one absolute path, from every module.
  pub(crate) fn path_to(&self, model: &Model, from: Option<ModuleId>, def: DefId) -> Option<Path> {
    if let Some(path) = self.elsewhere.get(&def) {
      return Some(path.clone());
    }
    let name = self.items.get(&def)?.clone();
    self.path_in(model, from, model.def(def).module(), name)
  }

  /// The path to the value enum of the interface `def`, which another run of this build wrote.
  pub(crate) fn value_elsewhere(&self, def: DefId) -> Option<&Path> {
    self.values.get(&def)
  }

  /// Whether `def`'s item, which another run of this build wrote, is `Copy`; `None` for any other.
  pub(crate) fn is_copy(&self, def: DefId) -> Option<bool> {
    self.copies.get(&def).copied()
  }

  /// The path from the module `from` to the item `name` of `module`, as [`path_to`](Self::path_to)
  /// spells one, whether or not the module holds it.
  pub(crate) fn path_in(
    &self,
    model: &Model,
    from: Option<ModuleId>,
    module: ModuleId,
    name: Ident,
  ) -> Option<Path> {
    let mut down = vec![name];
    let mut module = Some(module);
    while let Some(at) = module {
      down.push(self.module_name(at)?.clone());
      module = model.module(at).parent();
    }
    let mut segments = climb(model, from);
    segments.extend(down.into_iter().rev());
    Some(path(segments))
  }

  /// The tree's modules and items by name, the value enums and the structs of fields' arguments that `names`
  /// hold among them.
  pub(crate) fn index(&self, model: &Model, names: &Names) -> Index {
    let modules = model.modules().into_iter().filter_map(|module| {
      let name = self.module_name(module)?.unraw().to_string();
      let parent = model.module(module).parent();
      Some(((parent, name), Named::Module(module)))
    });
    let items = self.items.iter().map(|(&def, name)| {
      let module = Some(model.def(def).module());
      (
        (module, name.unraw().to_string()),
        Named::Item(Whose::Def(def), 0),
      )
    });
    let values = names.values().map(|((def, at), name)| {
      let module = Some(model.def(def).module());
      (
        (module, name.unraw().to_string()),
        Named::Item(Whose::Def(def), at),
      )
    });
    let arguments = names.all_arguments().map(|(field, name)| {
      let owner = model.def(model.member(field).owner());
      let key = (Some(owner.module()), name.unraw().to_string());
      (key, Named::Item(Whose::Arguments(field), 0))
    });
    let made = values.chain(arguments);
    Index {
      entries: modules.chain(made).chain(items).collect(),
    }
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
  ///
  /// With `marked`, the page holds each item a hook returned, for [`Page::mark`] to mark its
  /// parts. The scope marker, the identity impls and a module's own
  /// lines are no definition's, and have none.
  pub(crate) fn assemble(
    &self,
    cx: &mut Cx<'_>,
    options: &CodegenOptions,
    identity: Vec<Emitted>,
    mut modules: Vec<Vec<Emitted>>,
    program: Vec<Emitted>,
    marked: bool,
  ) -> Page {
    let model = cx.model();
    let count = model.modules().len() as usize;

    let written = written(model, &modules);

    // Each written module's text, built after every module below it, at its depth.
    let mut built: Vec<Option<Page>> = (0..count).map(|_| None).collect();
    for module in model.modules().into_iter().rev() {
      let index = module.get() as usize;
      if !written[index] {
        continue;
      }
      let view = model.module(module);
      let Some(name) = self.module_name(module) else {
        continue;
      };
      let depth = view.path().len();
      let indent = print::INDENT.repeat(depth);
      let mut text = Page::default();
      if let Some(description) = view.description() {
        for line in crate::docs::rustdoc(description.text()) {
          text.push_str(&doc_line(&indent, &line));
        }
      }
      let mut body = Page::default();
      let items = modules
        .get_mut(index)
        .map(core::mem::take)
        .unwrap_or_default();
      for item in items {
        add(cx, &mut body, item, depth + 1, marked);
      }
      for child in view.children() {
        if let Some(child) = built[child.get() as usize].take() {
          body.append(child);
        }
      }
      // A module whose every child this release cannot name holds nothing, and is written on one
      // line, as prettyplease writes an empty module.
      if body.is_empty() {
        text.push_str(&format!("{indent}pub mod {name} {{}}\n"));
      } else {
        text.push_str(&format!("{indent}pub mod {name} {{\n"));
        text.append(body);
        text.push_str(&format!("{indent}}}\n"));
      }
      built[index] = Some(text);
    }

    let scope = syn::Item::Enum(scope_item(options));
    let scope = Emitted {
      tokens: scope.to_token_stream(),
      item: scope,
      at: package_source(model, model.root_package()),
      def: None,
      by: By::Owner,
    };
    // The scope marker's name is the options', and no hook's: it is checked as every item's tokens
    // are before they are emitted, so that a name rustc would normalize is refused here.
    let mut out = Page::default();
    if let Some(unspellable) = print::unspellable(&scope.tokens) {
      let kind = DiagnosticKind::ModelError;
      cx.report(
        Diagnostic::builder(kind.code(), scope.at)
          .severity(kind.severity())
          .message(unspellable.describe("the tokens of the scope marker"))
          .help("the scope marker's name is `CodegenOptions::with_scope`'s")
          .build(),
      );
    } else {
      out.push_str(&published(cx, &scope, 0));
    }
    for item in &identity {
      out.push_str(&published(cx, item, 0));
    }
    for package in model.packages() {
      let root = model.package(package).root_module();
      if let Some(module) = built[root.get() as usize].take() {
        out.append(module);
      }
    }
    for item in program {
      add(cx, &mut out, item, 0, marked);
    }
    out
  }
}

/// Whether each module is written, by its id, where `modules` hold the items of each: it holds an
/// item, or a module below it does.
pub(crate) fn written(model: &Model, modules: &[Vec<Emitted>]) -> Vec<bool> {
  let mut written: Vec<bool> = modules.iter().map(|items| !items.is_empty()).collect();
  // A module comes before every module below it in id order, so walking the ids backwards reaches
  // each module after all of those.
  for module in model.modules().into_iter().rev() {
    if written[module.get() as usize]
      && let Some(parent) = model.module(module).parent()
    {
      written[parent.get() as usize] = true;
    }
  }
  written
}

/// The tree's modules and items by the module they stand in and their name, `r#` taken off.
pub(crate) struct Index {
  entries: BTreeMap<(Option<ModuleId>, String), Named>,
}

/// What a name of the tree is.
#[derive(Clone, Copy)]
enum Named {
  Module(ModuleId),
  /// A definition's item, or the struct of a field's arguments; for a value enum, its interface and the
  /// instance.
  Item(Whose, u32),
}

impl Index {
  /// Whose item `path` names from the module `from`, `None` for the root: the inverse
  /// of [`Tree::path_to`] for this tree's items, for any path that climbs with `self` and `super` or
  /// starts at a name. A value enum's is its interface, with the instance it is of, which is 0 for
  /// every other item. The last segment's arguments are not read. `None` for a path that starts with
  /// `crate` or `::`, that climbs past the root, or that names no such item.
  pub(crate) fn whose_at(
    &self,
    model: &Model,
    from: Option<ModuleId>,
    path: &Path,
  ) -> Option<(Whose, u32)> {
    if path.leading_colon.is_some() {
      return None;
    }
    let mut at = from;
    let mut segments = path.segments.iter().peekable();
    segments.next_if(|segment| segment.ident == "self");
    while segments
      .next_if(|segment| segment.ident == "super")
      .is_some()
    {
      at = model.module(at?).parent();
    }
    // `crate`, and a `self` or `super` after a name, are no name of the tree's.
    while let Some(segment) = segments.next() {
      let name = segment.ident.unraw().to_string();
      match *self.entries.get(&(at, name))? {
        Named::Module(module) => at = Some(module),
        Named::Item(whose, at) => return segments.next().is_none().then_some((whose, at)),
      }
    }
    None
  }
}

/// The path to the item of `def`, whose package's items are elsewhere: the stated path, each module
/// below the package's root, and the item. `None` when a name cannot be written.
fn path_elsewhere(model: &Model, outline: &Outline, names: &Names, def: DefId) -> Option<Path> {
  let mut path = outline.stated(package_of(model, model.def(def)))?.clone();
  let mut down = vec![names.def(def)?.clone()];
  let mut module = model.module(model.def(def).module());
  while let Some(parent) = module.parent() {
    down.push(names.module(module.id())?.clone());
    module = model.module(parent);
  }
  path
    .segments
    .extend(down.into_iter().rev().map(syn::PathSegment::from));
  Some(path)
}

/// The absolute path to `heap` for `tier`, or `None` when `tier` has none (plan §1 row 22, PG7):
/// `Core` has no heap paths, and `Alloc` has none for `HashMap` or `HashSet`.
pub(crate) fn heap_path(tier: Tier, heap: Heap) -> Option<Path> {
  match (tier, heap) {
    (Tier::Core, _) => None,
    (Tier::Alloc, Heap::Vec) => Some(parse_quote!(::alloc::vec::Vec)),
    (Tier::Alloc, Heap::Box) => Some(parse_quote!(::alloc::boxed::Box)),
    (Tier::Alloc, Heap::VecMacro) => Some(parse_quote!(::alloc::vec)),
    (Tier::Alloc, Heap::BTreeMap) => Some(parse_quote!(::alloc::collections::BTreeMap)),
    (Tier::Alloc, Heap::BTreeSet) => Some(parse_quote!(::alloc::collections::BTreeSet)),
    (Tier::Alloc, Heap::HashMap | Heap::HashSet) => None,
    (Tier::Alloc, Heap::String) => Some(parse_quote!(::alloc::string::String)),
    (Tier::Std, Heap::Vec) => Some(parse_quote!(::std::vec::Vec)),
    (Tier::Std, Heap::Box) => Some(parse_quote!(::std::boxed::Box)),
    (Tier::Std, Heap::VecMacro) => Some(parse_quote!(::std::vec)),
    (Tier::Std, Heap::BTreeMap) => Some(parse_quote!(::std::collections::BTreeMap)),
    (Tier::Std, Heap::BTreeSet) => Some(parse_quote!(::std::collections::BTreeSet)),
    (Tier::Std, Heap::HashMap) => Some(parse_quote!(::std::collections::HashMap)),
    (Tier::Std, Heap::HashSet) => Some(parse_quote!(::std::collections::HashSet)),
    (Tier::Std, Heap::String) => Some(parse_quote!(::std::string::String)),
    _ => None,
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

/// Appends `emitted`, an item a hook returned, at `depth` to `page`, which holds it when its parts
/// are `marked`.
fn add(cx: &mut Cx<'_>, page: &mut Page, emitted: Emitted, depth: usize, marked: bool) {
  let text = published(cx, &emitted, depth);
  if marked {
    page.hold(&text, emitted);
  } else {
    page.push_str(&text);
  }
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
      .help(emitted.by.help(
        "a hook returned the item: build its tokens so that their text reads back as them; a \
         joint `/` before `*`, `##`, a mark joint before a token that is no mark, and a literal \
         that holds a bidi control or a carriage return written out, are among what does not",
      ))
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
      "A type that Rust code passes to a parameter bounded by `vitrina::Nullness`, and that this \
       tree",
    ),
    format!(
      "does not implement, takes `impl vitrina::Nullness<{scope}> for MyType {{ type NonNull = \
       Self; }}`"
    ),
    String::from("in this crate, or in the crate that defines `MyType`."),
  ];
  ItemEnum {
    attrs: docs.iter().map(|line| attribute(line)).collect(),
    vis: Visibility::Public(Default::default()),
    enum_token: Default::default(),
    ident: scope,
    generics: syn::Generics::default(),
    brace_token: Default::default(),
    variants: syn::punctuated::Punctuated::new(),
  }
}

#[cfg(test)]
mod tests;
