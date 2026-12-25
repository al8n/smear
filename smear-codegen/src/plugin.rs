//! Plugins: generators that add items beside the layout owner's, and what they are handed.

use std::{borrow::Cow, collections::BTreeMap, rc::Rc};

use quote::ToTokens;
use smear_compiler::graphqlx::{
  Def, DefId, DefKind, Diagnostic, Member, MemberId, Model, ModuleId, SourceMap, TyId, TypeExprId,
};
use syn::{Ident, Path, Type, ext::IdentExt};
use tokora::diagnostic::Location;
use vitrina_codegen::{FieldIdent, FieldModel, ItemModel, VariantModel};

use crate::{
  CodegenOptions, DiagnosticKind, ExternPackage, GenCx, Item, ItemBody, Items, Layer, Place,
  RustType, TypeInfo,
  driver::Tables,
  outline::{Whose, package_of},
  spans::SpanKind,
  types::{self, compact},
};

/// A generator of items beside the layout owner's: it adds items, and changes none.
///
/// The layout owner is the run's one [`Generator`](crate::Generator), whose hooks decide each
/// struct's fields, their types and the attributes on them. Any number of plugins run beside it,
/// and each reads what the file holds for every definition: [`PluginCx::item`] answers it.
///
/// When a hook of a plugin runs, every definition this run writes has its name, its types and its
/// methods, and no hook of the layout owner failed. An error of the owner's keeps every plugin from
/// running: what one would say then follows from that error. A plugin's own error does not keep the
/// next from running, since no plugin sees another's items.
///
/// # A type held beside a definition
///
/// Where a run's plan holds a definition as [`HeldType::beside`](crate::HeldType::beside), a plugin
/// sees fields of the type `AuthorRef`, and never that item. So whoever adds `AuthorRef` adds to it
/// what other libraries need of it, a derive or an impl, as it does for its own.
///
/// A doc attribute's text is printed right after `///`, so a `#[doc = "…"]` that a plugin writes
/// begins its text with a space.
///
/// # Examples
///
/// A plugin that adds a unit struct beside each object:
///
/// ```
/// use smear_codegen::{
///   Base, CodegenOptions, Item, Items, Plugin, PluginCx, Run, generate_run,
///   graphqlx::{
///     Def, DefKind, Layout, Limits, Options, Package, SourceFile, Tier, analyze,
///   },
///   quote::format_ident,
///   syn::parse_quote,
/// };
///
/// struct Columns;
///
/// impl Plugin for Columns {
///   fn name(&self) -> &str {
///     "columns"
///   }
///
///   fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
///     let Some(item) = cx.item(def.id()).filter(|_| def.kind() == DefKind::Object) else {
///       return Items::new();
///     };
///     let name = format_ident!("{}Columns", item.ident());
///     let doc = format!(" The {} columns of `{}`.", item.fields().count(), item.ident());
///     Items::new().with(Item::syn(
///       def.location(),
///       parse_quote!(#[doc = #doc] pub struct #name;),
///     ))
///   }
/// }
///
/// let root = Package::new("app", Layout::Flat, Tier::Std)
///   .with_files([SourceFile::new("app.graphqlx", "type Query { a: Int  b: Int }")]);
/// let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
/// let texts = analysis.sources().bind(&root, &[]);
///
/// let owner = Base::new(CodegenOptions::new());
/// let run = Run::new(&owner).with_plugins(&[&Columns]);
/// let output = generate_run(run, &analysis, &texts).into_output();
/// let file = output.file().expect("a file");
/// assert!(file.contains("/// The 2 columns of `Query`."));
/// assert!(file.contains("pub struct QueryColumns;"));
/// ```
pub trait Plugin: Sync {
  /// The plugin's name, which each report about its items gives: `columns`.
  fn name(&self) -> &str;

  /// Items for the definition `def`, after the layout owner's. They go in `def`'s module, or in the
  /// tree's root when the tree has no such module: [`PluginCx::module`] says which.
  ///
  /// It is called for every definition that a supplied package writes, wherever its item is:
  /// [`PluginCx::place`] answers that. The base's own package is among them. The default returns
  /// nothing.
  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    let _ = (cx, def);
    Items::new()
  }

  /// Items for the whole program. They go in the tree's root module, after the layout owner's. The
  /// default returns nothing.
  fn root_items(&self, cx: &mut PluginCx<'_, '_>) -> Items {
    let _ = cx;
    Items::new()
  }

  /// The packages whose items some crate holds already, and where. The crate that holds them need
  /// not be the plugin's. Where the run's options state such a package too, the path is theirs, and
  /// the plugins whose additions the items have are those of both statements.
  fn extern_packages(&self) -> &[ExternPackage] {
    &[]
  }

  /// Whether it reads the structs of fields' arguments. The run then writes them whatever its options say,
  /// and names them as [`ArgumentOptions::new`](crate::ArgumentOptions::new) does where they say nothing.
  fn needs_arguments(&self) -> bool {
    false
  }
}

/// What a plugin's hook is handed: the schema, the run's tables, and the items the file holds.
///
/// It answers no type and no name of a member: those are what was so before the layout owner edited
/// its items, and [`item`](Self::item) is what the file holds. Nor does it lend the base's default
/// hooks: a plugin builds no item of the owner's.
pub struct PluginCx<'w, 'a> {
  cx: GenCx<'w, 'a>,
  tables: &'w Tables,
  options: &'w CodegenOptions,
  layouts: &'w Layouts<'w>,
  /// The plugin's name.
  name: &'w str,
}

impl<'w, 'a> PluginCx<'w, 'a> {
  /// The context of the plugin `name` over `cx`, a hook's, whose tables and options are `tables` and
  /// `options`.
  pub(crate) const fn new(
    cx: GenCx<'w, 'a>,
    tables: &'w Tables,
    options: &'w CodegenOptions,
    layouts: &'w Layouts<'w>,
    name: &'w str,
  ) -> Self {
    Self {
      cx,
      tables,
      options,
      layouts,
      name,
    }
  }

  /// The model the run reads.
  #[inline]
  pub fn model(&self) -> &'a Model {
    self.cx.model()
  }

  /// The analysis's sources, which a diagnostic's locations number.
  #[inline]
  pub fn sources(&self) -> &'a SourceMap {
    self.cx.sources()
  }

  /// The base's options, as the layout owner holds them.
  #[inline]
  pub const fn options(&self) -> &'w CodegenOptions {
    self.options
  }

  /// The module the hook's items go in, `None` for the tree's root.
  #[inline]
  pub fn module(&self) -> Option<ModuleId> {
    self.cx.module()
  }

  /// The path from [`module`](Self::module) to `def`'s item, as
  /// [`GenCx::path_to`](crate::GenCx::path_to) answers it.
  pub fn path_to(&self, def: DefId) -> Option<Path> {
    self.cx.path_to(def)
  }

  /// The path from [`module`](Self::module) to the tree's scope marker.
  pub fn scope_path(&self) -> Path {
    self.cx.scope_path()
  }

  /// How the schema reads `member`'s type, as [`GenCx::layers`](crate::GenCx::layers) answers it.
  pub fn layers(&self, member: MemberId) -> Option<Layer> {
    self.cx.layers(member)
  }

  /// The Rust name recorded for `def`'s item, or `None` when none is.
  pub fn rust_name(&self, def: DefId) -> Option<&'w Ident> {
    self.tables.rust_name(def)
  }

  /// The indices of `def`'s type parameters that carry `vitrina::Nullness<Scope>`, as
  /// [`GenCx::bounded`](crate::GenCx::bounded) answers them.
  pub fn bounded(&self, def: DefId) -> &'w [u32] {
    self.tables.generics().bounded(def)
  }

  /// What the base knows about the Rust type `ty`, or `None` when it records nothing for it.
  pub fn type_info(&self, ty: &Type) -> Option<&'w TypeInfo> {
    self.tables.type_info(ty)
  }

  /// The members the run's plan left in `def`'s item, before the owner's hooks. For an item this run
  /// writes, read [`item`](Self::item): it is what the file holds.
  pub fn members(&self, def: DefId) -> &'w [MemberId] {
    self.tables.outline().item_members(def)
  }

  /// Where `def`'s item is.
  pub fn place(&self, def: DefId) -> Place {
    self.cx.place(def)
  }

  /// The struct or the enum that the file holds for `def`: the first that the layout owner's hooks
  /// returned for it, as a model, under the name recorded for it. `None` when there is none, as for
  /// an item elsewhere, and for an interface: the item of its name is a trait, which has no field and
  /// no variant. [`value_enum`](Self::value_enum) answers the enum beside it.
  pub fn item(&self, def: DefId) -> Option<DefItem<'w, 'a>> {
    let layouts = self.layouts;
    Some(DefItem {
      schema: self.model(),
      tables: self.tables,
      def,
      field: None,
      layout: layouts.by_def.get(&def)?,
      args: &[],
    })
  }

  /// The struct that the file holds for the arguments of `field`; `None` when this run writes none.
  ///
  /// Ask it for each field of a definition, one that the plan leaves out too:
  /// [`members`](Self::members) holds only what the plan left in the item.
  pub fn arguments(&self, field: MemberId) -> Option<DefItem<'w, 'a>> {
    let (schema, layouts) = (self.model(), self.layouts);
    Some(DefItem {
      schema,
      tables: self.tables,
      def: schema.member(field).owner(),
      field: Some(field),
      layout: layouts.arguments.get(&field)?,
      args: &[],
    })
  }

  /// The path from [`module`](Self::module) to that struct, as
  /// [`GenCx::arguments_path`](crate::GenCx::arguments_path) answers it.
  ///
  /// It answers the name the run recorded: call [`require_arguments`](Self::require_arguments)
  /// before an item names it.
  pub fn arguments_path(&self, field: MemberId) -> Option<Path> {
    self.cx.arguments_path(field)
  }

  /// Whether the file holds that struct, and `smear::codegen::unsupported` at `at`, with why, when it holds
  /// none.
  pub fn require_arguments(&mut self, field: MemberId, at: Location) -> bool {
    if self.arguments(field).is_some() {
      return true;
    }
    let model = self.model();
    let member = model.member(field);
    let (owner, whose) = (member.owner(), Whose::Arguments(field).shown(model));
    let item = model.def(owner).name();
    let (message, help) = if member.arguments().is_empty() {
      (
        format!("`{whose}` takes no argument, so it has no struct for them"),
        "ask for a field that has arguments",
      )
    } else if self.place(owner) == Place::Nowhere {
      (
        format!("`{item}` has no item in this run, and so `{whose}` no struct for its arguments"),
        "the run's plan skips it, or a definition of its kind has none",
      )
    } else if self.place(owner).is_elsewhere() {
      (
        format!("the item of `{item}` is elsewhere, and this run writes nothing for `{whose}`"),
        "let this run write the type: one names no arguments' struct of another tree in this release",
      )
    } else if self.tables.outline().argument_options().is_none() {
      (
        format!("this run writes no struct for the arguments of `{whose}`"),
        "answer `true` from `Plugin::needs_arguments`, or set `CodegenOptions::with_arguments`",
      )
    } else {
      (
        format!("the file holds no struct for the arguments of `{whose}`"),
        "a hook of the generator left it out, gave it another name, or returned it as tokens, which \
         have no fields to read",
      )
    };
    let kind = DiagnosticKind::Unsupported;
    self.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .help(help)
        .build(),
    );
    false
  }

  /// The value enum of `interface`, as the file holds it; `None` when this run writes none, and for an
  /// interface with type parameters, each of whose instantiations has one:
  /// [`value_enums`](Self::value_enums) answers those.
  pub fn value_enum(&self, interface: DefId) -> Option<DefItem<'w, 'a>> {
    let mut params = self.model().def(interface).type_params();
    let mut enums = self.value_enums(interface);
    params.next().is_none().then(|| enums.next())?
  }

  /// Each value enum of `interface` that the file holds: one for an interface with no parameter.
  pub fn value_enums(
    &self,
    interface: DefId,
  ) -> impl Iterator<Item = DefItem<'w, 'a>> + use<'w, 'a> {
    let (schema, tables) = (self.model(), self.tables);
    let of = self
      .layouts
      .values
      .range((interface, 0)..=(interface, u32::MAX));
    of.map(move |(&(def, at), layout)| {
      let instance = tables.interfaces().instances(def).get(at as usize);
      DefItem {
        schema,
        tables,
        def,
        field: None,
        layout,
        args: instance.map_or(&[], |instance| instance.args.as_slice()),
      }
    })
  }

  /// The path from [`module`](Self::module) to the value enum of `interface`, wherever it is; `None`
  /// when it has none, and for an interface with type parameters. [`path_to`](Self::path_to) answers the
  /// trait's.
  pub fn value_path(&self, interface: DefId) -> Option<Path> {
    self.cx.value_path(interface)
  }

  /// The path of the value enum that a position of the interface type `ty` holds, its `!` aside, as
  /// [`GenCx::value_path_at`](crate::GenCx::value_path_at) answers it.
  pub fn value_path_at(&self, ty: TyId) -> Option<Path> {
    self.cx.value_path_at(ty)
  }

  /// Whether what this plugin adds to an item stands on `def`'s: this run writes the item, or its
  /// package's statement says that it has them, or it was written by a run of this build that had a
  /// plugin of this name. `false` for a definition with no item.
  pub fn carries(&self, def: DefId) -> bool {
    match self.place(def) {
      Place::Here => true,
      Place::OtherCrate => {
        let package = package_of(self.model(), self.model().def(def));
        self.tables.outline().carries(package, self.name)
      }
      Place::OtherTree => {
        let found = self.tables.outline().found(def);
        found.is_some_and(|item| item.has_plugin(self.name))
      }
      Place::Nowhere => false,
    }
  }

  /// The same as [`carries`](Self::carries), and `smear::codegen::unsupported` at `at` when it is
  /// `false`: for a plugin whose item for one definition names what it adds to another.
  pub fn require(&mut self, def: DefId, at: Location) -> bool {
    if self.carries(def) {
      return true;
    }
    let item = self.model().def(def).name();
    let plugin = self.name;
    let (message, help) = match self.path_to(def) {
      Some(path) => (
        format!(
          "the plugin `{plugin}` adds nothing to `{item}`, whose item is at `{}`: an impl for it \
           stands beside the item, or in the trait's own crate, and not here",
          compact(&path.to_token_stream().to_string())
        ),
        if self.place(def) == Place::OtherTree {
          format!("give the run that writes `{item}` the plugin `{plugin}` too")
        } else {
          format!(
            "when those impls are there already, say so with `ExternPackage::with_plugins([\
             \"{plugin}\"])`"
          )
        },
      ),
      None => (
        format!("`{item}` has no item in this run"),
        String::from("the run's plan skips it, or a definition of its kind has none"),
      ),
    };
    let kind = DiagnosticKind::Unsupported;
    self.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .help(help)
        .build(),
    );
    false
  }

  /// Reports `diagnostic` into the run's list. An error anywhere means no file is written.
  pub fn report(&mut self, diagnostic: Diagnostic) {
    self.cx.report(diagnostic);
  }
}

/// The struct or the enum that the file holds for a definition, or for the arguments of a field.
#[derive(Clone, Copy)]
pub struct DefItem<'w, 'a> {
  schema: &'a Model,
  tables: &'w Tables,
  def: DefId,
  field: Option<MemberId>,
  layout: &'w Layout<'w>,
  args: &'w [TyId],
}

impl<'w, 'a> DefItem<'w, 'a> {
  /// The arguments that a value enum is for, as the schema writes them; empty for every other item. A `!`
  /// that Rust does not show is as the first such type writes it.
  pub const fn args(&self) -> &'w [TyId] {
    self.args
  }

  /// The definition; for the struct of a field's arguments, the type that declares the field.
  pub fn def(&self) -> Def<'a> {
    self.schema.def(self.def)
  }

  /// The field whose arguments the struct holds; `None` for every other item. Each
  /// [`DefField::member`] is then an argument.
  pub fn field(&self) -> Option<Member<'a>> {
    self.field.map(|field| self.schema.member(field))
  }

  /// The item's name.
  pub fn ident(&self) -> &'w Ident {
    ident(self.layout.item)
  }

  /// The item as the layout owner left it.
  pub const fn model(&self) -> &'w ItemModel {
    self.layout.item
  }

  /// A struct's fields, in order; none for an enum.
  pub fn fields(&self) -> impl Iterator<Item = DefField<'w, 'a>> + use<'w, 'a> {
    let Self {
      schema,
      tables,
      layout,
      ..
    } = *self;
    let fields: &'w [FieldModel] = match layout.item {
      ItemModel::Struct(item) => item.fields(),
      ItemModel::Enum(_) => &[],
    };
    fields
      .iter()
      .zip(&layout.members)
      .map(move |(model, &member)| DefField {
        schema,
        tables,
        member,
        model,
      })
  }

  /// An enum's variants, in order; none for a struct.
  pub fn variants(&self) -> impl Iterator<Item = DefVariant<'w, 'a>> + use<'w, 'a> {
    let Self {
      schema,
      tables,
      layout,
      ..
    } = *self;
    let variants: &'w [VariantModel] = match layout.item {
      ItemModel::Struct(_) => &[],
      ItemModel::Enum(item) => item.variants(),
    };
    variants
      .iter()
      .zip(&layout.members)
      .enumerate()
      .map(move |(index, (model, &member))| DefVariant {
        schema,
        tables,
        member,
        held: layout.held.get(index).and_then(Option::as_ref),
        model,
      })
  }
}

/// A field of the struct that the file holds for a definition.
#[derive(Clone, Copy)]
pub struct DefField<'w, 'a> {
  schema: &'a Model,
  tables: &'w Tables,
  member: Option<MemberId>,
  model: &'w FieldModel,
}

impl<'w, 'a> DefField<'w, 'a> {
  /// The schema's field, or its argument; `None` for a field the owner added or renamed, and for the marker of a
  /// generic struct.
  pub fn member(&self) -> Option<Member<'a>> {
    self.member.map(|member| self.schema.member(member))
  }

  /// The field as the file holds it: its name, its final type, its attributes.
  pub const fn model(&self) -> &'w FieldModel {
    self.model
  }

  /// What the base knows of the type; `None` when the owner changed the type after
  /// [`Generator::rust_type`](crate::Generator::rust_type) answered it.
  pub fn rust_type(&self) -> Option<&'w RustType> {
    rust_type(self.tables, self.member, Some(self.model.ty()))
  }
}

/// What a variant of a union's enum, or of an interface's value enum, holds a value of.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum VariantOf {
  /// A member of the union, as it is written.
  Member(TypeExprId),
  /// An object type that implements the interface.
  Implementor(DefId),
}

/// A variant of the enum that the file holds for a definition.
#[derive(Clone, Copy)]
pub struct DefVariant<'w, 'a> {
  schema: &'a Model,
  tables: &'w Tables,
  member: Option<MemberId>,
  held: Option<&'w Held>,
  model: &'w VariantModel,
}

impl<'w, 'a> DefVariant<'w, 'a> {
  /// The schema's enum value or `@oneOf` field; `None` for a variant of a union or of a value enum,
  /// for which [`of`](Self::of) answers, and for one the owner added or renamed.
  pub fn member(&self) -> Option<Member<'a>> {
    self.member.map(|member| self.schema.member(member))
  }

  /// What it holds a value of; `None` for an enum's value and a `@oneOf`'s field, for which
  /// [`member`](Self::member) answers, and for a variant that a hook added or renamed.
  pub fn of(&self) -> Option<VariantOf> {
    self.held.map(|held| held.of)
  }

  /// The variant as the file holds it.
  pub const fn model(&self) -> &'w VariantModel {
    self.model
  }

  /// What the base knows of the type the variant holds; `None` for a unit variant, and when the
  /// owner changed the type after [`Generator::rust_type`](crate::Generator::rust_type) answered it.
  pub fn rust_type(&self) -> Option<&'w RustType> {
    let Some(held) = self.held else {
      return rust_type(self.tables, self.member, self.model.payload());
    };
    let recorded = match held.of {
      VariantOf::Member(member) => self.tables.union_type(member),
      VariantOf::Implementor(_) => held.object.as_ref(),
    };
    recorded.filter(|recorded| Some(recorded.ty()) == self.model.payload())
  }
}

/// What the base records of `member`'s type, when the file holds that very type, `held`.
fn rust_type<'w>(
  tables: &'w Tables,
  member: Option<MemberId>,
  held: Option<&Type>,
) -> Option<&'w RustType> {
  let recorded = tables.field_type(member?)?;
  (recorded.ty() == held?).then_some(recorded)
}

/// The name of `item`.
pub(crate) fn ident(item: &ItemModel) -> &Ident {
  match item {
    ItemModel::Struct(item) => item.ident(),
    ItemModel::Enum(item) => item.ident(),
  }
}

/// The item the file holds for each definition that has one, read once off the layout owner's items.
pub(crate) struct Layouts<'w> {
  by_def: BTreeMap<DefId, Layout<'w>>,
  /// The value enum of each instance of an interface that has one here.
  values: BTreeMap<(DefId, u32), Layout<'w>>,
  /// The struct of each field's arguments.
  arguments: BTreeMap<MemberId, Layout<'w>>,
}

/// One item, and the member each of its fields or variants came from, in order.
struct Layout<'w> {
  item: &'w ItemModel,
  members: Vec<Option<MemberId>>,
  /// The same for the variants of a union's enum and of a value enum, whose members are no schema's
  /// member.
  held: Vec<Option<Held>>,
}

/// What a variant holds.
struct Held {
  of: VariantOf,
  /// The type of an object's item, as the interface's module spells it.
  object: Option<RustType>,
}

impl<'w> Layouts<'w> {
  /// Reads `filed`, the items of the layout owner's hooks for each definition, by its id.
  pub(crate) fn build(cx: &GenCx<'_, '_>, filed: &'w [Vec<Item>]) -> Self {
    let (model, tables) = (cx.model(), cx.tables());
    let (mut by_def, mut values) = (BTreeMap::new(), BTreeMap::new());
    let mut arguments = BTreeMap::new();
    for (index, items) in filed.iter().enumerate() {
      let def = DefId::new(index as u32);
      if !tables.outline().arguments(def).is_empty() {
        for item in items {
          #[cfg(test)]
          crate::steps::tick();
          if let ItemBody::Model(item) = item.body()
            && let Some(field) = tables.names().arguments_named(def, ident(item))
          {
            let whose = Whose::Arguments(field);
            arguments.entry(field).or_insert_with(|| Layout {
              item,
              members: members(tables, whose, item),
              held: variants(item).iter().map(|_| None).collect(),
            });
          }
        }
      }
      if model.def(def).kind() == DefKind::Interface {
        for item in items {
          let ItemBody::Model(item) = item.body() else {
            continue;
          };
          if let Some(at) = tables.names().instance(def, ident(item)) {
            values.entry((def, at)).or_insert_with(|| Layout {
              item,
              members: vec![None; variants(item).len()],
              held: value_variants(cx, (def, at), item),
            });
          }
        }
        continue;
      }
      let Some(name) = tables.rust_name(def) else {
        continue;
      };
      let Some(item) = items.iter().find_map(|item| match item.body() {
        ItemBody::Model(item) if ident(item) == name => Some(item),
        _ => None,
      }) else {
        continue;
      };
      let members = members(tables, Whose::Def(def), item);
      let held = variants(item)
        .iter()
        .map(|variant| {
          let member = tables.union_member_named(def, &variant.ident().unraw().to_string())?;
          Some(Held {
            of: VariantOf::Member(member),
            object: None,
          })
        })
        .collect();
      by_def.insert(
        def,
        Layout {
          item,
          members,
          held,
        },
      );
    }
    Self {
      by_def,
      values,
      arguments,
    }
  }

  /// The struct or the enum that the file holds for `def`.
  pub(crate) fn model(&self, def: DefId) -> Option<&'w ItemModel> {
    self.by_def.get(&def).map(|layout| layout.item)
  }

  /// The value enum that the file holds for the interface `def`, one with no type parameter.
  pub(crate) fn value(&self, def: DefId) -> Option<&'w ItemModel> {
    self.values.get(&(def, 0)).map(|layout| layout.item)
  }

  /// The variants of the enum that the file holds for the union or the interface `def`, each with what it
  /// holds a value of.
  pub(crate) fn variants(
    &self,
    def: DefId,
  ) -> impl Iterator<Item = (&'w Ident, Option<VariantOf>)> {
    let layout = self.by_def.get(&def);
    let layout = layout.or_else(|| self.values.get(&(def, 0)));
    layout.into_iter().flat_map(|layout| {
      let of = layout.held.iter();
      let of = of.map(|held| held.as_ref().map(|held| held.of));
      variants(layout.item)
        .iter()
        .map(VariantModel::ident)
        .zip(of)
    })
  }

  /// The members that `def`'s item has, each with the name of its field or variant.
  pub(crate) fn names(&self, def: DefId) -> BTreeMap<MemberId, &'w Ident> {
    let Some(layout) = self.by_def.get(&def) else {
      return BTreeMap::new();
    };
    let names: Vec<Option<&'w Ident>> = match layout.item {
      ItemModel::Struct(item) => {
        let fields = item.fields().iter();
        fields
          .map(|field| match field.ident() {
            FieldIdent::Named(name) => Some(name),
            FieldIdent::Index(_) => None,
          })
          .collect()
      }
      ItemModel::Enum(item) => {
        let variants = item.variants().iter();
        variants.map(|variant| Some(variant.ident())).collect()
      }
    };
    let members = layout.members.iter().zip(names);
    members
      .filter_map(|(&member, name)| Some((member?, name?)))
      .collect()
  }
}

/// The member that each field or variant of `item`, `whose`, came from, in order.
fn members(tables: &Tables, whose: Whose, item: &ItemModel) -> Vec<Option<MemberId>> {
  let member = |kind: SpanKind, name: &Ident| {
    #[cfg(test)]
    crate::steps::tick();
    tables.member_named(whose, kind, &name.unraw().to_string())
  };
  match item {
    ItemModel::Struct(item) => item
      .fields()
      .iter()
      .map(|field| match field.ident() {
        FieldIdent::Named(name) => member(SpanKind::Field, name),
        FieldIdent::Index(_) => None,
      })
      .collect(),
    ItemModel::Enum(item) => item
      .variants()
      .iter()
      .map(|variant| member(SpanKind::Variant, variant.ident()))
      .collect(),
  }
}

/// The variants of `item`, none for a struct.
fn variants(item: &ItemModel) -> &[VariantModel] {
  match item {
    ItemModel::Struct(_) => &[],
    ItemModel::Enum(item) => item.variants(),
  }
}

/// What each variant of `item`, the value enum of the instance `at` of `interface`, holds.
fn value_variants(
  cx: &GenCx<'_, '_>,
  (interface, at): (DefId, u32),
  item: &ItemModel,
) -> Vec<Option<Held>> {
  let tables = cx.tables();
  let names = tables.names().value_variants(interface, at).iter();
  let instance = tables.interfaces().instances(interface).get(at as usize);
  let objects = instance
    .into_iter()
    .flat_map(|instance| &instance.implementors);
  let by_name: BTreeMap<String, DefId> = names
    .zip(objects)
    .filter_map(|(name, &(object, _))| Some((name.as_ref()?.unraw().to_string(), object)))
    .collect();
  let from = cx.model().def(interface).module();
  let held = |variant: &VariantModel| {
    #[cfg(test)]
    crate::steps::tick();
    let &object = by_name.get(&variant.ident().unraw().to_string())?;
    Some(Held {
      of: VariantOf::Implementor(object),
      object: types::item_type(cx, object, from),
    })
  };
  variants(item).iter().map(held).collect()
}

/// Which generator gave an item.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum By {
  /// The layout owner, or the base.
  Owner,
  /// The plugin at `index` of the run's list.
  Plugin { index: usize, name: Rc<str> },
}

impl By {
  /// The help of a report about an item: whose it is to correct, or, for the layout owner's, `owner`.
  pub(crate) fn help(&self, owner: &'static str) -> Cow<'static, str> {
    match self {
      Self::Owner => Cow::Borrowed(owner),
      Self::Plugin { name, .. } => Cow::Owned(format!(
        "the plugin `{name}` returned the item, and it is that plugin's to correct"
      )),
    }
  }
}

/// What the plugins of a run returned.
pub(crate) struct Added {
  /// For each definition, by its id: each plugin's items, in the order of the run's list.
  pub(crate) by_def: Vec<Vec<(By, Item)>>,
  /// Those of the whole program, in that order.
  pub(crate) root: Vec<(By, Item)>,
}

#[cfg(test)]
mod tests;
