use std::panic::{self, AssertUnwindSafe};

use smear_codegen::{
  Base, BaseForm, CodegenOptions, Derives, Downstream, ExternPackage, GenCx, Generator, HeldType,
  Item, ItemBody, Items, MemberState, PerDefinition, Plan, Plugin, PluginCx, Position, Run,
  RustType, Scalar, SerdeOptions, TypeInfo, Written,
  build::{self, Directory, Runs, Schema},
  graphqlx::{Def, DefId, Layout, Limits, MemberId, Namespace, Options, Tier, schema},
  quote::{format_ident, quote},
  syn::parse_quote,
  vitrina_codegen::{FieldIdent, FieldModel, ItemModel},
};

/// The layout owner of the `plugged` tree: a `score` is an `i64`, and each object has a field more.
struct Plugged(CodegenOptions);

impl Generator for Plugged {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn object(&self, cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    let mut items = cx.default_object(self, def);
    for item in items.iter_mut() {
      if let ItemBody::Model(ItemModel::Struct(model)) = item.body_mut() {
        model.push_field(FieldModel::new(
          FieldIdent::Named(parse_quote!(extra)),
          parse_quote!(::core::primitive::u8),
        ));
      }
    }
    items
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let score = matches!(&at, Position::Member(member) if member.name() == "score");
    let mut ty = cx.default_rust_type(self, at)?;
    if score {
      ty.set_ty(parse_quote!(::core::primitive::i64));
    }
    Some(ty)
  }
}

/// Adds a struct of columns beside each object, and a method that takes the object apart.
struct Columns;

impl Plugin for Columns {
  fn name(&self) -> &str {
    "columns"
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    let (Some(item), Some(row)) = (cx.item(def.id()), cx.path_to(def.id())) else {
      return Items::new();
    };
    let (mut consts, mut names, mut types) = (Vec::new(), Vec::new(), Vec::new());
    for field in item.fields() {
      let FieldIdent::Named(name) = field.model().ident() else {
        continue;
      };
      let ty = field.model().ty();
      if let Some(member) = field.member() {
        let column = member.name();
        let constant = format_ident!("{}", column.to_uppercase());
        consts.push(quote! {
          pub const #constant: crate::Column<#row, #ty> = crate::Column::new(#column);
        });
      }
      names.push(name);
      types.push(ty);
    }
    let columns = format_ident!("{}Columns", item.ident());
    [
      parse_quote!(pub struct #columns;),
      parse_quote!(impl #columns { #(#consts)* }),
      parse_quote! {
        impl #row {
          pub fn into_row(self) -> (#(#types,)*) {
            (#(self.#names,)*)
          }
        }
      },
    ]
    .into_iter()
    .fold(Items::new(), |items, added| {
      items.with(Item::syn(def.location(), added))
    })
  }
}

/// Writes a trait for each field with arguments, whose one method takes them.
struct Answers;

impl Plugin for Answers {
  fn name(&self) -> &str {
    "answers"
  }

  fn needs_arguments(&self) -> bool {
    true
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    let mut items = Items::new();
    for &field in cx.members(def.id()) {
      let (Some(held), Some(path)) = (cx.arguments(field), cx.arguments_path(field)) else {
        continue;
      };
      let name = format_ident!("Answers{}", held.ident());
      items.push(Item::syn(
        def.location(),
        parse_quote! {
          pub trait #name {
            fn answer(&self, args: &#path) -> ::std::string::String;
          }
        },
      ));
    }
    items
  }
}

/// Says where the items of `ops` are, which a third crate holds, and adds nothing.
struct Bridge([ExternPackage; 1]);

impl Plugin for Bridge {
  fn name(&self) -> &str {
    "bridge"
  }

  fn extern_packages(&self) -> &[ExternPackage] {
    &self.0
  }
}

/// The columns of a `Post`, and what the plan of the `rows` tree holds an `Author` as.
struct RowColumns;

impl Plugin for RowColumns {
  fn name(&self) -> &str {
    "columns"
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    match def.name() {
      "Post" => Columns.items(cx, def),
      "Author" => Items::new().with(Item::syn(
        def.location(),
        parse_quote! {
          #[derive(Debug, Clone, Copy, PartialEq, Eq)]
          pub struct AuthorRef(pub u64);
        },
      )),
      _ => Items::new(),
    }
  }
}

/// The owner of `Range` in the `rows` tree, whose two fields are each an `i64`.
struct Wide(CodegenOptions);

impl Generator for Wide {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn rust_type(&self, cx: &mut GenCx<'_, '_>, at: Position<'_>) -> Option<RustType> {
    let mut ty = cx.default_rust_type(self, at)?;
    ty.set_ty(parse_quote!(::core::primitive::i64));
    Some(ty)
  }
}

/// Makes a `Post` of the `api` tree from one of the `rows` tree, whose record this is, and from what
/// the two do not hold alike; and says whether a `Subject` of each is of one member.
struct FromRows<'a>(Written<'a>);

impl FromRows<'_> {
  /// `same`, one arm for each member of the union `def`.
  fn same(&self, cx: &PluginCx<'_, '_>, def: Def<'_>) -> Option<Items> {
    let (item, whole, row) = (
      cx.item(def.id())?,
      cx.path_to(def.id())?,
      self.0.def(def.id())?,
    );
    let from = row.path();
    let arms = item.variants().filter_map(|variant| {
      let of = variant.of()?;
      let theirs = row
        .variants()
        .iter()
        .find(|theirs| theirs.of() == Some(of))?
        .name();
      let ours = variant.model().ident();
      Some(quote!((#from::#theirs(_), #whole::#ours(_)) => true,))
    });
    let same = parse_quote! {
      pub fn same(row: &#from, whole: &#whole) -> bool {
        match (row, whole) {
          #(#arms)*
          _ => false,
        }
      }
    };
    Some(Items::new().with(Item::syn(def.location(), same)))
  }
}

impl Plugin for FromRows<'_> {
  fn name(&self) -> &str {
    "from_rows"
  }

  fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() == "Subject" {
      return self.same(cx, def).unwrap_or_else(Items::new);
    }
    let (Some(item), Some(to), Some(row)) = (
      cx.item(def.id()).filter(|_| def.name() == "Post"),
      cx.path_to(def.id()),
      self.0.def(def.id()),
    ) else {
      return Items::new();
    };
    // `into_row` answers what the row holds, in the schema's order.
    let held = row.members().iter();
    let held: Vec<_> = held
      .filter(|member| member.state() != MemberState::LeftOut)
      .enumerate()
      .map(|(index, member)| (member, format_ident!("_row{index}")))
      .collect();
    let (mut fields, mut rest, mut types) = (Vec::new(), Vec::new(), Vec::new());
    for field in item.fields() {
      let FieldIdent::Named(name) = field.model().ident() else {
        continue;
      };
      let id = field.member().map(|member| member.id());
      let same = held
        .iter()
        .find(|(member, _)| Some(member.id()) == id && member.state() == MemberState::Held);
      if let Some((_, value)) = same {
        fields.push(quote!(#name: #value));
      } else {
        fields.push(quote!(#name));
        rest.push(name);
        types.push(field.model().ty());
      }
    }
    let (from, values) = (row.path(), held.iter().map(|(_, value)| value));
    Items::new().with(Item::syn(
      def.location(),
      parse_quote! {
        impl ::core::convert::From<(#from, (#(#types,)*))> for #to {
          fn from((row, (#(#rest,)*)): (#from, (#(#types,)*))) -> Self {
            let (#(#values,)*) = row.into_row();
            Self { #(#fields,)* }
          }
        }
      },
    ))
  }
}

/// The trees `rows` and `api`, of one schema: the second finds in the first what both hold alike.
/// Their generators' options are made apart.
fn two_trees(runs: &mut Runs<'_>, first: &Base) {
  let model = runs.analysis().model();
  let def = |name: &str| -> DefId {
    model
      .lookup(Namespace::Type, format!("^::app::{name}"))
      .unwrap_or_else(|| panic!("no type `{name}`"))
  };
  let field = |owner: &str, name: &str| -> MemberId {
    model
      .def(def(owner))
      .fields()
      .into_iter()
      .find(|&id| model.member(id).name() == name)
      .unwrap_or_else(|| panic!("no field `{owner}.{name}`"))
  };

  let mut plan = Plan::new(runs.analysis());
  plan
    .at(parse_quote!(crate::rows))
    .skip(def("Query"))
    .skip(def("Paint"))
    .leave_out(field("Author", "posts"))
    .leave_out(field("Post", "related"))
    .leave_out(field("Links", "posts"))
    .hold_as(
      def("Author"),
      HeldType::beside(parse_quote!(AuthorRef)).with_info(TypeInfo::new().with_copy(true)),
    );
  let wide = Wide(CodegenOptions::new());
  let owner = PerDefinition::new(first, &wide, |def: Def<'_>| def.name() == "Range");
  let run = Run::new(&owner)
    .with_plan(plan)
    .with_plugins(&[&RowColumns]);
  let Some(rows) = runs.run("rows.rs", run) else {
    return;
  };

  let mut plan = Plan::new(runs.analysis());
  for name in ["Color", "Range", "Upto", "PostFilter"] {
    plan.find_in(def(name), &rows);
  }
  // An interface is found with everything that lists it, and a marker by itself.
  for name in [
    "Priced", "Taxed", "Money", "Fee", "Charge", "Billable", "Bill",
  ] {
    plan.find_in(def(name), &rows);
  }
  // The scalar `Cents` is of this type too, and the first tree wrote the marker's impl for it.
  plan.hold_as(
    def("Coin"),
    HeldType::new(parse_quote!(crate::facts_types::Cents)),
  );
  let second = Base::new(CodegenOptions::new());
  let from_rows = FromRows(rows);
  let run = Run::new(&second)
    .with_plan(plan)
    .with_plugins(&[&from_rows]);
  runs.run("api.rs", run);
}

/// Generates the tree `name` by `build`. What refuses it, or panics, is printed, and its name is
/// kept in `failed`, so that each tree behind it is generated all the same.
fn tree(
  failed: &mut Vec<&'static str>,
  name: &'static str,
  build: impl FnOnce() -> Result<(), build::Failed>,
) {
  match panic::catch_unwind(AssertUnwindSafe(build)) {
    Ok(Ok(())) => {}
    Ok(Err(error)) => {
      eprintln!("the `{name}` tree:\n{error}");
      failed.push(name);
    }
    // A panic's message is printed by its hook, before it is caught here.
    Err(_) => {
      eprintln!("the `{name}` tree panicked");
      failed.push(name);
    }
  }
}

fn main() {
  // The trees that failed: the script fails at its end when there is one.
  let mut failed = Vec::new();
  // 1. `app`: GraphQLx, Directory layout, with a `models/` submodule and every kind C1–C4 emit.
  let app_dir = Directory::read("app", "schemas/app", Layout::Directory, Tier::Std)
    .expect("schemas/app is readable");
  app_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let app_opts = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let app_gen = Base::new(app_opts);
  let app_pkg = app_dir.package();
  let app_schema = Schema::new(&app_gen, &app_pkg, &[]);
  tree(&mut failed, "app", || {
    build::write(&app_schema, &Limits::new(), &Options::new(), "app.rs").map(drop)
  });

  // 2. `legacy`: GraphQL, Flat layout, File form.
  let legacy_dir = Directory::read("legacy", "schemas/legacy", Layout::Flat, Tier::Std)
    .expect("schemas/legacy is readable");
  legacy_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let legacy_opts = CodegenOptions::new().with_base_form(BaseForm::File);
  let legacy_gen = Base::new(legacy_opts);
  let legacy_pkg = legacy_dir.package();
  let legacy_schema = Schema::new(&legacy_gen, &legacy_pkg, &[]);
  tree(&mut failed, "legacy", || {
    build::write(&legacy_schema, &Limits::new(), &Options::new(), "legacy.rs").map(drop)
  });

  // 3. `names`: Review Focus 2 — Rust keywords, prelude types, primitives, `str` module, and
  // dependency packages named `vitrina` and `packvec`.
  let names_dir = Directory::read("names", "schemas/names/root", Layout::Directory, Tier::Std)
    .expect("schemas/names/root is readable")
    .with_dependencies(["vitrina", "packvec"]);
  let vitrina_dir = Directory::read("vitrina", "schemas/names/vitrina", Layout::Flat, Tier::Std)
    .expect("schemas/names/vitrina is readable");
  let packvec_dir = Directory::read("packvec", "schemas/names/packvec", Layout::Flat, Tier::Std)
    .expect("schemas/names/packvec is readable");
  names_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  vitrina_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  packvec_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let names_opts = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let names_gen = Base::new(names_opts);
  let names_pkg = names_dir.package();
  let dep_pkgs = [vitrina_dir.package(), packvec_dir.package()];
  let names_schema = Schema::new(&names_gen, &names_pkg, &dep_pkgs);
  tree(&mut failed, "names", || {
    build::write(&names_schema, &Limits::new(), &Options::new(), "names.rs").map(drop)
  });

  // 4. `generic`: E16's Part 1 generic items, CG2's default fixture, and map/set collections.
  let generic_dir = Directory::read("generic", "schemas/generic", Layout::Flat, Tier::Std)
    .expect("schemas/generic is readable");
  generic_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let generic_gen = Base::new(CodegenOptions::new());
  let generic_pkg = generic_dir.package();
  let generic_schema = Schema::new(&generic_gen, &generic_pkg, &[]);
  tree(&mut failed, "generic", || {
    build::write(
      &generic_schema,
      &Limits::new(),
      &Options::new(),
      "generic.rs",
    )
    .map(drop)
  });

  // 5. `routes`: each form of a Rust type string, beside items and a type parameter that share a
  // name with what the strings mean.
  let routes_dir = Directory::read("routes", "schemas/routes", Layout::Flat, Tier::Std)
    .expect("schemas/routes is readable");
  routes_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let routes_gen = Base::new(CodegenOptions::new());
  let routes_pkg = routes_dir.package();
  let routes_schema = Schema::new(&routes_gen, &routes_pkg, &[]);
  tree(&mut failed, "routes", || {
    build::write(&routes_schema, &Limits::new(), &Options::new(), "routes.rs").map(drop)
  });

  // 6. `patch`: an input object whose fields tell absent from null, read and written by serde.
  let patch_dir = Directory::read("patch", "schemas/patch", Layout::Flat, Tier::Std)
    .expect("schemas/patch is readable");
  patch_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let patch_derives = Derives::new().with_structs([
    parse_quote!(Debug),
    parse_quote!(Clone),
    parse_quote!(PartialEq),
    parse_quote!(::serde::Serialize),
    parse_quote!(::serde::Deserialize),
  ]);
  let patch_opts = CodegenOptions::new()
    .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
    .with_derives(patch_derives);
  let patch_gen = Base::new(patch_opts);
  let patch_pkg = patch_dir.package();
  let patch_schema = Schema::new(&patch_gen, &patch_pkg, &[]);
  tree(&mut failed, "patch", || {
    build::write(&patch_schema, &Limits::new(), &Options::new(), "patch.rs").map(drop)
  });

  // 7. `borrowed`: a tree that names the items `smear-codegen-ops` holds, at arguments that are
  // foreign to both crates. A plugin states the package, and the options say nothing of it.
  let borrowed_dir = Directory::read("borrowed", "schemas/borrowed", Layout::Flat, Tier::Std)
    .expect("schemas/borrowed is readable")
    .with_dependencies(["ops"]);
  let ops_dir = Directory::read(
    "ops",
    "../smear-codegen-ops/schemas/ops",
    Layout::Flat,
    Tier::Std,
  )
  .expect("the schemas of `smear-codegen-ops` are readable");
  borrowed_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  ops_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let borrowed_opts =
    CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  let bridge = Bridge([ExternPackage::new(
    "ops",
    parse_quote!(::smear_codegen_ops::schema::ops),
  )]);
  let borrowed_gen = Base::new(borrowed_opts);
  let borrowed_pkg = borrowed_dir.package();
  let ops_pkgs = [ops_dir.package()];
  let borrowed_schema =
    Schema::new(&borrowed_gen, &borrowed_pkg, &ops_pkgs).with_plugins(&[&bridge]);
  tree(&mut failed, "borrowed", || {
    build::write(
      &borrowed_schema,
      &Limits::new(),
      &Options::new(),
      "borrowed.rs",
    )
    .map(drop)
  });

  // 8. `plugged`: a tree that a plugin adds to, beside a generator that changes its layout.
  let plugged_dir = Directory::read("plugged", "schemas/plugged", Layout::Flat, Tier::Std)
    .expect("schemas/plugged is readable");
  plugged_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let plugged_gen =
    Plugged(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let plugged_pkg = plugged_dir.package();
  let plugged_schema = Schema::new(&plugged_gen, &plugged_pkg, &[]).with_plugins(&[&Columns]);
  tree(&mut failed, "plugged", || {
    build::write(
      &plugged_schema,
      &Limits::new(),
      &Options::new(),
      "plugged.rs",
    )
    .map(drop)
  });

  // 9. `interfaces`: an interface in one module, and objects that implement it in two others.
  let interfaces_dir = Directory::read(
    "interfaces",
    "schemas/interfaces",
    Layout::Directory,
    Tier::Std,
  )
  .expect("schemas/interfaces is readable");
  interfaces_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let interfaces_gen =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let interfaces_pkg = interfaces_dir.package();
  let interfaces_schema = Schema::new(&interfaces_gen, &interfaces_pkg, &[]);
  tree(&mut failed, "interfaces", || {
    build::write(
      &interfaces_schema,
      &Limits::new(),
      &Options::new(),
      "interfaces.rs",
    )
    .map(drop)
  });

  // 10. `unions`: a recursive one, a generic one, and one that reads its parameter both ways.
  let unions_dir = Directory::read("unions", "schemas/unions", Layout::Flat, Tier::Std)
    .expect("schemas/unions is readable");
  unions_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let unions_gen =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let unions_pkg = unions_dir.package();
  let unions_schema = Schema::new(&unions_gen, &unions_pkg, &[]);
  tree(&mut failed, "unions", || {
    build::write(&unions_schema, &Limits::new(), &Options::new(), "unions.rs").map(drop)
  });

  // 11. `rows` and `api`: two trees of one schema that share their values.
  let runs_dir = Directory::read("app", "schemas/runs", Layout::Flat, Tier::Std)
    .expect("schemas/runs is readable");
  runs_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let runs_gen = Base::new(CodegenOptions::new());
  let runs_pkg = runs_dir.package();
  let runs_schema = Schema::new(&runs_gen, &runs_pkg, &[]);
  tree(&mut failed, "runs", || {
    build::write_runs(&runs_schema, &Limits::new(), &Options::new(), |runs| {
      two_trees(runs, &runs_gen);
    })
    .map(drop)
  });

  // 9. `facts`: what `@rust` says of types of the fixture's own.
  let facts_dir = Directory::read("facts", "schemas/facts", Layout::Flat, Tier::Std)
    .expect("schemas/facts is readable");
  facts_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let facts_gen =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let facts_pkg = facts_dir.package();
  let facts_schema = Schema::new(&facts_gen, &facts_pkg, &[]);
  tree(&mut failed, "facts", || {
    build::write(&facts_schema, &Limits::new(), &Options::new(), "facts.rs").map(drop)
  });

  // The `switches` tree: every switch that is off unless set.
  let switches_dir = Directory::read("switches", "schemas/switches", Layout::Flat, Tier::Std)
    .expect("schemas/switches is readable");
  switches_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let switches_gen = Base::new(
    CodegenOptions::new()
      .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
      .with_default_impls(true)
      .with_schema_defaults(true)
      .with_display(true),
  );
  let switches_pkg = switches_dir.package();
  let switches_schema = Schema::new(&switches_gen, &switches_pkg, &[]);
  tree(&mut failed, "switches", || {
    build::write(
      &switches_schema,
      &Limits::new(),
      &Options::new(),
      "switches.rs",
    )
    .map(drop)
  });

  // The `registered` trees: what a downstream registers from Rust, over a GraphQLx root and over a
  // GraphQL one. Each root is a library, whose schema the route extends with none to extend.
  for (dir, form, text, file) in [
    (
      "schemas/registered",
      BaseForm::Package,
      "string",
      "registered.rs",
    ),
    (
      "schemas/registered_graphql",
      BaseForm::File,
      "String",
      "registered_graphql.rs",
    ),
  ] {
    let registered_dir = Directory::read("registered", dir, Layout::Flat, Tier::Std)
      .expect("the registered schema is readable");
    registered_dir
      .rerun_if_changed()
      .expect("cargo reads rerun-if-changed lines");
    let options = CodegenOptions::new().with_base_form(form).with_waived([
      schema::MISSING_QUERY_ROOT_OPERATION_TYPE,
      schema::SCHEMA_EXTENSION_WITHOUT_SCHEMA,
    ]);
    let shop = Downstream::new("shop", &options)
      .with_definitions("enum Unit { EACH PAIR }")
      .with_scalar(
        Scalar::new("Money", "crate::facts_types::Cents", Tier::Core)
          .with_copy()
          .with_const_literal("crate::facts_types::cents"),
      )
      .with_route(text, "::std::string::String");
    let registered_gen = Base::new(options);
    let registered_pkg = registered_dir.package();
    let downstreams = [&shop];
    let registered_schema =
      Schema::new(&registered_gen, &registered_pkg, &[]).with_downstreams(&downstreams);
    tree(&mut failed, file, || {
      build::write(&registered_schema, &Limits::new(), &Options::new(), file).map(drop)
    });
  }

  // The `wire` tree: serde's traits on every item.
  let wire_dir = Directory::read("wire", "schemas/wire", Layout::Flat, Tier::Std)
    .expect("schemas/wire is readable");
  wire_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let wire_gen = Base::new(
    CodegenOptions::new()
      .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
      .with_serde(Some(SerdeOptions::new())),
  );
  let wire_pkg = wire_dir.package();
  let wire_schema = Schema::new(&wire_gen, &wire_pkg, &[]);
  tree(&mut failed, "wire", || {
    build::write(&wire_schema, &Limits::new(), &Options::new(), "wire.rs").map(drop)
  });

  // The `constants` tree.
  let constants_dir = Directory::read("app", "schemas/constants", Layout::Flat, Tier::Std)
    .expect("schemas/constants is readable");
  constants_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let constants_gen =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let constants_pkg = constants_dir.package();
  let constants_schema = Schema::new(&constants_gen, &constants_pkg, &[]);
  tree(&mut failed, "constants", || {
    build::write(
      &constants_schema,
      &Limits::new(),
      &Options::new(),
      "constants.rs",
    )
    .map(drop)
  });

  // The `type_defaults` tree.
  let type_defaults_dir = Directory::read("app", "schemas/type_defaults", Layout::Flat, Tier::Std)
    .expect("schemas/type_defaults is readable");
  type_defaults_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let type_defaults_gen = Base::new(
    CodegenOptions::new()
      .with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE])
      .with_default_impls(true),
  );
  let type_defaults_pkg = type_defaults_dir.package();
  let type_defaults_schema = Schema::new(&type_defaults_gen, &type_defaults_pkg, &[]);
  tree(&mut failed, "type_defaults", || {
    build::write(
      &type_defaults_schema,
      &Limits::new(),
      &Options::new(),
      "type_defaults.rs",
    )
    .map(drop)
  });

  // The `generic_interfaces` tree.
  let generic_interfaces_dir =
    Directory::read("app", "schemas/generic_interfaces", Layout::Flat, Tier::Std)
      .expect("schemas/generic_interfaces is readable");
  generic_interfaces_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let generic_interfaces_gen =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let generic_interfaces_pkg = generic_interfaces_dir.package();
  let generic_interfaces_schema =
    Schema::new(&generic_interfaces_gen, &generic_interfaces_pkg, &[]);
  tree(&mut failed, "generic_interfaces", || {
    build::write(
      &generic_interfaces_schema,
      &Limits::new(),
      &Options::new(),
      "generic_interfaces.rs",
    )
    .map(drop)
  });

  // The `aliases` tree.
  let aliases_dir = Directory::read("app", "schemas/aliases", Layout::Flat, Tier::Std)
    .expect("schemas/aliases is readable");
  aliases_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let aliases_gen =
    Base::new(CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]));
  let aliases_pkg = aliases_dir.package();
  let aliases_schema = Schema::new(&aliases_gen, &aliases_pkg, &[]);
  tree(&mut failed, "aliases", || {
    build::write(
      &aliases_schema,
      &Limits::new(),
      &Options::new(),
      "aliases.rs",
    )
    .map(drop)
  });

  // The `arguments` tree: a struct for the arguments of each field, which a plugin turns on, under serde.
  let arguments_dir = Directory::read("app", "schemas/arguments", Layout::Flat, Tier::Std)
    .expect("schemas/arguments is readable");
  arguments_dir
    .rerun_if_changed()
    .expect("cargo reads rerun-if-changed lines");
  let arguments_gen = Base::new(CodegenOptions::new().with_serde(Some(SerdeOptions::new())));
  let arguments_pkg = arguments_dir.package();
  let arguments_schema = Schema::new(&arguments_gen, &arguments_pkg, &[]).with_plugins(&[&Answers]);
  tree(&mut failed, "arguments", || {
    build::write(
      &arguments_schema,
      &Limits::new(),
      &Options::new(),
      "arguments.rs",
    )
    .map(drop)
  });

  assert!(
    failed.is_empty(),
    "these trees failed: {}",
    failed.join(", ")
  );
}
