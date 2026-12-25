use quote::format_ident;
use smear_compiler::graphqlx::{Analysis, Def, DefId, Model, Namespace};
use syn::{Item as SynItem, parse_quote};
use tokora::diagnostic::Diagnose;

use super::{Space, defined};
use crate::{
  ArgumentOptions, Base, CodegenOptions, DiagnosticKind, GenCx, Generator, HeldType, Item, Items,
  Output, Plan, Plugin, PluginCx,
  test_support::{analyze_all, run_with, stating},
};

#[test]
fn each_item_defines_its_names() {
  use Space::{Macro, Type, Value};

  let rows: &[(SynItem, &[Space])] = &[
    (
      parse_quote!(
        enum X {}
      ),
      &[Type],
    ),
    (
      parse_quote!(
        union X {
          a: u8,
        }
      ),
      &[Type],
    ),
    (
      parse_quote!(
        trait X {}
      ),
      &[Type],
    ),
    (
      parse_quote!(
        trait X = Copy;
      ),
      &[Type],
    ),
    (
      parse_quote!(
        type X = u8;
      ),
      &[Type],
    ),
    (
      parse_quote!(
        mod X {}
      ),
      &[Type],
    ),
    (
      parse_quote!(
        struct X {
          a: u8,
        }
      ),
      &[Type],
    ),
    (
      parse_quote!(
        struct X;
      ),
      &[Type, Value],
    ),
    (
      parse_quote!(
        struct X(u8);
      ),
      &[Type, Value],
    ),
    (
      parse_quote!(
        const X: u8 = 0;
      ),
      &[Value],
    ),
    (
      parse_quote!(
        static X: u8 = 0;
      ),
      &[Value],
    ),
    (
      parse_quote!(
        fn X() {}
      ),
      &[Value],
    ),
    (
      parse_quote!(
        const _: u8 = 0;
      ),
      &[],
    ),
    (
      parse_quote!(
        macro_rules! X {
          () => {};
        }
      ),
      &[Macro],
    ),
    (parse_quote!(impl X {}), &[]),
    (
      parse_quote!(
        #[cfg(a)]
        struct X;
      ),
      &[],
    ),
  ];
  for (item, expected) in rows {
    let found = defined(item).unwrap_or_else(|what| panic!("{what}: {item:?}"));
    let spaces: Vec<Space> = found.iter().map(|&(space, _)| space).collect();
    assert_eq!(spaces, *expected, "{item:?}");
    assert!(found.iter().all(|(_, name)| *name == "X"), "{item:?}");
  }

  let unread: Vec<(SynItem, &str)> = vec![
    (
      parse_quote!(
        use crate::x;
      ),
      "a `use`",
    ),
    (
      parse_quote!(
        extern crate core;
      ),
      "an `extern crate`",
    ),
    (
      parse_quote!(
        extern "C" {}
      ),
      "an `extern` block",
    ),
    (parse_quote!(include!("x.rs");), "a macro invocation"),
    (
      SynItem::Verbatim(quote::quote!(
        use {::core::fmt, ::core::mem};
      )),
      "syntax syn does not model",
    ),
  ];
  for (item, what) in &unread {
    assert_eq!(defined(item).err(), Some(*what), "{item:?}");
  }
}

type Hook = fn(Def<'_>) -> Vec<SynItem>;

/// The items of `hook`, or of `root` at the root package's first definition.
fn items(def: Def<'_>, hook: Hook) -> Items {
  hook(def).into_iter().fold(Items::new(), |items, item| {
    items.with(Item::syn(def.location(), item))
  })
}

/// A plugin that adds what its functions answer.
struct Adds {
  name: &'static str,
  items: Hook,
  root: Hook,
}

impl Adds {
  /// The plugin `name` that adds the items of `items` for each definition.
  fn new(name: &'static str, items: Hook) -> Self {
    Self {
      name,
      items,
      root: |_| Vec::new(),
    }
  }

  /// The plugin `name` that adds those of `root` to the tree's root.
  fn at_root(name: &'static str, root: Hook) -> Self {
    Self {
      root,
      ..Self::new(name, |_| Vec::new())
    }
  }
}

impl Plugin for Adds {
  fn name(&self) -> &str {
    self.name
  }

  fn items(&self, _cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
    items(def, self.items)
  }

  fn root_items(&self, cx: &mut PluginCx<'_, '_>) -> Items {
    let model = cx.model();
    items(first(model), self.root)
  }
}

/// The root package's first definition.
fn first(model: &Model) -> Def<'_> {
  let module = model.package(model.root_package()).root_module();
  let def = model.module(module).defs().into_iter().next();
  model.def(def.expect("a definition"))
}

/// The base, with `extra_items` of its own.
struct Extra(CodegenOptions, Hook);

impl Generator for Extra {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    items(def, self.1)
  }
}

fn def(model: &Model, name: &str) -> DefId {
  model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("no type `{name}`"))
}

fn run(text: &str, plugins: &[&dyn Plugin]) -> (Analysis, Output) {
  let analysis = analyze_all(&[("app", text)]);
  let base = Base::new(stating(&[]));
  let output = run_with(&base, Plan::new(&analysis), plugins, &analysis);
  (analysis, output)
}

/// `item` when `def` is `name`.
fn when(def: Def<'_>, name: &str, item: SynItem) -> Vec<SynItem> {
  if def.name() == name {
    vec![item]
  } else {
    Vec::new()
  }
}

/// Asserts that `output` holds one report, of `kind`, whose text holds each of `texts`, with
/// `labels` labels.
fn one_report(output: &Output, kind: DiagnosticKind, texts: &[&str], labels: usize) {
  assert!(output.file().is_none(), "{texts:?}");
  let [report] = output.diagnostics().iter().collect::<Vec<_>>()[..] else {
    panic!("{texts:?}: not one report: {:#?}", output.diagnostics());
  };
  assert_eq!(report.code(), kind.code(), "{texts:?}");
  let message = report.to_string();
  for text in texts {
    assert!(message.contains(text), "{message}");
  }
  assert_eq!(report.labels(), labels, "{message}");
}

const COLLISION: DiagnosticKind = DiagnosticKind::NameCollision;

#[test]
fn two_generators_give_one_name() {
  let columns: Hook = |def| {
    when(
      def,
      "Post",
      parse_quote!(
        pub struct PostColumns;
      ),
    )
  };
  let rows: Hook = columns;

  // A definition's item.
  let text = "type Post { n: Int }\ntype PostColumns { n: Int }\n";
  let (analysis, output) = run(text, &[&Adds::new("columns", columns)]);
  one_report(
    &output,
    COLLISION,
    &[
      "the plugin `columns` adds `PostColumns` for `Post`",
      "the generator's item for `PostColumns` has that name in the module `app` already",
    ],
    1,
  );
  let model = analysis.model();
  let report = output.diagnostics().iter().next().expect("a report");
  assert_eq!(report.primary(), model.def(def(model, "Post")).location());

  // A module of the schema.
  let (_, output) = run(
    "type Post { n: Int }\nmod models { type A { n: Int } }\n",
    &[&Adds::new("columns", |def| {
      when(
        def,
        "Post",
        parse_quote!(
          mod models {}
        ),
      )
    })],
  );
  one_report(
    &output,
    COLLISION,
    &["the module `models` has that name"],
    1,
  );

  // The root's own names.
  for (root, labels, other) in [
    (
      (|_| {
        vec![parse_quote!(
          enum Scope {}
        )]
      }) as Hook,
      0,
      "the tree's scope marker has that name in the tree's root",
    ),
    (
      |_| {
        vec![parse_quote!(
          mod app {}
        )]
      },
      1,
      "the module `app`",
    ),
  ] {
    let (_, output) = run("type Post { n: Int }\n", &[&Adds::at_root("columns", root)]);
    one_report(&output, COLLISION, &[other], labels);
  }

  // Two plugins, for one definition.
  let two: [&dyn Plugin; 2] = [&Adds::new("rows", rows), &Adds::new("columns", columns)];
  let (_, output) = run("type Post { n: Int }\n", &two);
  one_report(
    &output,
    COLLISION,
    &[
      "the plugin `columns` adds",
      "the plugin `rows`'s item for `Post` has",
    ],
    0,
  );

  // `r#` is no part of a name.
  let (_, output) = run(
    "type Post { n: Int }\n",
    &[&Adds::new("columns", |def| {
      when(
        def,
        "Post",
        parse_quote!(
          pub struct r#Post;
        ),
      )
    })],
  );
  one_report(&output, COLLISION, &["for `Post`"], 0);

  // A unit struct is a value too, and a struct with named fields is none.
  let constant = Adds::new("rows", |def| {
    when(
      def,
      "Post",
      parse_quote!(
        pub const Row: u8 = 0;
      ),
    )
  });
  let unit = Adds::new("columns", |def| {
    when(
      def,
      "Post",
      parse_quote!(
        pub struct Row;
      ),
    )
  });
  let named = Adds::new("columns", |def| {
    when(
      def,
      "Post",
      parse_quote!(
        pub struct Row {
          n: u8,
        }
      ),
    )
  });
  let text = "type Post { n: Int }\n";
  one_report(&run(text, &[&unit, &constant]).1, COLLISION, &["`Row`"], 0);
  assert!(run(text, &[&named, &constant]).1.file().is_some());
}

#[test]
fn two_generators_give_one_associated_name() {
  let at_app: Hook = |def| {
    when(
      def,
      "Post",
      parse_quote!(
        impl super::app::Post {
          pub fn table() {}
        }
      ),
    )
  };
  let bare: Hook = |def| {
    when(
      def,
      "Post",
      parse_quote!(
        impl Post {
          pub fn table() {}
        }
      ),
    )
  };
  let at_root: Hook = |_| {
    vec![parse_quote!(
      impl self::app::Post {
        pub fn table() {}
      }
    )]
  };
  let text = "type Post { table: String! }\n";
  for plugin in [
    Adds::new("columns", bare),
    Adds::new("columns", at_app),
    Adds::at_root("columns", at_root),
  ] {
    one_report(
      &run(text, &[&plugin]).1,
      COLLISION,
      &[
        "the plugin `columns` adds `table` to `Post`",
        "from the generator's item for `Post`",
      ],
      0,
    );
  }

  let constant = Adds::new("columns", |def| {
    when(
      def,
      "Grade",
      parse_quote!(
        impl Grade {
          pub const A: u8 = 0;
        }
      ),
    )
  });
  one_report(
    &run("enum Grade { A B }\n", &[&constant]).1,
    COLLISION,
    &["adds `A` to `Grade`"],
    0,
  );

  let on_arguments = Adds::new("columns", |def| {
    when(
      def,
      "User",
      parse_quote!(
        impl UserOrdersArgs {
          pub fn set_first(&self) {}
        }
      ),
    )
  });
  let analysis = analyze_all(&[("app", "type User { orders(first: Int): Int }\n")]);
  let on = stating(&[]).with_arguments(Some(ArgumentOptions::new()));
  let output = run_with(
    &Base::new(on),
    Plan::new(&analysis),
    &[&on_arguments],
    &analysis,
  );
  one_report(
    &output,
    COLLISION,
    &[
      "the plugin `columns` adds `set_first` to `UserOrdersArgs`",
      "from the generator's item for `User`",
    ],
    0,
  );

  let on_value = Adds::new("columns", |def| {
    when(
      def,
      "Priced",
      parse_quote!(
        impl super::app::PricedValue {
          pub const Money: u8 = 0;
        }
      ),
    )
  });
  let text = "interface Priced { cents: Int! }\ntype Money implements Priced { cents: Int! }\n";
  one_report(
    &run(text, &[&on_value]).1,
    COLLISION,
    &["adds `Money` to `PricedValue`"],
    0,
  );

  // One plugin knows what it wrote for two arguments; two do not know of each other.
  let first: Hook = |def| {
    when(
      def,
      "Page",
      parse_quote!(
        impl Page<u8> {
          pub fn x() {}
        }
      ),
    )
  };
  let both: Hook = |def| {
    let mut items = when(
      def,
      "Page",
      parse_quote!(
        impl Page<u8> {
          pub fn x() {}
        }
      ),
    );
    items.extend(when(
      def,
      "Page",
      parse_quote!(
        impl Page<u16> {
          pub fn x() {}
        }
      ),
    ));
    items
  };
  let text = "type Page<T> { v: T }\n";
  let output = run(text, &[&Adds::new("columns", both)]).1;
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  let two: [&dyn Plugin; 2] = [&Adds::new("columns", first), &Adds::new("rows", first)];
  one_report(
    &run(text, &two).1,
    COLLISION,
    &["the plugin `rows` adds `x` to `Page`"],
    0,
  );
}

#[test]
fn what_defines_no_name_meets_none() {
  let nothing: Hook = |def| {
    when(
      def,
      "Post",
      parse_quote!(
        const _: () = ();
      ),
    )
  };
  let two: [&dyn Plugin; 2] = [&Adds::new("columns", nothing), &Adds::new("rows", nothing)];
  let text = "type Post { n: Int }\n";
  assert!(run(text, &two).1.file().is_some());

  let on: Hook = |def| {
    when(
      def,
      "Post",
      parse_quote!(
        #[cfg(a)]
        struct X;
      ),
    )
  };
  let off: Hook = |def| {
    when(
      def,
      "Post",
      parse_quote!(
        #[cfg(not(a))]
        struct X;
      ),
    )
  };
  let two: [&dyn Plugin; 2] = [&Adds::new("columns", on), &Adds::new("rows", off)];
  assert!(run(text, &two).1.file().is_some());

  // Two of the owner's own are rustc's to report.
  let owner = Extra(stating(&[]), |def| {
    when(
      def,
      "Post",
      parse_quote!(
        struct PostColumns;
      ),
    )
  });
  let analysis = analyze_all(&[("app", "type Post { n: Int }\ntype PostColumns { n: Int }\n")]);
  let unrelated = Adds::new("rows", |_| Vec::new());
  let output = run_with(&owner, Plan::new(&analysis), &[&unrelated], &analysis);
  assert!(output.file().is_some(), "{:#?}", output.diagnostics());
}

#[test]
fn an_item_whose_names_cannot_be_read_is_refused() {
  let plain: [Hook; 5] = [
    |def| {
      when(
        def,
        "Post",
        parse_quote!(
          use crate::x;
        ),
      )
    },
    |def| {
      when(
        def,
        "Post",
        parse_quote!(
          extern crate core;
        ),
      )
    },
    |def| when(def, "Post", parse_quote!(include!("x.rs");)),
    |def| {
      when(
        def,
        "Post",
        parse_quote!(
          extern "C" {}
        ),
      )
    },
    |def| {
      when(
        def,
        "Post",
        parse_quote!(
          use {::core::fmt, ::core::mem};
        ),
      )
    },
  ];
  let inside: Hook = |def| {
    when(
      def,
      "Post",
      parse_quote!(
        impl Post {
          m!();
        }
      ),
    )
  };
  let text = "type Post { n: Int }\n";
  for hook in plain.into_iter().chain([inside]) {
    let (analysis, output) = run(text, &[&Adds::new("columns", hook)]);
    one_report(
      &output,
      DiagnosticKind::ModelError,
      &["the plugin `columns` returned", "cannot be read"],
      0,
    );

    // The owner's is rustc's to judge.
    let owner = Extra(stating(&[]), hook);
    let unrelated = Adds::new("columns", |_| Vec::new());
    let output = run_with(&owner, Plan::new(&analysis), &[&unrelated], &analysis);
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  }

  /// A plugin that puts what `0` answers inside a module.
  struct Nested(Hook);
  impl Plugin for Nested {
    fn name(&self) -> &str {
      "columns"
    }
    fn items(&self, _cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
      let name = format_ident!("nested_{}", def.name());
      (self.0)(def).into_iter().fold(Items::new(), |items, item| {
        items.with(Item::syn(def.location(), parse_quote!(mod #name { #item })))
      })
    }
  }
  for hook in plain {
    let output = run(text, &[&Nested(hook)]).1;
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  }
}

#[test]
fn a_type_held_beside_a_definition_is_added_by_someone() {
  let text = "type Author { n: Int }\ntype Post { author: Author }\n";
  let analysis = analyze_all(&[("app", text)]);
  let model = analysis.model();
  let author = def(model, "Author");
  let adds: Hook = |def| {
    when(
      def,
      "Author",
      parse_quote!(
        pub struct AuthorRef;
      ),
    )
  };
  let adds_under_a_cfg: Hook = |def| {
    when(
      def,
      "Author",
      parse_quote!(
        #[cfg(a)]
        pub struct AuthorRef;
      ),
    )
  };
  let nothing: Hook = |_| Vec::new();
  let run = |owner: Hook, plugins: &[&dyn Plugin]| {
    let mut plan = Plan::new(&analysis);
    plan.hold_as(author, HeldType::beside(parse_quote!(AuthorRef)));
    run_with(&Extra(stating(&[]), owner), plan, plugins, &analysis)
  };
  let idle = Adds::new("rows", nothing);
  let plugin = Adds::new("columns", adds);
  for output in [run(nothing, &[]), run(nothing, &[&idle])] {
    one_report(
      &output,
      DiagnosticKind::ModelError,
      &["the plan holds `Author` as `AuthorRef`, and nothing beside `Author` has that name"],
      0,
    );
    let report = output.diagnostics().iter().next().expect("a report");
    assert_eq!(report.primary(), model.def(author).location());
  }
  for output in [
    run(adds, &[]),
    run(adds_under_a_cfg, &[]),
    run(nothing, &[&plugin]),
  ] {
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
  }
}
