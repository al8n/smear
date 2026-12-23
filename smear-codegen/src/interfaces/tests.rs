use quote::ToTokens;
use smear_compiler::graphqlx::{Analysis, Def, DefId, MemberId, Model, Namespace};
use syn::{ImplItem, Item as SynItem, TraitItem, Type, parse_quote};
use tokora::diagnostic::Diagnose;

use crate::{
  CodegenOptions, DiagnosticKind, GenCx, Generated, Generator, HeldType, Item, Items, Plan, Run,
  test_support::{analyze_all, record_with, stating},
};

/// The base, whose tree has beside `Query` each type that a plan here holds a definition as.
struct Owner(CodegenOptions);

impl Generator for Owner {
  type Options = CodegenOptions;

  fn options(&self) -> &CodegenOptions {
    &self.0
  }

  fn extra_items(&self, _cx: &mut GenCx<'_, '_>, def: Def<'_>) -> Items {
    if def.name() != "Query" {
      return Items::new();
    }
    ["PostRef", "NodeRef", "AuthorRef"]
      .into_iter()
      .fold(Items::new(), |items, name| {
        let name = quote::format_ident!("{name}");
        let item = parse_quote!(#[derive(Debug, Clone)] pub struct #name;);
        items.with(Item::syn(def.location(), item))
      })
  }
}

fn def(model: &Model, name: &str) -> DefId {
  model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("no type `{name}`"))
}

/// The field `path` names: `Owner.field`.
fn field(model: &Model, path: &str) -> MemberId {
  let (owner, name) = path.split_once('.').expect("`Owner.field`");
  let fields = model.def(def(model, owner)).fields();
  fields
    .into_iter()
    .find(|&id| model.member(id).name() == name)
    .unwrap_or_else(|| panic!("no field `{path}`"))
}

/// The run over `analysis` of the tree at `crate::<root>`, by the plan that `plan` completes.
fn run<'a>(
  analysis: &'a Analysis,
  root: &str,
  plan: impl FnOnce(&mut Plan<'a>, &Model),
) -> Generated<'a> {
  let owner = Owner(stating(&[]));
  let mut made = Plan::new(analysis);
  let root = quote::format_ident!("{root}");
  made.at(parse_quote!(crate::#root));
  plan(&mut made, analysis.model());
  record_with(&owner, Run::new(&owner).with_plan(made), analysis)
}

/// The file of `generated`, written with nothing reported.
fn file<'g>(generated: &'g Generated<'_>) -> &'g str {
  let output = generated.output();
  assert!(
    output.diagnostics().is_empty(),
    "{:#?}",
    output.diagnostics()
  );
  output.file().expect("a file")
}

/// `text` with no white space.
fn compact(text: &str) -> String {
  text.chars().filter(|char| !char.is_whitespace()).collect()
}

/// Each report of `generated`, which wrote no file: its kind's code, where it starts, and its text.
fn reports(generated: &Generated<'_>) -> Vec<(&'static str, usize, String)> {
  assert!(generated.output().file().is_none());
  let reports = generated.output().diagnostics().iter();
  reports
    .map(|report| {
      let start = report.primary().span().map_or(0, |span| span.start());
      let help = report.help().unwrap_or_default();
      (report.code().as_str(), start, format!("{report} {help}"))
    })
    .collect()
}

/// The only one of them.
fn one_report(generated: &Generated<'_>) -> (&'static str, usize, String) {
  let mut found = reports(generated);
  assert_eq!(found.len(), 1, "{found:#?}");
  found.remove(0)
}

fn code(kind: DiagnosticKind) -> &'static str {
  kind.code().as_str()
}

/// The items of the module `app` of a file.
struct App(Vec<SynItem>);

impl App {
  fn of(generated: &Generated<'_>) -> Self {
    let items = syn::parse_file(file(generated)).expect("the file parses");
    let app = items.items.into_iter().find_map(|item| match item {
      SynItem::Mod(module) if module.ident == "app" => module.content,
      _ => None,
    });
    Self(app.expect("`pub mod app`").1)
  }

  /// The names of what the trait `name` declares; `None` with no such trait.
  fn declares(&self, name: &str) -> Option<Vec<String>> {
    self.0.iter().find_map(|item| match item {
      SynItem::Trait(item) if item.ident == name => {
        let items = item.items.iter().map(|item| match item {
          TraitItem::Fn(item) => item.sig.ident.to_string(),
          TraitItem::Const(item) => item.ident.to_string(),
          TraitItem::Type(item) => item.ident.to_string(),
          _ => panic!("another item"),
        });
        Some(items.collect())
      }
      _ => None,
    })
  }

  /// The signatures of the impl of the trait `name` for `of`; `None` with no such impl.
  fn implements(&self, name: &str, of: &str) -> Option<Vec<String>> {
    let last = |path: &syn::Path| path.segments.last().map(|last| last.ident.to_string());
    self.0.iter().find_map(|item| {
      let SynItem::Impl(item) = item else {
        return None;
      };
      let (trait_, _) = item.trait_.as_ref()?;
      let Type::Path(ty) = item.self_ty.as_ref() else {
        return None;
      };
      if last(trait_).as_deref() != Some(name) || last(&ty.path).as_deref() != Some(of) {
        return None;
      }
      let items = item.items.iter().filter_map(|item| match item {
        ImplItem::Fn(item) => Some(compact(&item.sig.to_token_stream().to_string())),
        _ => None,
      });
      Some(items.collect())
    })
  }

  /// Whether an item has the name `name`.
  fn has(&self, name: &str) -> bool {
    self.0.iter().any(|item| match item {
      SynItem::Struct(item) => item.ident == name,
      SynItem::Enum(item) => item.ident == name,
      SynItem::Trait(item) => item.ident == name,
      _ => false,
    })
  }
}

const SCHEMA: &str = "interface Node { id: ID!  author: Author  note: String }\n\
  interface Dated implements Node { id: ID!  author: Author  note: String  at: Int! }\n\
  type Author { id: ID! }\n\
  type Post implements Node { id: ID!  author: Author!  note: String }\n\
  type Event implements Node & Dated { id: ID!  author: Author  note: String  at: Int! }\n\
  union Hit = Post | Author\n\
  type Query { node: Node  dated: Dated  hit: Hit }\n";

/// Whether one of `lines` is a method of the name `name`.
fn reads(lines: &Option<Vec<String>>, name: &str) -> bool {
  let lines = lines.as_ref().expect("the impl");
  lines
    .iter()
    .any(|line| line.starts_with(&format!("fn{name}(")))
}

#[test]
fn what_a_plan_means_for_an_interface() {
  let analysis = analyze_all(&[("app", SCHEMA)]);
  let whole = run(&analysis, "rows", |_, _| {});
  let whole = file(&whole);

  let made = run(&analysis, "rows", |plan, model| {
    plan.leave_out(field(model, "Node.note"));
  });
  let app = App::of(&made);
  assert_eq!(app.declares("Node").unwrap(), ["id", "author"]);
  assert_eq!(app.declares("Dated").unwrap(), ["note", "at"]);
  assert!(!reads(&app.implements("Node", "Post"), "note"));
  assert!(reads(&app.implements("Dated", "Event"), "note"));

  // It never declared it.
  let made = run(&analysis, "rows", |plan, model| {
    plan.leave_out(field(model, "Dated.note"));
  });
  assert_eq!(file(&made), whole);

  let made = run(&analysis, "rows", |plan, model| {
    plan.leave_out(field(model, "Post.note"));
  });
  let (kind, at, text) = one_report(&made);
  let post = SCHEMA.find("type Post").unwrap();
  assert_eq!(kind, code(DiagnosticKind::ModelError));
  assert_eq!(at, post + SCHEMA[post..].find("note").unwrap());
  assert!(
    text.contains("leaves `Post.note` out, and the trait `Node` reads it"),
    "{text}"
  );
  let report = made.output().diagnostics().iter().next().unwrap();
  assert_eq!(report.labels(), 1);

  let made = run(&analysis, "rows", |plan, model| {
    for owner in ["Node", "Dated", "Post", "Event"] {
      plan.leave_out(field(model, &format!("{owner}.note")));
    }
  });
  assert!(!file(&made).contains("note"));
}

#[test]
fn what_a_skipped_definition_leaves_of_an_interface() {
  let analysis = analyze_all(&[("app", SCHEMA)]);
  let (node, dated) = ("node: Node", "dated: Dated");
  let position = |text: &str| SCHEMA.find(text).unwrap() + text.find(' ').unwrap() + 1;

  let made = run(&analysis, "rows", |plan, model| {
    plan
      .skip(def(model, "Node"))
      .leave_out(field(model, "Query.node"));
  });
  let app = App::of(&made);
  for name in ["Node", "NodeExt", "NodeValue"] {
    assert!(!app.has(name), "{name}");
  }
  assert_eq!(
    app.declares("Dated").unwrap(),
    ["id", "author", "note", "at"]
  );
  assert!(compact(file(&made)).contains("traitDated:super::Typename{"));
  assert!(app.implements("Typename", "Post").is_none());

  let made = run(&analysis, "rows", |plan, model| {
    plan.skip(def(model, "Node"));
  });
  let (kind, at, _) = one_report(&made);
  assert_eq!(
    (kind, at),
    (code(DiagnosticKind::Unsupported), position(node))
  );

  let made = run(&analysis, "rows", |plan, model| {
    plan.skip(def(model, "Event"));
  });
  let found = reports(&made);
  let mut places: Vec<usize> = found.iter().map(|&(_, at, _)| at).collect();
  places.sort_unstable();
  assert_eq!(places, [position(node), position(dated)]);
  for (kind, _, text) in &found {
    assert_eq!(*kind, code(DiagnosticKind::ValueEnumRequired));
    assert!(
      text.contains("`Event` implements it, and this run gives it no item"),
      "{text}"
    );
  }

  let made = run(&analysis, "rows", |plan, model| {
    plan
      .skip(def(model, "Event"))
      .leave_out(field(model, "Query.node"))
      .leave_out(field(model, "Query.dated"));
  });
  let app = App::of(&made);
  assert!(!app.has("NodeValue") && !app.has("DatedValue"));
  assert_eq!(app.declares("NodeExt").unwrap(), ["TYPENAME"]);

  let made = run(&analysis, "rows", |plan, model| {
    plan
      .skip(def(model, "Hit"))
      .leave_out(field(model, "Query.hit"));
  });
  assert!(!App::of(&made).has("Hit"));

  let made = run(&analysis, "rows", |plan, model| {
    plan.skip(def(model, "Author"));
  });
  let found = reports(&made);
  // A field of each interface and of each object that lists one, and the member of `Hit`.
  assert_eq!(found.len(), 5, "{found:#?}");
  let hit = SCHEMA.find("| Author").unwrap() + 2;
  assert!(found.iter().any(|&(_, at, _)| at == hit), "{found:#?}");
  for (kind, at, _) in &found {
    assert_eq!(*kind, code(DiagnosticKind::Unsupported));
    assert!(SCHEMA[*at..].starts_with("Author"));
  }
}

#[test]
fn what_a_held_definition_leaves_of_an_interface() {
  let analysis = analyze_all(&[("app", SCHEMA)]);
  let post = || HeldType::beside(parse_quote!(PostRef));
  let made = run(&analysis, "rows", |plan, model| {
    plan.hold_as(def(model, "Post"), post());
  });
  let (kind, at, text) = one_report(&made);
  assert_eq!(kind, code(DiagnosticKind::ValueEnumRequired));
  assert_eq!(at, SCHEMA.find("node: Node").unwrap() + 6);
  assert!(
    text.contains("`Post` implements it, and is held as `PostRef`"),
    "{text}"
  );

  let made = run(&analysis, "rows", |plan, model| {
    plan
      .hold_as(def(model, "Post"), post())
      .hold_as(def(model, "Node"), HeldType::beside(parse_quote!(NodeRef)));
  });
  let text = compact(file(&made));
  assert!(
    text.contains("node:::core::option::Option<super::app::NodeRef>"),
    "{text}"
  );
  assert!(text.contains("Post(super::app::PostRef)"), "{text}");
  assert!(App::of(&made).implements("Node", "Post").is_some());

  let made = run(&analysis, "rows", |plan, model| {
    let author = def(model, "Author");
    plan
      .hold_as(author, HeldType::beside(parse_quote!(AuthorRef)))
      .skip(author);
  });
  let app = App::of(&made);
  let line = "fnauthor(&self)->::core::option::Option<&super::app::AuthorRef>";
  for of in ["Post", "Event", "NodeValue"] {
    let lines = app.implements("Node", of).expect("the impl");
    assert!(lines.iter().any(|found| found == line), "{of}: {lines:?}");
  }
  let text = compact(file(&made));
  assert!(text.contains(&format!("{line};")), "{text}");
  assert!(text.contains("Author(super::app::AuthorRef)"), "{text}");
  assert!(!app.has("Author"));
}

const MARKED: &str = "interface Mark @marker\n\
  type Fee implements Mark { cents: Int! }\n\
  enum Status implements Mark { A B }\n\
  scalar Stamp implements Mark @extern(lang: \"rust\", type: \"::t::Stamp\")\n\
  type Wrap<T> where T: Mark { v: T! }\n\
  type Query { w: Wrap<Fee>  s: Status  at: Stamp }\n";

/// What the impls of the marker `Mark` in `generated`'s file are for, each with the marker's path.
fn marks(generated: &Generated<'_>) -> Vec<String> {
  let text = compact(file(generated));
  let mut found: Vec<String> = text
    .split("impl")
    .filter_map(|text| Some(text.split_once("{}")?.0))
    .filter(|text| text.contains("::Markfor"))
    .map(|text| text.replace("Markfor", "Mark for "))
    .collect();
  found.sort_unstable();
  found
}

fn cents() -> HeldType {
  HeldType::new(parse_quote!(crate::Cents))
}

#[test]
fn a_marker_on_a_found_item_with_a_bound_is_refused() {
  let text = "interface Kept @marker\ninterface Tagged @marker\n\
              type Fee implements Kept { cents: Int! }\n\
              type Wrap<T> implements Tagged where T: Kept { v: T! }\ntype Query { w: Wrap<Fee> }\n";
  let analysis = analyze_all(&[("app", text)]);
  let first = run(&analysis, "rows", |_, _| {});
  let first = first.written().expect("a record");
  let made = run(&analysis, "api", |plan, model| {
    plan
      .find_in(def(model, "Wrap"), first)
      .find_in(def(model, "Kept"), first);
  });
  let (kind, at, _) = one_report(&made);
  assert_eq!(kind, code(DiagnosticKind::Unsupported));
  assert_eq!(Some(at), text.find("Tagged where"));
}

#[test]
fn an_identity_impl_for_a_found_item_with_a_bound_is_of_its_argument() {
  let text = "interface Kept @marker\ntype Fee implements Kept { cents: Int! }\n\
              type Wrap<T> where T: Kept { v: T! }\ntype Page<T> { a: T!  b: T }\n\
              type Query { p: Page<Wrap<Fee>> }\n";
  let analysis = analyze_all(&[("app", text)]);
  let first = run(&analysis, "rows", |_, _| {});
  let first = first.written().expect("a record");
  let made = run(&analysis, "api", |plan, model| {
    plan
      .find_in(def(model, "Wrap"), first)
      .find_in(def(model, "Kept"), first);
  });
  let text = compact(file(&made));
  let expected = "impl::vitrina::Nullness<self::Scope>forcrate::rows::app::Wrap<self::app::Fee>{";
  assert!(text.contains(expected), "{text}");
}

#[test]
fn a_marker_has_rows_of_its_own() {
  const HERE: &str = "super::app::Mark for ";
  const THERE: &str = "crate::rows::app::Mark for ";
  let analysis = analyze_all(&[("app", MARKED)]);
  let model = analysis.model();
  let first = run(&analysis, "rows", |_, _| {});
  let first = first.written().expect("a record");
  let all = |marker: &str, of: &[&str]| -> Vec<String> {
    let mut all: Vec<String> = of.iter().map(|of| format!("{marker}{of}")).collect();
    all.sort_unstable();
    all
  };

  let made = run(&analysis, "api", |_, _| {});
  let own = ["super::app::Fee", "super::app::Status"];
  assert_eq!(marks(&made), all(HERE, &[own[0], own[1], "::t::Stamp"]));

  let made = run(&analysis, "api", |plan, model| {
    plan.find_in(def(model, "Fee"), first);
  });
  assert_eq!(
    marks(&made),
    all(
      HERE,
      &["crate::rows::app::Fee", "super::app::Status", "::t::Stamp"]
    )
  );

  let made = run(&analysis, "api", |plan, model| {
    plan.hold_as(def(model, "Fee"), cents());
  });
  assert_eq!(
    marks(&made),
    all(HERE, &[own[0], own[1], "::t::Stamp", "crate::Cents"])
  );

  let made = run(&analysis, "api", |plan, model| {
    plan.skip(def(model, "Mark"));
  });
  assert!(marks(&made).is_empty());
  assert!(!file(&made).contains("Mark"));

  let mark = def(model, "Mark");
  let made = run(&analysis, "api", |plan, _| {
    plan.find_in(mark, first);
  });
  assert_eq!(marks(&made), all(THERE, &own));
  let text = compact(file(&made));
  assert!(
    text.contains("structWrap<T>whereT:crate::rows::app::Mark"),
    "{text}"
  );

  let made = run(&analysis, "api", |plan, model| {
    plan
      .find_in(mark, first)
      .hold_as(def(model, "Fee"), cents());
  });
  assert_eq!(marks(&made), all(THERE, &[own[0], own[1], "crate::Cents"]));

  let made = run(&analysis, "api", |plan, model| {
    plan
      .find_in(mark, first)
      .hold_as(def(model, "Fee"), cents())
      .hold_as(def(model, "Stamp"), cents());
  });
  assert_eq!(marks(&made), all(THERE, &[own[0], own[1], "crate::Cents"]));

  // The first run held each as another type: the one that this run needs is not written yet.
  let held = run(&analysis, "rows", |plan, model| {
    plan.hold_as(def(model, "Fee"), cents()).hold_as(
      def(model, "Stamp"),
      HeldType::new(parse_quote!(crate::Ticks)),
    );
  });
  let held = held.written().expect("a record");
  let made = run(&analysis, "api", |plan, model| {
    plan.find_in(mark, held).hold_as(def(model, "Fee"), cents());
  });
  assert_eq!(marks(&made), all(THERE, &[own[0], own[1], "::t::Stamp"]));

  let wrap = def(model, "Wrap");
  let made = run(&analysis, "api", |plan, _| {
    plan.find_in(wrap, first);
  });
  let (kind, at, text) = one_report(&made);
  assert_eq!(kind, code(DiagnosticKind::ModelError));
  assert_eq!(
    Some(at),
    model.def(wrap).location().span().map(|span| span.start())
  );
  assert!(text.contains("`Mark`, which it names"), "{text}");

  let made = run(&analysis, "api", |plan, _| {
    plan.find_in(wrap, first).find_in(mark, first);
  });
  let text = compact(file(&made));
  assert!(
    text.contains("w:::core::option::Option<crate::rows::app::Wrap<super::app::Fee>>"),
    "{text}"
  );
  assert_eq!(marks(&made), all(THERE, &own));
}

#[test]
fn a_scalars_impl_of_a_found_marker_serves_a_type_that_a_plan_holds() {
  let text = format!(
    "{MARKED}scalar Cents implements Mark @extern(lang: \"rust\", type: \"crate::Cents\")\n"
  );
  let analysis = analyze_all(&[("app", &text)]);
  let first = run(&analysis, "rows", |_, _| {});
  let first = first.written().expect("a record");
  let made = run(&analysis, "api", |plan, model| {
    plan
      .find_in(def(model, "Mark"), first)
      .hold_as(def(model, "Fee"), cents());
  });
  assert_eq!(
    marks(&made),
    [
      "crate::rows::app::Mark for super::app::Fee",
      "crate::rows::app::Mark for super::app::Status",
    ]
  );
}
