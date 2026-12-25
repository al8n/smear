//! How the work grows with the schema: for each thing a schema can have more of, twice as many of
//! it takes at most about twice the steps. A shape found to grow faster is a new row.

use smear_compiler::graphqlx::{
  Analysis, Def, Layout, Limits, Options, Package, SourceFile, Tier, analyze as analyze_packages,
  schema,
};
use tokora::diagnostic::Diagnose;

use crate::{
  ArgumentOptions, Base, CodegenOptions, DiagnosticKind, Items, Output, Plan, Plugin, PluginCx,
  Run,
  steps::counted,
  test_support::{analyze, analyze_with_base, generate, record_with, run_with, stating},
  types::size::MAX_TYPES,
};

/// The brackets a schema may nest are 24 at the parser's default: what nests that way starts here.
const NESTED: usize = 10;
/// Where any other row starts.
const MANY: usize = 64;

/// What grows; the smaller size it is measured at, the greater being twice it; and the schema of a
/// size.
type Row = (&'static str, usize, fn(usize) -> Analysis);

/// `n` of what `one` writes, a space between them.
fn each(n: usize, one: impl Fn(usize) -> String) -> String {
  (0..n).map(one).collect::<Vec<_>>().join(" ")
}

/// `n` type arguments or parameters, a comma between them.
fn listed(n: usize, one: impl Fn(usize) -> String) -> String {
  (0..n).map(one).collect::<Vec<_>>().join(", ")
}

/// `inner` inside `n` pairs of `open` and `close`.
fn nested(n: usize, open: &str, inner: &str, close: &str) -> String {
  format!("{}{inner}{}", open.repeat(n), close.repeat(n))
}

/// The schema `text`, one file.
fn one(text: &str) -> Analysis {
  analyze(&[("schema.graphqlx", text)])
}

/// The schema `text`, one file, with the base's directives beside it.
fn one_with_base(text: &str) -> Analysis {
  let text = format!("use ^::codegen::rust\n{text}");
  analyze_with_base(&[("schema.graphqlx", &text)], &CodegenOptions::new())
}

const ROWS: &[Row] = &[
  ("definitions", MANY, |n| {
    one(&each(n, |i| format!("type T{i} {{ a: Int }}")))
  }),
  ("members of one definition", MANY, |n| {
    one(&format!(
      "type Q {{ {} }}",
      each(n, |i| format!("f{i}: Int"))
    ))
  }),
  ("type parameters of one definition", MANY, |n| {
    one(&format!(
      "type P<{}> {{ v: Int }}",
      listed(n, |i| format!("T{i}"))
    ))
  }),
  ("nesting of a list", NESTED, |n| {
    one(&format!("type Q {{ v: {} }}", nested(n, "[", "Int", "]")))
  }),
  ("nesting of a generic type", NESTED, |n| {
    one(&format!(
      "type W<T> {{ v: T }} type Q {{ v: {} }}",
      nested(n, "W<", "Int", ">")
    ))
  }),
  ("occurrences of one generic definition", MANY, |n| {
    one(&format!(
      "type W<T> {{ v: T }} type Q {{ {} }}",
      each(n, |i| format!("f{i}: W<Int>"))
    ))
  }),
  ("instantiations of one interface", MANY, |n| {
    one(&format!(
      "interface S<T> {{ v: T }} {} type Q {{ {} }}",
      each(n, |i| format!(
        "type U{i} {{ a: Int }} type A{i} implements S<U{i}> {{ v: U{i} }}"
      )),
      each(n, |i| format!("f{i}: S<U{i}>"))
    ))
  }),
  ("a literal's width", MANY, |n| {
    one(&format!(
      "input Q {{ v: [Int!]! = [{}] }}",
      listed(n, |_| String::from("1"))
    ))
  }),
  ("a literal's written depth", NESTED, |n| {
    one(&format!(
      "input R {{ next: R  v: Int }} input Q {{ r: R = {} }}",
      nested(n, "{ next: ", "{ v: 1 }", " }")
    ))
  }),
  ("a literal's filled depth", MANY, |n| {
    one(&format!(
      "{} input I{n} {{ v: Int = 1 }}",
      each(n, |i| format!("input I{i} {{ next: I{} = {{}} }}", i + 1))
    ))
  }),
  ("directives applied to one definition", MANY, |n| {
    one(&format!(
      "directive @tag repeatable on INPUT_OBJECT input C {} {{ v: Int }}",
      each(n, |_| String::from("@tag"))
    ))
  }),
  ("directives applied to one member", MANY, |n| {
    one(&format!(
      "directive @tag repeatable on INPUT_FIELD_DEFINITION input C {{ v: Int {} }}",
      each(n, |_| String::from("@tag"))
    ))
  }),
  ("modules", MANY, |n| {
    let paths: Vec<String> = (0..n).map(|i| format!("m{i}/t.graphqlx")).collect();
    let root: Package<&str> = Package::new("app", Layout::Directory, Tier::Std).with_files(
      paths
        .iter()
        .map(|path| SourceFile::new(path.as_str(), "type T { a: Int }")),
    );
    analyze_packages(&root, &[], &Limits::new(), &Options::new())
  }),
  ("a chain of parameter defaults", MANY, |n| {
    one(&format!(
      "type C<T0 = Int, {}> {{ v: Int }}",
      listed(n, |i| format!("T{} = T{i}", i + 1))
    ))
  }),
  // Two things together.
  (
    "type parameters, members, and a literal of them",
    MANY,
    |n| {
      one(&format!(
        "input P<{}> {{ {} }} input Q {{ p: P<{}> = {{ {} }} }}",
        listed(n, |i| format!("T{i}")),
        each(n, |i| format!("f{i}: T{i}")),
        listed(n, |_| String::from("Int")),
        each(n, |i| format!("f{i}: 1"))
      ))
    },
  ),
  ("directives on a `@oneOf`, and literals of it", MANY, |n| {
    one(&format!(
      "directive @tag repeatable on INPUT_OBJECT \
         input C {} @oneOf {{ a: Int  b: Int }} input Q {{ {} }}",
      each(n, |_| String::from("@tag")),
      each(n, |i| format!("f{i}: C = {{ a: 1 }}"))
    ))
  }),
  (
    "directives on a member, and literals that name it",
    MANY,
    |n| {
      one(&format!(
        "directive @tag repeatable on INPUT_FIELD_DEFINITION \
         input C {{ a: Int {} }} input Q {{ {} }}",
        each(n, |_| String::from("@tag")),
        each(n, |i| format!("f{i}: C = {{ a: 1 }}"))
      ))
    },
  ),
  ("members, and empty literals", MANY, |n| {
    one(&format!(
      "input S {{ {} }} input Q {{ v: [S!]! = [{}] }}",
      each(n, |i| format!("f{i}: Int")),
      listed(n, |_| String::from("{}"))
    ))
  }),
  ("a type's depth, and a literal's width", NESTED, |n| {
    one(&format!(
      "input Q {{ v: {} = [{}] }}",
      nested(n, "[", "Int", "]"),
      listed(n, |_| String::from("null"))
    ))
  }),
  ("scalars with facts, each used by one field", MANY, |n| {
    one_with_base(&format!(
      "{} input Q {{ {} }}",
      each(n, |i| format!(
        "scalar S{i} @extern(lang: \"rust\", type: \"crate::S{i}\") \
         @rust(copy: true, literal: \"crate::s\")"
      )),
      each(n, |i| format!("f{i}: S{i}! = 1"))
    ))
  }),
  ("generic definitions before a `Presence`", MANY, |n| {
    one_with_base(&format!(
      "{} input I{n}<T> {{ v: T @rust(presence: true) }} input Q {{ a: I0<Int> }}",
      each(n, |i| format!("input I{i}<T> {{ v: I{}<T> }}", i + 1))
    ))
  }),
  ("implementors of one interface", MANY, |n| {
    one(&format!(
      "interface N {{ id: ID! }} {}",
      each(n, |i| format!("type T{i} implements N {{ id: ID! }}"))
    ))
  }),
  ("what lists one marker", MANY, |n| {
    one(&format!(
      "interface M @marker {}",
      each(n, |i| format!("type T{i} implements M {{ a: Int }}"))
    ))
  }),
  ("interfaces of one object", MANY, |n| {
    one(&format!(
      "{} type T implements {} {{ {} }}",
      each(n, |i| format!("interface N{i} {{ f{i}: Int }}")),
      (0..n)
        .map(|i| format!("N{i}"))
        .collect::<Vec<_>>()
        .join(" & "),
      each(n, |i| format!("f{i}: Int"))
    ))
  }),
  (
    "fields of one interface, each found in one object",
    MANY,
    |n| {
      let fields = each(n, |i| format!("f{i}: Int"));
      one(&format!(
        "interface N {{ {fields} }} type T implements N {{ {fields} }}"
      ))
    },
  ),
  (
    "fields typed by an interface, and its implementors",
    MANY,
    |n| {
      one(&format!(
        "interface N {{ id: ID! }} {} type Q {{ {} }}",
        each(n, |i| format!("type T{i} implements N {{ id: ID!  n: N }}")),
        each(n, |i| format!("f{i}: N"))
      ))
    },
  ),
  ("members of one union", MANY, |n| {
    one(&format!(
      "{} union U = {}",
      each(n, |i| format!("type T{i} {{ a: Int }}")),
      (0..n)
        .map(|i| format!("T{i}"))
        .collect::<Vec<_>>()
        .join(" | ")
    ))
  }),
  ("unions of one object, each a field of its own", MANY, |n| {
    one(&format!(
      "type A {{ {} }} {}",
      each(n, |i| format!("f{i}: U{i}")),
      each(n, |i| format!("union U{i} = A"))
    ))
  }),
  ("bounds on one definition", MANY, |n| {
    one(&format!(
      "{} type W<T> where T: {} {{ v: T }}",
      each(n, |i| format!("interface M{i} @marker")),
      (0..n)
        .map(|i| format!("M{i}"))
        .collect::<Vec<_>>()
        .join(" & ")
    ))
  }),
  ("aliases, each of the one before", MANY, |n| {
    one(&format!(
      "type A0 = Int {} type Q {{ a: A{n} }}",
      each(n, |i| format!("type A{} = A{i}", i + 1))
    ))
  }),
  ("generic definitions in reverse order", MANY, |n| {
    one(&format!(
      "{} type A{n}<T> {{ x: T!  y: T }} type Q {{ a: A0<Int> }}",
      each(n, |i| format!("type A{i}<T> {{ x: A{}<T> }}", i + 1))
    ))
  }),
];

/// `generate` over `analysis`, and the steps it took.
fn generated(analysis: &Analysis) -> (Output, usize) {
  let options = CodegenOptions::new().with_waived([schema::MISSING_QUERY_ROOT_OPERATION_TYPE]);
  counted(|| generate(analysis, &options))
}

/// Runs `test` on the stack a build runs on.
fn on_a_builds_stack(test: fn()) {
  std::thread::Builder::new()
    .stack_size(crate::build::STACK)
    .spawn(test)
    .expect("the thread starts")
    .join()
    .expect("the test passes");
}

#[test]
fn twice_the_schema_takes_twice_the_steps() {
  on_a_builds_stack(|| {
    for (what, n, schema) in ROWS {
      let steps = |size: usize| {
        let (output, steps) = generated(&schema(size));
        assert!(
          output.file().is_some(),
          "{what}, {size}: {:#?}",
          output.diagnostics()
        );
        steps
      };
      let (small, large) = (steps(*n), steps(2 * n));
      assert!(small >= *n, "{what}: {small} steps at {n} count nothing");
      assert!(
        large * 10 <= small * 24,
        "{what}: {small} steps at {n}, and {large} at {}",
        2 * n
      );
    }
  });
}

#[test]
fn a_type_of_any_size_is_refused_in_few_steps() {
  on_a_builds_stack(|| {
    // Each asks for thousands of types: a position's defaulted parameters, three at each level, and
    // a literal whose type doubles at each level while every position stays small.
    let position = format!(
      "type F<T, A = T, B = T> {{ v: T }} type Q {{ v: {} }}",
      nested(8, "F<", "Int", ">")
    );
    let literal = format!(
      "input Pair<A, B> {{ a: A  b: B }} {} input P12<T> {{ n: Int  v: T }} \
       input Root {{ p: P1<Int> = {} }}",
      each(11, |i| format!(
        "input P{}<T> {{ n: Int  x: P{}<Pair<T, T>> }}",
        i + 1,
        i + 2
      )),
      nested(11, "{ x: ", "{ n: 1 }", " }")
    );
    for text in [position, literal] {
      let (output, steps) = generated(&one(&text));
      assert!(output.file().is_none(), "{text}");
      let errors: Vec<_> = output.diagnostics().iter().map(Diagnose::code).collect();
      assert_eq!(errors, [DiagnosticKind::Unsupported.code()], "{text}");
      assert!(steps < 16 * MAX_TYPES as usize, "{text}: {steps} steps");
    }
  });
}

/// Asserts that `steps` counts at most 2.4 times as many steps for twice [`MANY`].
fn at_most_twice(steps: impl Fn(usize) -> usize) {
  let (small, large) = (steps(MANY), steps(2 * MANY));
  assert!(small >= MANY, "{small} steps count nothing");
  assert!(large * 10 <= small * 24, "{small} steps, and {large}");
}

#[test]
fn a_chain_of_items_that_others_name_takes_steps_by_its_length() {
  at_most_twice(|n| {
    let analysis = one(&format!(
      "{} type A{n}<T> {{ x: T! }}",
      each(n, |i| format!("type A{i}<T> {{ x: A{}<T> }}", i + 1))
    ));
    let options = stating(&[("app", "::app_items")]);
    let (output, steps) = counted(|| generate(&analysis, &options));
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
    steps
  });
}

#[test]
fn a_plan_takes_steps_by_what_it_leaves_out() {
  at_most_twice(|n| {
    let analysis = one(&each(n, |i| {
      format!("type T{i} {{ a: Int  b: Int  c: Int  d: Int }}")
    }));
    let model = analysis.model();
    let mut plan = Plan::new(&analysis);
    for def in model.defs() {
      for member in model.def(def).fields().into_iter().skip(2) {
        plan.leave_out(member);
      }
    }
    let base = Base::new(stating(&[]));
    let (output, steps) = counted(|| run_with(&base, plan, &[], &analysis));
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
    steps
  });
}

#[test]
fn the_arguments_of_fields_take_steps_by_their_number() {
  let options = stating(&[]).with_arguments(Some(ArgumentOptions::new()));
  let schemas: [fn(usize) -> String; 3] = [
    |n| {
      format!(
        "type Q {{ {} }}",
        each(n, |i| format!("f{i}(a: Int = 1): Int"))
      )
    },
    |n| {
      format!(
        "type Q {{ f({}): Int }}",
        each(n, |i| format!("a{i}: Int = 1"))
      )
    },
    // Each field asks which parameters its argument names.
    |n| {
      format!(
        "type Q<T> {{ {} }}",
        each(n, |i| format!("f{i}(a: [Int!]): T"))
      )
    },
  ];
  for schema in schemas {
    at_most_twice(|n| {
      let analysis = one(&schema(n));
      let (output, steps) = counted(|| generate(&analysis, &options));
      assert!(output.file().is_some(), "{:#?}", output.diagnostics());
      steps
    });
  }
}

#[test]
fn a_plugin_takes_steps_by_the_fields_it_reads() {
  /// Reads each field of each object.
  struct Reads;
  impl Plugin for Reads {
    fn name(&self) -> &str {
      "reads"
    }
    fn items(&self, cx: &mut PluginCx<'_, '_>, def: Def<'_>) -> Items {
      if let Some(item) = cx.item(def.id()) {
        assert!(item.fields().all(|field| field.member().is_some()));
      }
      Items::new()
    }
  }
  at_most_twice(|n| {
    let analysis = one(&each(n, |i| {
      format!("type T{i} {{ a: Int  b: Int  c: Int  d: Int }}")
    }));
    let base = Base::new(stating(&[]));
    let (output, steps) = counted(|| run_with(&base, Plan::new(&analysis), &[&Reads], &analysis));
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
    steps
  });
}

#[test]
fn a_run_takes_steps_by_what_it_finds_in_another() {
  at_most_twice(|n| {
    let analysis = one(&each(n, |i| {
      format!("type T{i} {{ a: Int  b: Int  c: Int  d: T0 }}")
    }));
    let base = Base::new(stating(&[]));
    let mut plan = Plan::new(&analysis);
    plan.at(syn::parse_quote!(crate::rows));
    let first = record_with(&base, Run::new(&base).with_plan(plan), &analysis);
    let record = first.written().expect("a record");
    let mut plan = Plan::new(&analysis);
    for item in record.defs() {
      plan.find_in(item.id(), record);
    }
    let run = Run::new(&base).with_plan(plan);
    let (second, steps) = counted(|| record_with(&base, run, &analysis));
    assert!(
      second.output().file().is_some(),
      "{:#?}",
      second.output().diagnostics()
    );
    steps
  });
}

#[test]
fn a_run_takes_steps_by_the_implementors_it_finds() {
  at_most_twice(|n| {
    let analysis = one(&format!(
      "interface Node {{ id: ID! }} {} type Q {{ node: Node }}",
      each(n, |i| format!("type T{i} implements Node {{ id: ID! }}"))
    ));
    let base = Base::new(stating(&[]));
    let mut plan = Plan::new(&analysis);
    plan.at(syn::parse_quote!(crate::rows));
    let first = record_with(&base, Run::new(&base).with_plan(plan), &analysis);
    let record = first.written().expect("a record");
    let mut plan = Plan::new(&analysis);
    for item in record.defs() {
      if analysis.model().def(item.id()).name() != "Q" {
        plan.find_in(item.id(), record);
      }
    }
    let run = Run::new(&base).with_plan(plan);
    let (second, steps) = counted(|| record_with(&base, run, &analysis));
    assert!(
      second.output().file().is_some(),
      "{:#?}",
      second.output().diagnostics()
    );
    steps
  });
}

#[test]
fn a_wide_chain_does_not_double() {
  // Each object's default is a call, and never the fields of the next written out twice.
  at_most_twice(|n| {
    let analysis = one(&format!(
      "{} type C{n} {{ v: Int! }} type R {{ c: C0! = {{}} }}",
      each(n, |i| format!("type C{i} {{ a: C{0}!  b: C{0}! }}", i + 1))
    ));
    let options = stating(&[]).with_default_impls(true);
    let (output, steps) = counted(|| generate(&analysis, &options));
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
    steps
  });
}

#[test]
fn the_entries_of_one_object_over_one_interface_take_the_square_of_their_number() {
  // Each is compared with each before it, as rustc compares their impls.
  let steps = |n: usize| {
    let analysis = one(&format!(
      "interface H<T> {{ n: Int }} {} type P implements {} {{ n: Int }}",
      each(n, |i| format!("type A{i} {{ a: Int }}")),
      (0..n)
        .map(|i| format!("H<A{i}>"))
        .collect::<Vec<_>>()
        .join(" & ")
    ));
    let (output, steps) = generated(&analysis);
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
    steps
  };
  let (small, large) = (steps(MANY), steps(2 * MANY));
  assert!(large <= 5 * small, "{small} steps, and {large}");
}

#[test]
fn the_scalars_of_one_rust_type_under_one_marker_take_the_square_of_their_number() {
  // Each impl is compared with each before it for the same type, as rustc compares them.
  let steps = |n: usize| {
    let analysis = one(&format!(
      "interface Tag<X> @marker {} {}",
      each(n, |i| format!("type A{i} {{ a: Int }}")),
      each(n, |i| format!(
        "scalar S{i} implements Tag<A{i}> @extern(lang: \"rust\", type: \"crate::One\")"
      ))
    ));
    let (output, steps) = generated(&analysis);
    assert!(output.file().is_some(), "{:#?}", output.diagnostics());
    steps
  };
  let (small, large) = (steps(MANY), steps(2 * MANY));
  assert!(large <= 5 * small, "{small} steps, then {large}");
}
