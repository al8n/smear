//! What finding each union's facts costs, counted in its steps, and what the facts answer.

use std::{format, string::String, vec::Vec};

use super::{Build, Sides, UnionFacts};
use crate::graphqlx::{
  Analysis, DefId, Layout, Limits, Model, Namespace, Options, Package, SourceFile, Tier, analyze,
};

/// An object, an input object and a map, which the programs here hold.
const TYPES: &str = "type Obj {\n  x: Int\n}\ninput In {\n  n: Int\n}\nscalar M<K, V> @map\n";

/// An analysis of `text`, the root package's one file, whatever it refuses.
fn analyzed(text: &str) -> Analysis {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  analyze(&root, &[], &Limits::new(), &Options::new())
}

/// The definition `name` of the root package.
fn def(model: &Model, name: &str) -> DefId {
  model
    .lookup(Namespace::Type, format!("^::app::{name}"))
    .unwrap_or_else(|| panic!("`{name}` is not declared"))
}

/// How many steps finding the facts of `text`'s unions takes: the facts the analysis kept, found
/// again over the finished model.
fn ticks(text: &str) -> u64 {
  let analysis = analyzed(text);
  let build = Build::run(analysis.model(), analysis.sources());
  assert_eq!(&build.facts, analysis.model().unions());
  assert!(build.ticks.taken > 0);
  build.ticks.taken
}

/// Whether twice the program takes no more than twice the steps, a tenth allowed.
fn linear(program: impl Fn(usize) -> String) {
  let (small, large) = (ticks(&program(256)), ticks(&program(512)));
  assert!(
    large * 10 <= small * 22,
    "{small} steps for 256, and {large} for 512"
  );
}

/// A chain of unions, each of which relays its parameter through the next, declared last first, so
/// that each slot is found through one read later, takes steps in proportion to its length.
#[test]
fn a_chain_of_relays_is_read_once() {
  linear(|count: usize| -> String {
    let mut text = String::new();
    for index in (1..count).rev() {
      text.push_str(&format!(
        "union R{index}<T> = R{}<T> | N{index}\n",
        index - 1
      ));
    }
    text.push_str("union R0<T> = T | N0\n");
    for index in 0..count {
      text.push_str(&format!("scalar N{index}\n"));
    }
    text
  });
}

/// A closed type many unions share as a member is read once, and not once for each of them: as many
/// unions as it has nodes take steps in proportion to the two together.
#[test]
fn a_type_many_unions_share_is_read_once() {
  linear(|count: usize| -> String {
    let leaves = count / 2;
    let mut text = String::from("scalar M<K, V> @map\n");
    let mut level: Vec<String> = Vec::new();
    for index in 0..leaves {
      text.push_str(&format!("scalar L{index}\n"));
      level.push(format!("L{index}"));
    }
    // A map of the two halves, down to the leaves: twice as many nodes as leaves, and shallow.
    while level.len() > 1 {
      level = level
        .chunks(2)
        .map(|pair: &[String]| format!("M<{}>", pair.join(", ")))
        .collect();
    }
    text.push_str(&format!("type Shared = {}\n", level.concat()));
    for index in 0..count {
      text.push_str(&format!("union U{index} = Shared\n"));
    }
    text
  });
}

/// A parameter stands through the unions it is relayed by and through no list, and is held through
/// lists and collections as well.
#[test]
fn a_parameter_stands_or_is_held() {
  let text = format!(
    "{TYPES}union Relay<T> = T\nunion Through<T, U> = Relay<T> | M<Relay<U>, i32>\n\
     union Boxed<T> = [T]\nunion Drops<T> = Obj\n"
  );
  let analysis = analyzed(&text);
  let model = analysis.model();
  let facts = model.unions();
  let slot = |name: &str, index: u32| -> (bool, bool) {
    let union = def(model, name);
    (facts.stands(union, index), facts.holds(union, index))
  };
  assert_eq!(slot("Relay", 0), (true, true));
  assert_eq!(slot("Through", 0), (true, true));
  assert_eq!(slot("Through", 1), (false, true));
  assert_eq!(slot("Boxed", 0), (false, true));
  assert_eq!(slot("Drops", 0), (false, false));
  // No parameter, and no union.
  assert_eq!(slot("Relay", 1), (false, false));
  assert_eq!(slot("Obj", 0), (false, false));
}

/// A group of unions is told by its least one, and closed once, by the member that comes back to
/// it soonest; a union that only holds itself, or only leads to a cycle, is on none.
#[test]
fn a_cycle_is_closed_by_one_member_of_its_group() {
  let analysis = analyzed(
    "union A = i32 | B | C\nunion B = i64 | D\nunion C = u8 | A\nunion D = A\n\
     union Relay<T> = T\nunion Loop = Relay<Loop>\n\
     union Json = [Json] | i32\nunion Into = A | bool\n",
  );
  let model = analysis.model();
  let facts = model.unions();
  let member = |name: &str, index: usize| model.def(def(model, name)).union_members()[index];
  let a = def(model, "A");
  for name in ["A", "B", "C", "D"] {
    assert_eq!(facts.cycle(def(model, name)), Some(a), "{name}");
  }
  // `C` is one union from `A`, and `D` two: the cycle leaves `A` by `C`.
  let closing = facts.closes(def(model, "C")).expect("`C` closes the group");
  assert_eq!(closing.member, member("C", 1));
  assert_eq!(closing.leaves, Some(member("A", 2)));
  for name in ["A", "B", "D"] {
    assert_eq!(facts.closes(def(model, name)), None, "{name}");
  }
  let own = def(model, "Loop");
  assert_eq!(facts.cycle(own), Some(own));
  let closing = facts.closes(own).expect("`Loop` closes itself");
  assert_eq!((closing.member, closing.leaves), (member("Loop", 0), None));
  for name in ["Relay", "Json", "Into"] {
    assert_eq!(facts.cycle(def(model, name)), None, "{name}");
  }
}

/// What a union refuses whatever its arguments counts every type it holds; what a member of it
/// refuses as written counts closed types alone, and none a type that names a parameter holds.
#[test]
fn a_union_refuses_what_its_members_do() {
  let text = format!(
    "{TYPES}union Out = Obj | i32\nunion Lists = [[In]]\nunion Open<T> = M<T, Obj> | In\n\
     union Pair<A, B> = A | B\nunion Given<T> = Pair<Pair<T, Obj>, i32>\n\
     union Wrap<A, B> = M<A, B>\nunion Wrapped<T> = Wrap<T, Obj>\nunion Loop = Loop | Obj\n"
  );
  let analysis = analyzed(&text);
  let model = analysis.model();
  let facts: &UnionFacts = model.unions();
  let none = Sides::default();
  let output = Sides {
    no_input: true,
    no_output: false,
  };
  let input = Sides {
    no_input: false,
    no_output: true,
  };
  let both = Sides {
    no_input: true,
    no_output: true,
  };
  for (name, refuses) in [
    ("Out", output),
    ("Lists", input),
    ("Open", both),
    ("Pair", none),
    ("Given", output),
    ("Wrap", none),
    ("Wrapped", output),
    ("Loop", none),
    ("Obj", none),
  ] {
    let union = def(model, name);
    assert_eq!(facts.refuses(union), refuses, "{name}");
  }
  let open = def(model, "Open");
  assert_eq!(facts.member_sides(open, 0), none);
  assert_eq!(facts.member_sides(open, 1), input);
  assert_eq!(facts.member_sides(open, 2), none);
  assert_eq!(facts.member_sides(def(model, "Given"), 0), output);
  assert_eq!(facts.member_sides(def(model, "Wrapped"), 0), none);
}

/// A member another package adds counts for nothing.
#[test]
fn a_member_another_package_adds_counts_for_nothing() {
  let library: Package<&str> = Package::new("lib", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("lib.graphqlx", "union U = i32\n")]);
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_dependencies(["lib"])
    .with_files([SourceFile::new(
      "schema.graphqlx",
      "type Obj {\n  x: Int\n}\nextend union ^::lib::U = Obj | ^::lib::U\n",
    )]);
  let analysis = analyze(&root, &[library], &Limits::new(), &Options::new());
  let model = analysis.model();
  let union = model
    .lookup(Namespace::Type, "^::lib::U")
    .expect("`lib` declares `U`");
  assert_eq!(model.def(union).union_members().len(), 3);
  let facts = model.unions();
  assert_eq!(facts.members(union).len(), 1);
  assert_eq!(facts.cycle(union), None);
  assert_eq!(facts.refuses(union), Sides::default());
}
