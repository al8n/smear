//! What judging the occurrences of type aliases costs, counted in the verdicts a rule is asked for.

use std::{format, string::String, vec::Vec};

use super::Derived;
use crate::graphqlx::{
  AliasTypeExpr, Layout, Limits, Options, Package, SourceFile, Tier, TyId, TypeExprKind, analyze,
};

/// How many types the wide aliased type of each program holds, and how many uses are added to it.
const WIDTH: usize = 40;

/// `count` items, separated by commas.
fn listed(count: usize, item: impl Fn(usize) -> String) -> String {
  (0..count).map(item).collect::<Vec<String>>().join(", ")
}

/// How many verdicts one walk asks for, refusing nothing, when it judges each occurrence of a type
/// alias `text` writes, in id order.
fn verdicts(text: &str) -> usize {
  let root: Package<&str> = Package::new("app", Layout::Flat, Tier::Std)
    .with_files([SourceFile::new("schema.graphqlx", text)]);
  let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
  assert!(analysis.is_ok(), "{:#?}", analysis.diagnostics());
  let model = analysis.model();
  let mut derived: Derived<()> = Derived::default();
  let mut asked: usize = 0;
  for id in model.type_exprs() {
    let occurrence = model.type_expr(id);
    let TypeExprKind::Alias(AliasTypeExpr { def, args }) = occurrence.kind() else {
      continue;
    };
    let refused = derived.alias_verdict(model, def, occurrence.ty(), args, |_: TyId| {
      asked += 1;
      None
    });
    assert!(refused.is_none());
  }
  asked
}

/// Uses of one alias that write more and more of its arguments, each what its default would give,
/// expand to one type, which is judged once: forty counts of arguments ask for no verdict that one
/// does not.
#[test]
fn another_count_of_arguments_asks_for_nothing_again() {
  let program = |uses: usize| -> String {
    let mut text = String::from("type Query { ok: i32");
    for written in 1..=uses {
      let arguments = listed(written, |_: usize| String::from("i32"));
      text.push_str(&format!(" f{written}: A<{arguments}>"));
    }
    text.push_str(" }\n");
    for index in 0..WIDTH {
      text.push_str(&format!("scalar W{index}<V>\n"));
    }
    text.push_str(&format!(
      "scalar Pack<{}>\ntype Huge<T> = Pack<{}>\ntype A<T, {}> = Huge<T>\n",
      listed(WIDTH, |index: usize| format!("P{index}")),
      listed(WIDTH, |index: usize| format!("W{index}<T>")),
      listed(WIDTH, |index: usize| format!("D{index} = i32"))
    ));
    text
  };
  let one = verdicts(&program(1));
  assert!(one > WIDTH, "every type the expansion holds is judged");
  assert_eq!(verdicts(&program(WIDTH)), one);
}

/// Uses that share a wide part of their expansion, and differ in one argument beside it, judge the
/// shared part once: each further use asks for the one verdict of the type it alone makes.
#[test]
fn another_argument_asks_for_what_it_alone_makes() {
  let program = |uses: usize| -> String {
    let mut text = String::from("type Query { ok: i32");
    for index in 0..uses {
      text.push_str(&format!(" f{index}: A<i32, Y{index}>"));
    }
    text.push_str(" }\nscalar Pair<L, R>\n");
    for index in 0..uses {
      text.push_str(&format!("scalar Y{index}\n"));
    }
    for index in 0..WIDTH {
      text.push_str(&format!("scalar S{index}\n"));
    }
    text.push_str(&format!(
      "scalar Bag<V, {}>\ntype Wide<T> = Bag<T, {}>\ntype A<T, U> = Pair<Wide<T>, U>\n",
      listed(WIDTH, |index: usize| format!("P{index}")),
      listed(WIDTH, |index: usize| format!("S{index}"))
    ));
    text
  };
  assert_eq!(verdicts(&program(WIDTH + 1)), verdicts(&program(1)) + WIDTH);
}
