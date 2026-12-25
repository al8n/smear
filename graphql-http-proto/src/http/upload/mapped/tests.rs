use graphql_proto::{
  coerce::{Input, InputKind},
  json::{DEFAULT_MAX_DEPTH, Tape, read},
};

use super::{Mapped, MappedInput};

fn tape(text: &str) -> Tape {
  read(text, DEFAULT_MAX_DEPTH).unwrap()
}

/// `value` in one line: an upload is `#` and its number.
fn shown(value: &MappedInput<'_>) -> String {
  match value.kind() {
    InputKind::Null => "null".to_owned(),
    InputKind::Bool => value.as_bool().unwrap().to_string(),
    InputKind::Number => value.as_number().unwrap().to_owned(),
    InputKind::String => format!("{:?}", value.as_str().unwrap()),
    InputKind::Opaque(opaque) => format!("#{opaque}"),
    InputKind::List => {
      let elements = value.elements().unwrap();
      let elements: Vec<String> = elements.map(|element| shown(&element)).collect();
      format!("[{}]", elements.join(","))
    }
    InputKind::Object => {
      let members = value.members().unwrap();
      let members: Vec<String> = members
        .map(|(name, member)| format!("{name}:{}", shown(&member)))
        .collect();
      format!("{{{}}}", members.join(","))
    }
    kind => panic!("no JSON is {kind:?}"),
  }
}

/// `text` with `paths` mapped in, or `None` when they do not resolve.
fn resolved(text: &str, paths: &[&str]) -> Option<String> {
  let tape = tape(text);
  let mapped = Mapped::resolve(tape.root(), paths)?;
  let view = mapped.view(tape.root());
  Some(shown(&view))
}

#[test]
fn a_mapped_null_reads_as_its_upload() {
  let shown = resolved(r#"{"f":null,"n":1}"#, &["variables.f"]);
  assert_eq!(shown.as_deref(), Some("{f:#0,n:1}"));
}

#[test]
fn positions_follow_the_document() {
  let paths = ["variables.a.1", "variables.b", "variables.a.0"];
  let shown = resolved(r#"{"b":null,"a":[null,null]}"#, &paths);
  assert_eq!(shown.as_deref(), Some("{b:#1,a:[#2,#0]}"));

  // Ten elements and more sort otherwise as text.
  let text = format!("{{\"a\":[{}]}}", ["null"; 12].join(","));
  let paths: Vec<String> = (0..12).map(|i| format!("variables.a.{i}")).collect();
  let paths: Vec<&str> = paths.iter().map(String::as_str).collect();
  let expected: Vec<String> = (0..12).map(|i| format!("#{i}")).collect();
  let expected = format!("{{a:[{}]}}", expected.join(","));
  assert_eq!(resolved(&text, &paths), Some(expected));
}

#[test]
fn an_unmapped_null_stays_null() {
  let shown = resolved(r#"{"a":null,"b":null}"#, &["variables.a"]);
  assert_eq!(shown.as_deref(), Some("{a:#0,b:null}"));
}

#[test]
fn a_container_beside_a_mapped_one_is_read_as_it_is() {
  let text = r#"{"a":[{"f":null,"s":"x"},{"f":null}],"b":{"t":true}}"#;
  let shown = resolved(text, &["variables.a.1.f"]);
  let expected = r#"{a:[{f:null,s:"x"},{f:#0}],b:{t:true}}"#;
  assert_eq!(shown.as_deref(), Some(expected));
}

#[test]
fn a_path_that_leads_nowhere_is_refused() {
  let rows = [
    (r#"{"f":null}"#, "f"),
    (r#"{"f":null}"#, "variables"),
    (r#"{"f":null}"#, "variables."),
    (r#"{"f":null}"#, "variables.x"),
    (r#"{"a":null}"#, "variables..a"),
    (r#"{"a":1}"#, "variables.a"),
    (r#"{"a":""}"#, "variables.a"),
    (r#"{"a":{}}"#, "variables.a"),
    (r#"{"a":null}"#, "variables.a.b"),
    (r#"{"a":null}"#, "0.variables.a"),
    (r#"{"a":[null,null]}"#, "variables.a.2"),
    (r#"{"a":[null,null]}"#, "variables.a.01"),
    (r#"{"a":[null,null]}"#, "variables.a.-1"),
    (r#"{"a":[null,null]}"#, "variables.a.+1"),
    (r#"{"a":[null,null]}"#, "variables.a.a"),
    (r#"{"a":[null,null]}"#, "variables.a."),
  ];
  for (text, path) in rows {
    assert_eq!(resolved(text, &[path]), None, "{path} in {text}");
  }
}

#[test]
fn a_place_named_twice_is_refused() {
  let text = r#"{"a":null}"#;
  assert_eq!(resolved(text, &["variables.a", "variables.a"]), None);
  assert_eq!(resolved(text, &["variables.a", "variables.a.b"]), None);
}

#[test]
fn sorted_by_segment() {
  let paths = ["variables.a.b", "variables.a-c"];
  let shown = resolved(r#"{"a":{"b":null},"a-c":null}"#, &paths);
  assert_eq!(shown.as_deref(), Some("{a:{b:#0},a-c:#1}"));
}

#[test]
fn the_walk_is_one_pass() {
  let members: Vec<String> = (0..100_000).map(|i| format!("\"k{i}\":null")).collect();
  let text = format!("{{\"m\":{{{}}}}}", members.join(","));
  let paths: Vec<String> = (0..4_000)
    .map(|i| format!("variables.m.k{}", i * 25))
    .collect();
  let paths: Vec<&str> = paths.iter().map(String::as_str).collect();
  let tape = tape(&text);
  let mapped = Mapped::resolve(tape.root(), &paths).unwrap();
  assert_eq!(mapped.stepped, 100_001);
}

#[test]
fn a_long_segment_is_not_read_for_each_member() {
  for size in [1_000, 2_000, 4_000] {
    // The only path names the last member, whose name is long, beside many that are short.
    let long = "x".repeat(3 * size);
    let members: Vec<String> = (0..size).map(|i| format!("\"k{i}\":0,")).collect();
    let text = format!("{{{}\"{long}\":null}}", members.concat());
    let path = format!("variables.{long}");
    let tape = tape(&text);
    let mapped = Mapped::resolve(tape.root(), &[&path]).unwrap();
    assert_eq!(mapped.stepped, size + 1);
    let form = text.len() + path.len();
    let looked_at = mapped.looked_at;
    assert!(
      looked_at <= 2 * form,
      "{looked_at} octets for a form of {form}"
    );
  }
}

#[test]
fn a_long_path_does_not_recurse() {
  let path = format!("variables{}", ".a".repeat(30_000));
  assert_eq!(resolved(r#"{"a":{"a":null}}"#, &[&path]), None);
}
