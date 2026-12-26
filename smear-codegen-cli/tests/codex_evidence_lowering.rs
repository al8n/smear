//! Evidence test for the `smear-codegen-cli` finding (`#2`).

use std::{
  fs,
  path::{Path, PathBuf},
};

use smear_codegen_cli::{Command, MANIFEST, run};

/// Isolated scratch directory under `CARGO_TARGET_TMPDIR`.
struct Scratch(PathBuf);

impl Scratch {
  fn new(name: &str) -> Self {
    let path = Path::new(env!("CARGO_TARGET_TMPDIR")).join(name);
    let _ = fs::remove_dir_all(&path);
    fs::create_dir_all(&path).expect("create scratch dir");
    Self(path)
  }

  fn path(&self, rel: &str) -> PathBuf {
    self.0.join(rel)
  }

  fn write_bytes(&self, rel: &str, bytes: &[u8]) {
    let path = self.path(rel);
    fs::create_dir_all(path.parent().expect("parent dir")).expect("create parent dir");
    fs::write(path, bytes).expect("write file");
  }

  fn read(&self, rel: &str) -> String {
    fs::read_to_string(self.path(rel)).unwrap_or_else(|err| panic!("read {rel}: {err}"))
  }
}

/// Finding `#2` (high): when reading package `b` fails due to an invalid UTF-8 file, `generate`
/// must not overwrite `b/source.graphql` while publishing package `a`.
#[test]
fn lowering_02_high_failed_package_read_overwrites_other_package_source() {
  let scratch = Scratch::new("evidence-lowering-02");
  let manifest = "\
[[package]]
name = \"a\"
dir = \"a\"
layout = \"flat\"
tier = \"std\"

[[package]]
name = \"b\"
dir = \"b\"
layout = \"flat\"
tier = \"std\"

[[graphql]]
root = \"a\"
file = \"b/source.graphql\"

[[graphql]]
root = \"b\"
file = \"b-output.graphql\"
";
  let original_b_source = "type Original { keep: Int }\n";
  scratch.write_bytes(MANIFEST, manifest.as_bytes());
  scratch.write_bytes("a/schema.graphqlx", b"type Query { ok: Int }\n");
  scratch.write_bytes("b/source.graphql", original_b_source.as_bytes());
  scratch.write_bytes("b/bad.graphqlx", &[0xff, 0xfe, 0xfd]);

  let (mut out, mut err) = (Vec::new(), Vec::new());
  let code = run(
    Command::Generate,
    &scratch.path(MANIFEST),
    &mut out,
    &mut err,
  );
  let after = scratch.read("b/source.graphql");
  let preserved = after == original_b_source;

  eprintln!(
    "EVIDENCE lowering#2: exit_code={code} b_source_preserved={preserved} b_source_after={after:?}"
  );
  assert!(
    preserved,
    "generate (exit {code}) overwrote b/source.graphql with {after:?} despite failed directory read on package b"
  );
}
