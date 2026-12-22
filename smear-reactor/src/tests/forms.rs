//! Requests with files, and a place for what is spooled of them.

use core::sync::atomic::{AtomicU32, Ordering};
use std::{
  fs,
  path::{Path, PathBuf},
  sync::Arc,
};

use bytes_1::Bytes;
use graphql_http_proto::{
  Action, Authorized, Connection, Handler, Now, Options, RequestContext, UploadTable,
};
use graphql_proto::{
  Owned, SourceField,
  session::{FieldCx, Resolution, Resolve},
};

use super::schema::{Field, Member, TestApp, TestSpace, TestValue, schemas};

/// A POST of a form: `operations`, `map`, and a file for each of `files`, which is named by its
/// place in them.
pub(crate) fn form(operations: &str, map: &str, files: &[&[u8]]) -> Vec<u8> {
  let mut body = part("name=\"operations\"", operations.as_bytes());
  body.extend(part("name=\"map\"", map.as_bytes()));
  for (place, octets) in files.iter().enumerate() {
    let named = format!("name=\"{place}\"; filename=\"{place}.txt\"");
    body.extend(part(&named, octets));
  }
  body.extend_from_slice(b"--b--\r\n");
  let mut request = head(body.len()).into_bytes();
  request.extend(body);
  request
}

fn head(length: usize) -> String {
  format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: multipart/form-data; boundary=b\r\n\
     GraphQL-Require-Preflight: 1\r\nContent-Length: {length}\r\n\r\n"
  )
}

fn part(named: &str, octets: &[u8]) -> Vec<u8> {
  let mut part = format!("--b\r\nContent-Disposition: form-data; {named}\r\n\r\n").into_bytes();
  part.extend_from_slice(octets);
  part.extend_from_slice(b"\r\n");
  part
}

/// `len` octets that differ from their neighbours, and from those of another `seed`.
pub(crate) fn octets(seed: usize, len: usize) -> Vec<u8> {
  let some = (0..len).map(|at| u8::try_from((at * 7 + seed * 31 + at / 251) % 251).unwrap());
  some.collect()
}

/// Notes which uploads it is given.
#[derive(Default)]
struct Takes(Option<UploadTable>);

type Cx<'c> = FieldCx<'c, Bytes, TestSpace, RequestContext<TestApp>>;

impl Resolve<'static, Bytes, TestSpace, RequestContext<TestApp>, Owned<Bytes>> for Takes {
  fn field(&mut self, _: &mut Cx<'_>, _: &Field<'_>) -> Resolution<TestValue> {
    Resolution::Pending
  }

  fn source(
    &mut self,
    _: &mut Cx<'_>,
    _: &SourceField<'_, 'static, Bytes, TestValue, Owned<Bytes>>,
  ) -> Resolution<()> {
    Resolution::Pending
  }
}

impl Handler<TestApp> for Takes {
  fn begin(&mut self, cx: &RequestContext<TestApp>) -> (TestSpace, TestValue) {
    self.0 = Some(cx.uploads().clone());
    (TestSpace::default(), TestValue::Null)
  }
}

/// The uploads of a request with `count` files, each for one path. A machine alone makes ids.
pub(crate) fn uploads(count: usize) -> UploadTable {
  let nulls = vec!["null"; count].join(",");
  let operations = format!(
    r#"{{"query":"query ($f: [Upload!]!) {{ all(files: $f) }}","variables":{{"f":[{nulls}]}}}}"#
  );
  let paths = (0..count).map(|place| format!(r#""{place}":["variables.f.{place}"]"#));
  let map = format!("{{{}}}", paths.collect::<Vec<_>>().join(","));
  let files = vec![&b"x"[..]; count];
  let request = form(&operations, &map, &files);
  let mut unread = &request[..];

  let now = Now {
    mono: graphql_http_proto::Instant::default(),
    unix: 1_700_000_000,
  };
  let mut machine: Connection<TestApp> = Connection::new(Arc::new(Options::new()), schemas(), now);
  let mut takes = Takes::default();
  for _ in 0..10 {
    if !unread.is_empty()
      && let Some(buffer) = machine.read_buffer()
    {
      let octets = buffer.len().min(unread.len());
      buffer[..octets].copy_from_slice(&unread[..octets]);
      unread = &unread[octets..];
      machine.handle_read(now, octets);
    }
    while let Some(action) = machine.poll_action() {
      if let Action::Authenticate { ticket, .. } = action {
        let answer = Ok(Authorized {
          principal: Member::named("member"),
          expires: None,
        });
        machine.handle_authenticated(now, ticket, answer);
      }
    }
    machine.poll_resolve(now, &mut takes, 1);
  }
  let table = takes.0.expect("the operation begins");
  assert_eq!(table.len(), count);
  table
}

/// A directory of a row's own, which goes with it.
pub(crate) struct Place(PathBuf);

impl Place {
  pub(crate) fn new() -> Self {
    static NEXT: AtomicU32 = AtomicU32::new(0);
    let next = NEXT.fetch_add(1, Ordering::Relaxed);
    let name = format!("smear-reactor-test-{}-{next}", std::process::id());
    let path = std::env::temp_dir().join(name);
    fs::create_dir(&path).unwrap();
    Self(path)
  }

  pub(crate) fn path(&self) -> &Path {
    &self.0
  }

  /// What is in it now: the directory of a server.
  pub(crate) fn directories(&self) -> Vec<PathBuf> {
    entries(&self.0)
  }

  /// The files that are spooled now.
  pub(crate) fn files(&self) -> Vec<PathBuf> {
    let directories = self.directories();
    directories.iter().flat_map(|path| entries(path)).collect()
  }
}

fn entries(path: &Path) -> Vec<PathBuf> {
  let entries = fs::read_dir(path).unwrap();
  entries.map(|entry| entry.unwrap().path()).collect()
}

impl Drop for Place {
  fn drop(&mut self) {
    let _ = fs::remove_dir_all(&self.0);
  }
}
