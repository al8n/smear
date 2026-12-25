//! How many descriptors a server has open while it stores files. The count is the process's, so
//! this has one test and a process of its own.

#![cfg(target_os = "linux")]

use std::{fs, time::Duration};

use smear_reactor::{Options, Server, shutdown};
use tokio::{
  io::AsyncWriteExt as _,
  net::{TcpListener, TcpStream},
  time::sleep,
};

/// What `office` calls the crate, whose own tests build it too.
use smear_reactor as reactor;

#[path = "../src/tests/office.rs"]
#[allow(dead_code, reason = "the crate's own tests use the rest")]
mod office;
#[path = "../src/tests/schema.rs"]
#[allow(dead_code, reason = "the crate's own tests use the rest")]
mod schema;

use office::Office;
use schema::{TestApp, schemas};

const FILES: usize = 64;

/// What the process has open, by where each descriptor leads.
fn open() -> Vec<String> {
  let entries = fs::read_dir("/proc/self/fd").unwrap();
  // The listing has a descriptor of its own, which is gone by the time it is asked for.
  let links = entries.filter_map(|entry| fs::read_link(entry.unwrap().path()).ok());
  links.map(|link| link.display().to_string()).collect()
}

#[tokio::test(flavor = "multi_thread")]
async fn a_spooled_part_holds_no_descriptor() {
  let place = std::env::temp_dir().join(format!("smear-reactor-fd-{}", std::process::id()));
  fs::create_dir(&place).unwrap();
  // Nobody reads a file, so each is stored once this time is over.
  let machine = reactor::graphql_http_proto::Options::new();
  let machine = machine.with_upload_wait_spool(Duration::from_millis(1));
  let options = Options::new()
    .with_machine(machine)
    .with_spool_dir(place.clone());
  let office = Office::default();
  let server = Server::<TestApp, Office>::new(options.resolve().unwrap(), schemas(), office);
  let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
  let address = listener.local_addr().unwrap();
  let (trigger, shutdown) = shutdown();
  let listener = agnostic_net::tokio::TcpListener::from(listener);
  let serves = tokio::spawn(server.serve(listener, shutdown));

  let nulls = vec!["null"; FILES].join(",");
  let operations = format!(
    r#"{{"query":"query ($f: [Upload!]!) {{ all(files: $f) }}","variables":{{"f":[{nulls}]}}}}"#
  );
  let paths = (0..FILES).map(|place| format!(r#""{place}":["variables.f.{place}"]"#));
  let map = format!("{{{}}}", paths.collect::<Vec<_>>().join(","));
  let part = |named: &str, content: &str| {
    format!("--b\r\nContent-Disposition: form-data; name=\"{named}\"\r\n\r\n{content}\r\n")
  };
  let mut body = part("operations", &operations) + &part("map", &map);
  for place in 0..FILES {
    body += &part(&place.to_string(), &"x".repeat(5_000));
  }
  // The form does not end, so every file is kept.
  let head = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: multipart/form-data; boundary=b\r\n\
     GraphQL-Require-Preflight: 1\r\nContent-Length: {}\r\n\r\n",
    body.len() + 1_000
  );

  let mut client = TcpStream::connect(address).await.unwrap();
  sleep(Duration::from_millis(100)).await;
  let before = open().len();
  client.write_all((head + &body).as_bytes()).await.unwrap();
  let is_spooled = || {
    let directories = fs::read_dir(&place).unwrap();
    let files = directories.map(|entry| fs::read_dir(entry.unwrap().path()).unwrap().count());
    files.sum::<usize>()
  };
  for _ in 0..400 {
    if is_spooled() == FILES {
      break;
    }
    sleep(Duration::from_millis(50)).await;
  }
  assert_eq!(is_spooled(), FILES);
  sleep(Duration::from_millis(500)).await;
  let after = open();
  assert!(after.len() <= before, "{after:?}, and {before} before");
  let in_spool = after.iter().filter(|path| path.contains("smear-spool-"));
  assert_eq!(in_spool.count(), 0, "{after:?}");

  drop(client);
  trigger.trigger(Duration::ZERO);
  serves.await.unwrap().unwrap();
  assert_eq!(fs::read_dir(&place).unwrap().count(), 0);
  fs::remove_dir(&place).unwrap();
}
