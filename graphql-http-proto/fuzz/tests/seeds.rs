//! Every committed seed runs through its target, and together they reach what the targets are for.
//!
//! A seed of a script target is the bytes that `arbitrary` reads its steps out of, so it means
//! what it did only while the order of the variants and of the fields stays. This is where a change
//! of either shows.

use std::{fs, path::PathBuf};

use arbitrary::{Arbitrary, Unstructured};
use graphql_http_proto_fuzz::{
  Reach, bytes,
  script::{self, Script},
};

/// The seeds of `target`, each with the name of its row.
fn seeds(target: &str) -> Vec<(String, Vec<u8>)> {
  let directory = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
    .join("seeds")
    .join(target);
  let mut seeds: Vec<(String, Vec<u8>)> = fs::read_dir(directory)
    .unwrap()
    .map(|entry| {
      let entry = entry.unwrap();
      let name = entry.file_name().into_string().unwrap();
      (name, fs::read(entry.path()).unwrap())
    })
    .collect();
  seeds.sort();
  assert!(!seeds.is_empty(), "{target} has no seed");
  seeds
}

/// What each seed of a script target reached.
fn scripts(target: &str, run: fn(Script) -> Reach) -> Vec<(String, Reach)> {
  seeds(target)
    .into_iter()
    .map(|(name, data)| {
      eprintln!("{target}: {name}");
      let script = Script::arbitrary_take_rest(Unstructured::new(&data)).unwrap();
      (name, run(script))
    })
    .collect()
}

fn of<'r>(reached: &'r [(String, Reach)], name: &str) -> &'r Reach {
  let found = reached.iter().find(|(seed, _)| seed == name);
  &found.unwrap_or_else(|| panic!("no seed {name}")).1
}

/// The rows' driver checks a connection only under this feature.
#[test]
fn the_connection_is_checked_after_every_call() {
  assert!(cfg!(feature = "assert-contracts"));
  assert!(graphql_http_proto::__features::ASSERT_CONTRACTS);
}

#[test]
fn every_seed_of_http_bytes_is_answered() {
  for (name, data) in seeds("http_bytes") {
    eprintln!("http_bytes: {name}");
    assert!(bytes::http(&data).answered, "{name} was not answered");
  }
}

#[test]
fn the_seeds_of_multipart_bytes_reach_a_mutation_and_a_replay() {
  let reached: Vec<Reach> = seeds("multipart_bytes")
    .into_iter()
    .map(|(name, data)| {
      eprintln!("multipart_bytes: {name}");
      bytes::multipart(&data)
    })
    .collect();
  let answered = reached.iter().filter(|reach| reach.answered).count();
  assert!(
    answered * 5 >= reached.len() * 4,
    "{answered} were answered"
  );
  assert!(reached.iter().any(|reach| reach.mutation));
  assert!(reached.iter().any(|reach| reach.replay));
}

#[test]
fn the_seeds_of_http_script_reach_their_states() {
  let reached = scripts("http_script", script::http);
  assert!(of(&reached, "a_begun_mutation_outlives_a_reset").mutation);
  assert!(of(&reached, "a_subscription_streams").subscription);
  assert!(of(&reached, "two_paths_spool_from_the_start").replay);
  assert!(of(&reached, "the_pieces").splice);
}

#[test]
fn the_seeds_of_ws_script_reach_their_states() {
  let reached = scripts("ws_script", script::ws);
  assert!(of(&reached, "each_end_of_a_socket_spares_it").mutation);
  assert!(of(&reached, "a_subscription").subscription);
  assert!(of(&reached, "a_socket_is_acknowledged").answered);
}
