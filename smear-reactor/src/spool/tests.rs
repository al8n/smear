use std::{io, net::Ipv4Addr, path::PathBuf, sync::Arc};

use bytes_1::Bytes;
use futures_channel::mpsc;
use graphql_http_proto::{PartId, SpoolError};

use super::{NAMES, Spool, SpoolFile, SpoolOptions, Spools, make, queue::work};
use crate::{
  Options,
  admission::{Admission, Admitted, Permit},
  tests::forms::{Place, uploads},
};

/// A spool in `place` that may have `total` octets, and as many for one share.
pub(crate) fn spool(place: &Place, total: u64) -> Arc<Spool> {
  // Nobody takes what readers let go of, so that is dropped where it is.
  spool_and_released(place, total).0
}

/// The same, and what its readers let go of.
pub(crate) fn spool_and_released(
  place: &Place,
  total: u64,
) -> (Arc<Spool>, mpsc::UnboundedReceiver<Arc<SpoolFile>>) {
  let options = SpoolOptions {
    total,
    share: total,
    parent: place.path().to_owned(),
  };
  let (running, _) = mpsc::channel(0);
  let (released, files) = mpsc::unbounded();
  let spool = Spool::create(&options, released, running).unwrap();
  (Arc::new(spool), files)
}

/// A place under limits of its own.
pub(crate) fn permit() -> Arc<Permit> {
  let options = Options::new().resolve().unwrap();
  let admission = Arc::new(Admission::new(&options));
  match admission.admit(Ipv4Addr::LOCALHOST.into()) {
    Admitted::Serve(permit) => Arc::new(permit),
    Admitted::Refuse(_) | Admitted::Close => panic!("it is the first"),
  }
}

/// The parts of a request with `count` files.
pub(crate) fn parts(count: usize) -> Vec<PartId> {
  let table = uploads(count);
  let count = u32::try_from(count).unwrap();
  (0..count)
    .map(|opaque| table.get(opaque).unwrap().part())
    .collect()
}

#[test]
fn a_name_that_exists() {
  let place = Place::new();
  let names = ["a", "a", "b"].map(|name| place.path().join(name));
  let mut names = names.into_iter();
  let mut next = || names.next().unwrap();
  assert_eq!(make(&mut next).unwrap(), place.path().join("a"));
  assert_eq!(make(&mut next).unwrap(), place.path().join("b"));

  let mut tried = 0;
  let refused = make(|| -> PathBuf {
    tried += 1;
    place.path().join("a")
  });
  assert_eq!(refused.unwrap_err().kind(), io::ErrorKind::AlreadyExists);
  assert_eq!(tried, NAMES);
}

#[test]
fn two_connections_one_share() {
  let place = Place::new();
  let spool = spool(&place, 10);
  let mut told = Vec::new();
  let [part, other] = parts(2)[..] else {
    panic!("two were asked for");
  };
  let mut connections =
    [0, 1].map(|number| Spools::new(Some(Arc::clone(&spool)), permit(), number));
  for spools in &mut connections {
    spools.open(part, b"share");
    told.push(spools.write(part, 0, Bytes::from_static(b"sixsix")));
  }
  assert_eq!(told, [Ok(()), Err(SpoolError::Full)]);
  // It is told once, and nothing of the part is written.
  let [first, second] = &mut connections;
  assert_eq!(second.write(part, 6, Bytes::from_static(b"!")), Ok(()));
  assert!(second.job().is_none());
  assert_eq!(spool.ledger().taken(), (6, 1));

  let queue = first.job().unwrap();
  work(&queue, |_, outcome| assert_eq!(outcome, Ok(6)));
  assert_eq!(place.files().len(), 1);
  first.discard(part);
  assert!(first.file(part).is_none());
  work(&first.job().unwrap(), |_, _| panic!("nothing is written"));
  assert_eq!(spool.ledger().taken(), (0, 0));
  assert!(place.files().is_empty());
  second.open(other, b"share");
  assert_eq!(
    second.write(other, 0, Bytes::from_static(b"sixsix")),
    Ok(())
  );
}

#[test]
fn the_directory_goes_with_the_last_file() {
  let place = Place::new();
  let spool = spool(&place, 10);
  assert_eq!(place.directories(), [spool.directory().to_owned()]);
  let part = parts(1)[0];
  let mut spools = Spools::new(Some(Arc::clone(&spool)), permit(), 0);
  spools.open(part, b"share");
  spools.write(part, 0, Bytes::from_static(b"six")).unwrap();
  work(&spools.job().unwrap(), |_, _| {});
  let file = spools.file(part).unwrap();
  drop((spool, spools));
  let mut read = [0; 3];
  file.read(0, &mut read).unwrap();
  assert_eq!(&read, b"six");
  drop(file);
  assert!(place.directories().is_empty());
}
