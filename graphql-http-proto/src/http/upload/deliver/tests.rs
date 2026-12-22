use core::num::{NonZeroU32, NonZeroU64};
use std::collections::VecDeque;

use ::fulmar::proto::h1::Item;

use super::{File, Files, Found, Next, Reading, Spool};
use crate::{
  Action, ExchangeId, Options, PartId, UploadId, app::tests::MockApp, fulmar::respond::H1,
  http::upload::Out,
};

fn exchange() -> ExchangeId {
  let mut h1 = H1::new();
  let mut items = h1.handle(b"GET / HTTP/1.1\r\nHost: x\r\n\r\n");
  let Some(Item::Head { exchange, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  exchange
}

/// Files with one path each, which the application knows of.
fn files(count: u16, options: &Options) -> Files {
  let exchange = exchange();
  let file = |index: u16| {
    let part = PartId::new(exchange, index);
    File::new("k", part, vec![UploadId::new(part, 0)])
  };
  let mut files = Files::new(exchange, (0..count).map(file).collect(), options);
  files.give_ids();
  files
}

/// What the files asked of the driver while `script` ran.
fn asked(script: impl FnOnce(&mut Out<'_, MockApp>)) -> Vec<Action<MockApp>> {
  let (mut actions, mut events) = (VecDeque::new(), VecDeque::new());
  script(&mut Out {
    actions: &mut actions,
    events: &mut events,
    principal: None,
  });
  actions.into()
}

/// The conditions that a file's next octets go by.
#[derive(Clone, Copy, Debug)]
struct Case {
  is_over: bool,
  is_spooled: bool,
  has_credit: bool,
  is_later_asked_for: bool,
  has_waited: bool,
  has_room: bool,
}

#[test]
fn the_first_row_that_matches_wins() {
  let options = Options::new();
  let most = u64::from(options.spool_inflight_max().get());
  for bits in 0..64_u8 {
    let has = |bit: u8| bits & (1 << bit) != 0;
    let case = Case {
      is_over: has(0),
      is_spooled: has(1),
      has_credit: has(2),
      is_later_asked_for: has(3),
      has_waited: has(4),
      has_room: has(5),
    };
    let mut files = files(2, &options);
    files.files[0].came = true;
    files.files[0].uploads[0].reading = if case.is_over {
      Reading::Released
    } else {
      Reading::Open {
        credit: if case.has_credit { 5 } else { 0 },
      }
    };
    if case.is_spooled {
      files.files[0].spool = Spool::Kept {
        from: 0,
        given: 0,
        written: 0,
      };
    }
    if case.is_later_asked_for {
      files.files[1].uploads[0].reading = Reading::Open { credit: 1 };
    }
    files.unwritten = if case.has_room { most - 7 } else { most };
    let spooled = NonZeroU64::new(7)
      .filter(|_| case.has_room)
      .map_or(Next::Full, Next::Spool);
    let rows = [
      (case.is_over, Next::Discard),
      (case.is_spooled, spooled),
      (case.has_credit, Next::Live(NonZeroU64::new(5).unwrap())),
      (case.is_later_asked_for, spooled),
      (case.has_waited, spooled),
      (true, Next::Wait),
    ];
    let expected = rows.iter().find(|(holds, _)| *holds).unwrap().1;
    assert_eq!(files.next(0, case.has_waited), expected, "{case:?}");
  }
}

#[test]
fn a_file_with_two_paths_is_spooled_until_nobody_reads_it() {
  let mut files = files(1, &Options::new());
  let part = files.files[0].part;
  let ids = vec![UploadId::new(part, 0), UploadId::new(part, 1)];
  files.files[0] = File::new("k", part, ids);
  let demand = NonZeroU32::new(9).unwrap();
  files.demand(UploadId::new(part, 0), demand, demand);
  assert!(matches!(files.next(0, false), Next::Spool(_)));
  asked(|out| {
    files.release(UploadId::new(part, 0), out);
    files.release(UploadId::new(part, 1), out);
  });
  assert_eq!(files.next(0, false), Next::Discard);
}

/// Two files, of which the first was read to its end into a spool that nothing was reported of, and
/// took all the room there is.
fn full() -> (Files, PartId) {
  let options = Options::new();
  let mut files = files(2, &options);
  let most = u64::from(options.spool_inflight_max().get());
  assert_eq!(most, 1_048_576);
  for file in &mut files.files {
    file.came = true;
  }
  files.files[0].whole = true;
  files.files[0].spool = Spool::Kept {
    from: 0,
    given: most,
    written: 0,
  };
  files.files[1].spool = Spool::Kept {
    from: 0,
    given: 0,
    written: 0,
  };
  files.unwritten = most;
  let part = files.files[0].part;
  (files, part)
}

#[test]
fn room_is_shared_by_all_parts() {
  let (mut files, part) = full();
  assert_eq!(files.next(1, false), Next::Full);
  let actions = asked(|out| {
    assert_eq!(files.written(part, 4_096, out), Found::It);
  });
  assert!(actions.is_empty());
  let room = NonZeroU64::new(4_096).unwrap();
  assert_eq!(files.next(1, false), Next::Spool(room));
}

#[test]
fn a_discard_gives_its_room_back() {
  let (mut files, part) = full();
  let actions = asked(|out| {
    files.release(UploadId::new(part, 0), out);
  });
  assert!(matches!(actions[..], [Action::SpoolDiscard { .. }]));
  let room = NonZeroU64::new(1_048_576).unwrap();
  assert_eq!(files.next(1, false), Next::Spool(room));
  asked(|out| assert_eq!(files.written(part, 1, out), Found::Gone));
}

#[test]
fn more_than_was_given_was_never_written() {
  let (mut files, part) = full();
  asked(|out| {
    assert_eq!(files.written(part, 1_048_577, out), Found::Nothing);
    let other = PartId::new(files.exchange(), 2);
    assert_eq!(files.written(other, 1, out), Found::Nothing);
  });
}
