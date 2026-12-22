use core::num::NonZeroU64;

use super::{Standing, keeps};
use crate::http::exchange::Content;

fn counted(octets: u64) -> Content {
  Content::Counted(NonZeroU64::new(octets).unwrap())
}

/// A request whose content of 100 octets is still to come, all of it within every limit.
fn standing() -> Standing {
  Standing {
    open: true,
    persists: true,
    ended: false,
    content: counted(100),
    received: false,
    awaits_continue: false,
    delivered: 0,
    limit: 100,
    discard_max: 100,
  }
}

#[test]
fn the_first_row_that_answers_wins() {
  let rows = [
    (
      "a close began",
      Standing {
        open: false,
        content: Content::None,
        ..standing()
      },
      false,
    ),
    (
      "HTTP/1.0, or the answer asks to close",
      Standing {
        persists: false,
        content: Content::None,
        ..standing()
      },
      false,
    ),
    (
      "the client's side has ended and nothing is buffered",
      Standing {
        ended: true,
        content: Content::None,
        ..standing()
      },
      false,
    ),
    (
      "no content",
      Standing {
        content: Content::None,
        awaits_continue: true,
        ..standing()
      },
      true,
    ),
    (
      "all received",
      Standing {
        content: Content::Chunked,
        received: true,
        awaits_continue: true,
        ..standing()
      },
      true,
    ),
    (
      "a 100 (Continue) is owed",
      Standing {
        awaits_continue: true,
        ..standing()
      },
      false,
    ),
    (
      "chunked",
      Standing {
        content: Content::Chunked,
        ..standing()
      },
      false,
    ),
    ("counted, within both limits", standing(), true),
    (
      "over the limit in force",
      Standing {
        limit: 99,
        ..standing()
      },
      false,
    ),
    (
      "too much left to drop",
      Standing {
        discard_max: 99,
        ..standing()
      },
      false,
    ),
    (
      "little enough left to drop",
      Standing {
        delivered: 1,
        discard_max: 99,
        ..standing()
      },
      true,
    ),
  ];
  for (row, standing, expected) in rows {
    assert_eq!(keeps(&standing), expected, "{row}");
  }
}
