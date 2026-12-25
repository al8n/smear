use core::{fmt::Debug, hash::Hash};

use ::fulmar::proto::h1::{Connection, General, Item, Server};

use super::{DropReason, Event, LimitKind, StaleKind};
use crate::ExchangeId;

fn assert_value_traits<T: Copy + Clone + PartialEq + Eq + Hash + Debug + Send + Sync>() {}

fn sample_exchange() -> ExchangeId {
  let mut connection = Connection::<Server, General>::new();
  let mut items = connection.handle(b"GET / HTTP/1.1\r\nHost: h\r\n\r\n");
  let Some(Item::Head { exchange, .. }) = items.next().unwrap() else {
    panic!("expected request head");
  };
  exchange
}

#[test]
fn event_and_sub_enums_carry_expected_variants_and_traits() {
  assert_value_traits::<Event>();
  assert_value_traits::<LimitKind>();
  assert_value_traits::<StaleKind>();
  assert_value_traits::<DropReason>();

  let exchange = sample_exchange();
  let events = [
    Event::ExchangeDone {
      exchange,
      status: 200,
    },
    Event::WsClosed { code: 4403 },
    Event::LimitHit {
      limit: LimitKind::RequestBody,
    },
    Event::LimitHit {
      limit: LimitKind::ChunkFraming,
    },
    Event::LimitHit {
      limit: LimitKind::ResponseBytes,
    },
    Event::LimitHit {
      limit: LimitKind::Operations,
    },
    Event::LimitHit {
      limit: LimitKind::RequestRate,
    },
    Event::LimitHit {
      limit: LimitKind::ResponseRate,
    },
    Event::Stale {
      what: StaleKind::Ticket,
    },
    Event::Stale {
      what: StaleKind::Operation,
    },
    Event::Stale {
      what: StaleKind::Download,
    },
    Event::DownloadRefused {
      exchange,
      why: "its ETag is no entity-tag",
    },
    Event::OpDropped {
      reason: DropReason::Closed,
    },
    Event::OpDropped {
      reason: DropReason::Completed,
    },
    Event::OpDropped {
      reason: DropReason::Draining,
    },
    Event::Stale {
      what: StaleKind::Contract,
    },
    Event::ClockWentBackwards,
    Event::ClockUnreasonable,
    Event::OpDropped {
      reason: DropReason::Revoked,
    },
    Event::OpDropped {
      reason: DropReason::Expired,
    },
    Event::OpDropped {
      reason: DropReason::Refused,
    },
    Event::Revoked {
      reason: "token_revoked",
    },
  ];

  for (idx, event) in events.iter().enumerate() {
    let copied = *event;
    assert_eq!(copied, *event);
    assert!(!format!("{event:?}").is_empty());
    for (other_idx, other) in events.iter().enumerate() {
      if idx != other_idx {
        assert_ne!(event, other);
      }
    }
  }
}
