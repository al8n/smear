use graphql_http_proto::TransportState::{
  Abort, CloseAfterFlush, Closed, Draining, Lingering, Open,
};

use super::{Side, Step, step};

#[test]
fn each_level_has_its_step() {
  // Behind each level: nothing is drained, all is, and all is and the half is closed.
  let rows = [
    (Open, [Step::Go; 3]),
    (Draining, [Step::Go; 3]),
    (Lingering, [Step::Go, Step::HalfClose, Step::Go]),
    (CloseAfterFlush, [Step::Go, Step::Close, Step::Drop]),
    (Closed, [Step::CloseNow; 3]),
    (Abort, [Step::Reset; 3]),
  ];
  let sides = [(false, false), (true, false), (true, true)];
  for (level, steps) in rows {
    for ((is_drained, is_closed), expected) in sides.into_iter().zip(steps) {
      let side = Side {
        is_drained,
        is_closed,
      };
      assert_eq!(step(level, side), expected, "{level:?}, {side:?}");
    }
  }
}
