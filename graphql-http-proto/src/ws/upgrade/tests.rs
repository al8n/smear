use ::fulmar::proto::{
  h1::{TransitionRefused, TunnelWithRefused},
  websocket::handshake::h1::ServerHandshakeError,
};

use super::status_of;
use crate::http::status::Status;

#[test]
fn three_refusals_are_the_requests_own_fault() {
  for refused in [
    TransitionRefused::NO_UPGRADE_OFFERED,
    TransitionRefused::NOT_OPEN,
    TransitionRefused::READ_CLOSED,
  ] {
    let status = status_of(&TunnelWithRefused::Transition(refused));
    assert_eq!(status, Status::BAD_REQUEST, "{refused}");
  }
  for refused in [
    TransitionRefused::NO_EXCHANGE,
    TransitionRefused::REQUEST_INCOMPLETE,
    TransitionRefused::ANSWER_BEGUN,
    TransitionRefused::SWITCHED,
    TransitionRefused::TAIL_UNRESOLVED,
    TransitionRefused::PENDING_CR,
    TransitionRefused::EVENT_UNDRAINED,
    TransitionRefused::EXCHANGE_IN_FLIGHT,
    TransitionRefused::RECV_NOT_IDLE,
    TransitionRefused::SEND_NOT_IDLE,
  ] {
    let status = status_of(&TunnelWithRefused::Transition(refused));
    assert_eq!(status, Status::INTERNAL_SERVER_ERROR, "{refused}");
  }
  let step = TunnelWithRefused::Step(ServerHandshakeError::HeadMismatch);
  assert_eq!(status_of(&step), Status::INTERNAL_SERVER_ERROR);
}
