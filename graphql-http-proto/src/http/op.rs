//! The operation of a request: made ready, opened, answered with its one result, and ended.

use bytes_1::Bytes;
use graphql_proto::{
  RequestErrorResult,
  json::{write_request_error_result_with, write_response_with},
  session::{Flow, OpId, OpenRefusal, OperationKind, Output, SessionAction},
};

use crate::{
  Action, App, Connection, DropReason, EndReason, Event, Handler, LimitKind, RequestContext,
  StaleKind, WriteLeaf,
  binding::{OpenRefused, PrepareRefused, Transport},
  http::{
    credential::Cause,
    decode::NotWellFormed,
    encode::{Written, message},
    exchange::{Running, Stage},
    status::{Answer, Body, Outcome, of_outcome},
  },
  request::Decoded,
};

/// Why an operation that opened has ended, noted before the session says that it has.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Note {
  op: OpId,
  why: EndReason,
}

/// What the session offered, once it is written.
struct Offered {
  op: OpId,
  /// `None` for an output that carries no result.
  written: Option<Written>,
}

impl<A: App> Connection<A> {
  /// Makes the operation of `request` ready to open, or answers the request.
  ///
  /// The binding takes it as given that the operation, the principal, the request and the transport
  /// belong together. Here all four come from the one exchange in flight.
  pub(crate) fn prepare(&mut self, request: Result<Decoded, NotWellFormed>) {
    let request = match request {
      Ok(request) => request,
      Err(NotWellFormed(sentence)) => {
        self.deliver(
          Outcome::NotWellFormed,
          &message(sentence),
          EndReason::Closed,
        );
        return;
      }
    };
    let Some(exchange) = &mut self.http.exchange else {
      return;
    };
    let transport = if exchange.head.method() == "POST" {
      Transport::PostJson
    } else {
      Transport::GetJson
    };
    let source = request.query.clone();
    // HTTP runs one operation at a time, and the one before was ended with its exchange. So there
    // is room for this one, and nothing drops it before it is prepared.
    let Stage::Reading { bound } = exchange.take_stage() else {
      self.defect();
      return;
    };
    let Ok(op) = self.ops.reserve(None) else {
      self.defect();
      return;
    };
    let prepared = self.ops.prepare(
      op,
      &bound,
      request,
      transport,
      self.options.document_bytes_max().get(),
      &mut self.events,
    );
    match prepared {
      Ok(prepared) => {
        exchange.stage = Stage::Ready {
          bound,
          prepared,
          source,
        };
      }
      Err(PrepareRefused::Parse(errors) | PrepareRefused::Validate(errors)) => {
        self.refuse(&errors, &source);
      }
      Err(PrepareRefused::NotReserved) => self.defect(),
    }
  }

  /// Whether an operation is ready to open.
  pub(crate) fn has_ready_operation(&self) -> bool {
    matches!(
      &self.http.exchange,
      Some(exchange) if matches!(exchange.stage, Stage::Ready { .. })
    )
  }

  /// Opens the operation that is ready, if there is one and there is room for its answer.
  pub(crate) fn open_ready(&mut self, handler: &mut impl Handler<A>) {
    if !self.tx.under_high_water() || !self.has_ready_operation() {
      return;
    }
    let Some(exchange) = &mut self.http.exchange else {
      return;
    };
    let Stage::Ready {
      bound,
      prepared,
      source,
    } = exchange.take_stage()
    else {
      return;
    };
    let op = prepared.op();
    let now = self.clock.now();
    let refusal = match self.ops.open(now, prepared, handler, &mut self.events) {
      Ok(kind) => {
        exchange.stage = Stage::Running {
          bound,
          run: Running { op, kind, source },
        };
        return;
      }
      Err(OpenRefused::Expired) => {
        // The binding has released the reservation and reported the drop. So what is left is a
        // request that is read under a principal, and no operation.
        exchange.stage = Stage::Reading { bound };
        self.credential_ended(Cause::Expired);
        return;
      }
      Err(OpenRefused::BySession(refusal)) => refusal,
    };
    match refusal {
      OpenRefusal::Request(errors) | OpenRefusal::Variables(errors) | OpenRefusal::Cost(errors) => {
        self.refuse(&errors, &source);
      }
      OpenRefusal::KindNotAllowed(OperationKind::Mutation) => self.deliver(
        Outcome::MutationOverGet,
        &message("Cannot perform mutations over GET"),
        EndReason::Closed,
      ),
      OpenRefusal::KindNotAllowed(OperationKind::Subscription) => self.deliver(
        Outcome::Refused,
        &message("a subscription needs an event stream or a WebSocket"),
        EndReason::Closed,
      ),
      // A query is allowed everywhere, and the reservation was made for this operation.
      _ => self.defect(),
    }
  }

  /// Answers with the results that are ready, while there is room for one.
  pub(crate) fn take_outputs(&mut self) {
    while self.is_reading() && self.tx.under_high_water() {
      let mut offered = None;
      let scratch = &mut self.scratch;
      self.ops.poll_output(
        &mut |op, output: Output<'_, Bytes, A::Space, RequestContext<A>>| {
          let written = match output {
            Output::Next(next) => Some(scratch.fill(|out| {
              write_response_with(out, next.response(), next.source(), |value, json| {
                next.space().write_leaf(value, json)
              })
            })),
            _ => None,
          };
          offered = Some(Offered { op, written });
          Flow::Pause
        },
      );
      match offered {
        None => return,
        // One result ends the operation. Waiting for the session to say that it is complete would
        // hold the application's space for another turn.
        Some(Offered {
          written: Some(written),
          ..
        }) => self.deliver_written(written, Outcome::Result, EndReason::Complete),
        // An operation that is ended at its one result has no other output. Offering one has ended
        // it.
        Some(Offered { op, written: None }) => {
          self.notes.push(Note {
            op,
            why: EndReason::Failed,
          });
          self.defect();
        }
      }
    }
  }

  /// Answers a refused request with the session's or the binding's errors, whose places point into
  /// `source`.
  fn refuse(&mut self, errors: &RequestErrorResult<A::Value>, source: &Bytes) {
    // It is the query of a request that was decoded from UTF-8.
    let document = core::str::from_utf8(source).unwrap_or_default();
    // These errors are not the application's, so no value of its is among them.
    let written = self
      .scratch
      .fill(|out| write_request_error_result_with(out, errors, document, |_, json| json.null()));
    self.deliver_written(written, Outcome::Refused, EndReason::Closed);
  }

  /// Answers with what [`Scratch`](crate::http::encode::Scratch) holds, where it holds a whole
  /// result. `why` is how the operation of a whole result ends.
  fn deliver_written(&mut self, written: Written, outcome: Outcome, why: EndReason) {
    let octets = self.scratch.take();
    match written {
      Written::Whole => self.deliver(outcome, &octets, why),
      Written::TooLarge => {
        self.events.push_back(Event::LimitHit {
          limit: LimitKind::ResponseBytes,
        });
        self.deliver(Outcome::Unanswerable, &[], EndReason::Failed);
      }
      Written::Unwritable => self.deliver(Outcome::Unanswerable, &[], EndReason::Failed),
    }
    self.scratch.put_back(octets);
  }

  /// Answers the request in flight with `outcome`, whose body is `octets` if it has one. An
  /// operation the request still has ends as `why`.
  pub(crate) fn deliver(&mut self, outcome: Outcome, octets: &[u8], why: EndReason) {
    let Some(exchange) = &self.http.exchange else {
      return;
    };
    let cell = of_outcome(outcome, exchange.media);
    let answer = Answer {
      status: cell.status,
      field: cell.field,
      body: cell.media.map(|media| Body { media, octets }),
      close: false,
    };
    self.answer(&answer, why);
  }

  /// Answers a request that this crate has failed, and panics under `assert-contracts`.
  fn defect(&mut self) {
    self.expects(false);
    self.deliver(Outcome::Unanswerable, &[], EndReason::Failed);
  }

  /// Panics under `assert-contracts` unless `holds`, which only a defect of this crate makes false.
  fn expects(&self, holds: bool) {
    if cfg!(feature = "assert-contracts") {
      assert!(
        holds,
        "the connection's record of an operation and the session's differ"
      );
    }
  }

  /// Leaves the stage of the exchange in flight, and is the only way out of one. Its operation ends
  /// as `why`, its question is closed, and its principal goes.
  pub(crate) fn leave(&mut self, why: EndReason) {
    let Some(exchange) = &mut self.http.exchange else {
      return;
    };
    let unopened = match why {
      EndReason::Revoked => DropReason::Revoked,
      EndReason::Expired => DropReason::Expired,
      EndReason::Complete
      | EndReason::Cancelled
      | EndReason::Closed
      | EndReason::Reset
      | EndReason::Failed => DropReason::Closed,
    };
    match exchange.take_stage() {
      Stage::Ready { prepared, .. } => {
        let had_opened = self.end_op(prepared.op(), why, unopened);
        self.expects(!had_opened);
      }
      Stage::Running { run, .. } => {
        let had_opened = self.end_op(run.op, why, unopened);
        self.expects(had_opened);
      }
      Stage::Asked { .. } | Stage::Reading { .. } | Stage::Answered => {}
    }
  }

  /// Ends `op`, whatever its state, and answers whether it had opened. It is reported as `unopened`
  /// if it had not, and as `why` if it had.
  ///
  /// The session says which. A cancel of an operation that has not opened would change nothing, and
  /// the operation would open when its turn came.
  fn end_op(&mut self, op: OpId, why: EndReason, unopened: DropReason) -> bool {
    if self.ops.drop_unopened(op, unopened, &mut self.events) {
      return false;
    }
    // The session queues the end inside `cancel`, so its reason is noted first.
    self.notes.push(Note { op, why });
    if !self.ops.cancel(op) {
      // It had ended already, and its end was queued then.
      let _ = self.take_note(op);
    }
    true
  }

  /// Takes back why `op` ended, if that was noted.
  fn take_note(&mut self, op: OpId) -> Option<EndReason> {
    let index = self.notes.iter().position(|note| note.op == op)?;
    Some(self.notes.swap_remove(index).why)
  }

  /// Passes on what the session asks for. Called in every settle, so nothing it asks for waits for
  /// the next poll.
  pub(crate) fn forward(&mut self) {
    while let Some(action) = self.ops.poll_action() {
      match action {
        SessionAction::Abandon(token) => self.actions.push_back(Action::Abandon { token }),
        SessionAction::Ended(op) => {
          let reason = self.take_note(op);
          self.expects(reason.is_some());
          self.actions.push_back(Action::OpEnded {
            op,
            reason: reason.unwrap_or(EndReason::Failed),
          });
        }
        // No subscription opens, so no source is asked for an event.
        _ => self.expects(false),
      }
    }
  }

  /// Raises an event for an answer to `op`, unless that operation runs.
  pub(crate) fn check_running(&mut self, op: OpId) {
    let running = self
      .http
      .exchange
      .as_ref()
      .and_then(|exchange| exchange.running());
    if running != Some(op) {
      self.events.push_back(Event::Stale {
        what: StaleKind::Operation,
      });
    }
  }
}
