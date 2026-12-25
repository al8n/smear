//! The operation of a request: made ready, opened, answered with its one result, and ended. What a
//! WebSocket does another way is in [`crate::ws::protocol`].

use bytes_1::Bytes;
use graphql_proto::{
  RequestErrorResult,
  json::{write_request_error_result_with, write_response_with},
  session::{Flow, OpId, OpenRefusal, OperationKind, Output, SessionAction},
};

use crate::{
  Action, App, Connection, Denial, DropReason, EndReason, Event, Handler, LimitKind,
  RequestContext, StaleKind, WriteLeaf,
  binding::{OpenRefused, PrepareRefused, Transport},
  connection::waits::Bound,
  http::{
    credential::Cause,
    decode::NotWellFormed,
    encode::{Message, Written, message},
    exchange::{Running, Stage},
    negotiate::Media,
    status::{Answer, Body, Outcome, of_outcome},
    upload::Out,
  },
  request::Decoded,
  response_headers::withhold_cache_control,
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
  output: Offer,
  /// It is a result, and fields of it failed.
  has_errors: bool,
}

/// One output of an operation, whose result is in the scratch.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Offer {
  /// A result. More may follow.
  Next(Written),
  /// There are no more results. The operation has ended.
  Complete,
  /// The operation's source failed, with these errors. The operation has ended.
  Failed {
    written: Written,
    /// Whether the source had opened before it failed.
    opened: bool,
  },
}

/// How an operation that has not opened is dropped where one that runs ends as `why`.
pub(crate) const fn unopened(why: EndReason) -> DropReason {
  match why {
    EndReason::Revoked => DropReason::Revoked,
    EndReason::Expired => DropReason::Expired,
    EndReason::Complete
    | EndReason::Cancelled
    | EndReason::Closed
    | EndReason::Reset
    | EndReason::Failed => DropReason::Closed,
  }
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
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    let streams = matches!(exchange.asks.media(), Media::EventStream { .. });
    let transport = match (exchange.head.method() == "POST", streams) {
      (true, false) => Transport::PostJson,
      (false, false) => Transport::GetJson,
      (true, true) => Transport::PostSse,
      (false, true) => Transport::GetSse,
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
      Err(PrepareRefused::Parse(errors)) => self.refuse(Outcome::Unparsed, &errors, &source),
      Err(PrepareRefused::Validate(errors)) => self.refuse(Outcome::Invalid, &errors, &source),
      Err(PrepareRefused::NotReserved) => self.defect(),
    }
  }

  /// Whether an operation is ready to open.
  pub(crate) fn has_ready_operation(&self) -> bool {
    if let Some(socket) = self.phase.socket() {
      return socket.has_ready_operation();
    }
    matches!(
      self.phase.exchange(),
      Some(exchange) if matches!(exchange.stage, Stage::Ready { .. })
    )
  }

  /// Opens the operation that is ready, if there is one and there is room for its answer.
  pub(crate) fn open_ready(&mut self, handler: &mut impl Handler<A>) {
    if self.phase.socket().is_some() {
      self.open_subscribed(handler);
      return;
    }
    if !self.tx.under_high_water() || !self.has_ready_operation() {
      return;
    }
    let Some(exchange) = self.phase.exchange_mut() else {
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
    let opened = self.ops.open(now, prepared, handler, &mut self.events);
    // Every other answer comes after `Handler::begin`, which gives the application the uploads.
    let has_begun = !matches!(
      opened,
      Err(OpenRefused::Expired | OpenRefused::BySession(OpenRefusal::NotReserved))
    );
    if let (true, Some(form)) = (has_begun, exchange.form_mut()) {
      form.give_ids();
    }
    let refusal = match opened {
      Ok(kind) => {
        exchange.stage = Stage::Running {
          bound,
          run: Running { op, kind, source },
        };
        if let Some(form) = exchange.form_mut() {
          form.open(&mut Out {
            actions: &mut self.actions,
            events: &mut self.events,
            principal: None,
          });
        }
        if matches!(exchange.asks.media(), Media::EventStream { .. }) {
          self.open_stream();
        }
        return;
      }
      Err(OpenRefused::Expired) => {
        // The binding has released the reservation and reported the drop. So what is left is a
        // request that is read under a principal, and no operation.
        exchange.stage = Stage::Reading { bound };
        self.credential_ended(Cause::Expired);
        return;
      }
      Err(OpenRefused::BySession(refusal)) => {
        // The answer states the headers that `Handler::begin` added, which stand with the principal.
        exchange.stage = Stage::Reading { bound };
        refusal
      }
    };
    match refusal {
      OpenRefusal::Request(errors) => self.refuse(Outcome::NoOperation, &errors, &source),
      OpenRefusal::Variables(errors) => self.refuse(Outcome::BadVariables, &errors, &source),
      OpenRefusal::Cost(errors) => self.refuse(Outcome::Invalid, &errors, &source),
      OpenRefusal::KindNotAllowed(OperationKind::Mutation) => self.deliver(
        Outcome::MutationOverGet,
        &message("Cannot perform mutations over GET"),
        EndReason::Closed,
      ),
      OpenRefusal::KindNotAllowed(OperationKind::Subscription) => self.deliver(
        Outcome::NoOperation,
        &message("a subscription needs an event stream or a WebSocket"),
        EndReason::Closed,
      ),
      // A query is allowed everywhere, and the reservation was made for this operation.
      _ => self.defect(),
    }
  }

  /// Answers with the results that are ready, while there is room for one.
  pub(crate) fn take_outputs(&mut self) {
    while self.takes_outputs() {
      let Some(Offered {
        op,
        output,
        has_errors,
      }) = self.next_output()
      else {
        return;
      };
      // The session has ended an operation that has no more to offer. Its end is noted here, before
      // it is passed on.
      let why = match output {
        Offer::Next(_) => None,
        Offer::Complete => Some(EndReason::Complete),
        Offer::Failed { .. } => Some(EndReason::Failed),
      };
      if let Some(why) = why {
        self.notes.push(Note { op, why });
      }
      if self.outlives(op) {
        if why.is_some() {
          self.forget_outliving(op);
        }
        continue;
      }
      if self.phase.socket().is_some() {
        self.say_output(op, output);
        continue;
      }
      if self.is_streaming() {
        self.stream(output);
        continue;
      }
      match output {
        // One result ends the operation. Waiting for the session to say that it is complete would
        // hold the application's space for another turn.
        Offer::Next(written) => {
          self.deliver_written(written, Outcome::Result { has_errors }, EndReason::Complete);
        }
        // An operation that is ended at its one result has no other output.
        Offer::Complete | Offer::Failed { .. } => self.defect(),
      }
    }
  }

  /// Takes one output from the session, if one is ready, and writes its result into the scratch.
  fn next_output(&mut self) -> Option<Offered> {
    let phase = &self.phase;
    let outliving = self.outliving.as_ref();
    let mut offered = None;
    let scratch = &mut self.scratch;
    self.ops.poll_output(
      &mut |op, output: Output<'_, Bytes, A::Space, RequestContext<A>>| {
        let opened = phase.opened(op);
        let id = opened.and_then(|opened| opened.id);
        let has_errors = match &output {
          Output::Next(next) => next.response().errors().next().is_some(),
          _ => false,
        };
        let output = match output {
          // Nobody reads this one, so it is not written, and no limit is hit over it.
          Output::Next(_) if outliving.is_some_and(|outliving| outliving.has(op)) => {
            Offer::Next(Written::Whole)
          }
          Output::Next(next) => Offer::Next(scratch.fill_in(id.map(Message::Next), |out| {
            write_response_with(out, next.response(), next.source(), |value, json| {
              next.space().write_leaf(value, json)
            })
          })),
          Output::Failed(failed) => {
            // A source that had opened broke an operation. One that had not is a result like any
            // other.
            let told = |id| {
              if failed.source_opened() {
                Message::Error(id)
              } else {
                Message::Next(id)
              }
            };
            Offer::Failed {
              written: scratch.fill_in(id.map(told), |out| {
                // It is the query of a request that was decoded from UTF-8.
                let document = opened
                  .and_then(|opened| core::str::from_utf8(&opened.run.source).ok())
                  .unwrap_or_default();
                write_request_error_result_with(out, failed.errors(), document, |value, json| {
                  failed.space().write_leaf(value, json)
                })
              }),
              opened: failed.source_opened(),
            }
          }
          // The session has no output beside these three.
          _ => Offer::Complete,
        };
        offered = Some(Offered {
          op,
          output,
          has_errors,
        });
        Flow::Pause
      },
    );
    offered
  }

  /// Answers a refused request with the session's or the binding's errors, whose places point into
  /// `source`.
  fn refuse(&mut self, outcome: Outcome, errors: &RequestErrorResult<A::Value>, source: &Bytes) {
    // It is the query of a request that was decoded from UTF-8.
    let document = core::str::from_utf8(source).unwrap_or_default();
    // These errors are not the application's, so no value of its is among them.
    let written = self
      .scratch
      .fill(|out| write_request_error_result_with(out, errors, document, |_, json| json.null()));
    self.deliver_written(written, outcome, EndReason::Closed);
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
  ///
  /// This is the operation's own answer, so it states the headers that the operation added. An
  /// answer from anywhere else states none.
  pub(crate) fn deliver(&mut self, outcome: Outcome, octets: &[u8], why: EndReason) {
    let Some(exchange) = self.phase.exchange() else {
      return;
    };
    let cell = of_outcome(outcome, exchange.asks.media());
    let body = match cell.media {
      Some(Media::Json(media)) => Some(Body {
        media,
        octets,
        of_get: exchange.head.method() == "GET",
      }),
      Some(Media::EventStream { .. }) => {
        self.stream_errors(octets, why);
        return;
      }
      None => None,
    };
    let mut added = exchange.close_headers();
    let no_store = withhold_cache_control(&mut added, outcome.has_errors());
    let answer = Answer {
      status: cell.status,
      field: cell.field,
      added: &added,
      no_store,
      body,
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
  pub(crate) fn expects(&self, holds: bool) {
    if cfg!(feature = "assert-contracts") {
      assert!(
        holds,
        "the connection's record of an operation and the session's differ"
      );
    }
  }

  /// Leaves the stage of the exchange in flight. Its operation ends as `why`, its question is
  /// closed, what it downloads is released, its response takes no more headers, and its principal
  /// goes. No other place does any of that, and [`leave_sparing`](Self::leave_sparing) is the only
  /// other way out of a stage.
  ///
  /// A download reports here that its exchange is done, whether it ended or was cut, since its head
  /// went out long before.
  ///
  /// The uploads of a form end here too. Its side stays, and what it has not read of the body: the
  /// answer asks for that, and then [`drop_content`](Self::drop_content) ends it.
  pub(crate) fn leave(&mut self, why: EndReason) {
    self.end_uploads();
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    let id = exchange.id;
    let unopened = unopened(why);
    exchange.close_headers();
    match exchange.take_stage() {
      Stage::Ready { prepared, .. } => {
        let had_opened = self.end_op(prepared.op(), why, unopened);
        self.expects(!had_opened);
      }
      Stage::Running { run, .. } => {
        let had_opened = self.end_op(run.op, why, unopened);
        self.expects(had_opened);
      }
      Stage::Download { download, .. } => {
        let left = download.leave();
        if left.releases {
          self
            .actions
            .push_back(Action::CloseDownload { exchange: id });
        }
        if let Some(status) = left.status {
          self.events.push_back(Event::ExchangeDone {
            exchange: id,
            status: status.code(),
          });
        }
      }
      Stage::Upgrading { .. } | Stage::Asked { .. } | Stage::Reading { .. } | Stage::Answered => {}
    }
  }

  /// Leaves the stage of an exchange whose client is gone: a mutation that has begun outlives it,
  /// and anything else ends as `why`, as [`leave`](Self::leave) has it.
  pub(crate) fn leave_sparing(&mut self, why: EndReason) {
    let fresh = self.spare(why);
    let mutation = self.phase.exchange_mut().and_then(|exchange| {
      let op = exchange.mutation()?;
      // It would add to a response that nobody writes.
      exchange.close_headers();
      // The exchange's share of the principal goes with its stage.
      exchange.take_stage();
      Some((op, exchange.spared))
    });
    let Some((op, given)) = mutation else {
      self.leave(why);
      return;
    };
    // What came whole can still be read by the mutation, and what did not never will be.
    let files = self.take_files();
    // The time it was given stands, though its client is gone before that is over.
    self.outlive(std::vec![op], given.unwrap_or(fresh), files);
  }

  /// Gives the operation of the request in flight its time, if it has none yet. Only a revocation
  /// changes what it ends as, and nothing changes when.
  ///
  /// Having a time spares nothing. Whether the end of its credential does is
  /// [`credential_ended`](Self::credential_ended)'s to say.
  pub(crate) fn spare_exchange(&mut self, why: EndReason) {
    let fresh = self.spare(why);
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    if let Some(spared) = &mut exchange.spared {
      if why == EndReason::Revoked {
        spared.why = why;
      }
      return;
    }
    exchange.spared = Some(fresh);
    if fresh.until == Bound::AtOnce {
      self.end_request(why);
    }
  }

  /// Ends the request in flight, whose operation may not run on. A client whose principal was
  /// withdrawn is told so. Any other is told that nobody knows how far the operation got.
  pub(crate) fn end_request(&mut self, why: EndReason) {
    if self.is_streaming() {
      self.end_stream(why);
    } else if why == EndReason::Revoked {
      self.deny(&Denial::Forbidden, why, true);
    } else {
      self.deliver(Outcome::Unanswerable, &[], why);
    }
  }

  /// Ends `op`, whatever its state, and answers whether it had opened. It is reported as `unopened`
  /// if it had not, and as `why` if it had.
  ///
  /// The session says which. A cancel of an operation that has not opened would change nothing, and
  /// the operation would open when its turn came.
  pub(crate) fn end_op(&mut self, op: OpId, why: EndReason, unopened: DropReason) -> bool {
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
        SessionAction::SourceDemand(op) => self.demands.push_back(op),
        SessionAction::RoundOver(op) => self.actions.push_back(Action::RoundOver { op }),
        SessionAction::Ended(op) => {
          // The end of its round was taken from the session while it ran. It is for nobody now.
          self
            .actions
            .retain(|action| !matches!(action, Action::RoundOver { op: over } if *over == op));
          let reason = self.take_note(op);
          self.expects(reason.is_some());
          self.actions.push_back(Action::OpEnded {
            op,
            reason: reason.unwrap_or(EndReason::Failed),
          });
        }
        // The session asks for nothing beside these four.
        _ => self.expects(false),
      }
    }
    self.hand_on_demands();
  }

  /// Asks for the next event of each source that may give one: its operation still runs, and there
  /// is room for the event's result. So a client that reads slowly holds back the source it reads.
  fn hand_on_demands(&mut self) {
    let phase = &self.phase;
    self.demands.retain(|op| phase.opened(*op).is_some());
    while self.tx.under_high_water()
      && let Some(op) = self.demands.pop_front()
    {
      self.actions.push_back(Action::SourceDemand { op });
    }
  }

  /// Forgets that the source of `op` was to be asked for an event: it has given one unasked, or it
  /// has ended.
  pub(crate) fn withdraw_demand(&mut self, op: OpId) {
    self.demands.retain(|waiting| *waiting != op);
  }

  /// Raises an event for an answer to `op`, unless that operation runs.
  pub(crate) fn check_running(&mut self, op: OpId) {
    if self.phase.opened(op).is_none() && !self.outlives(op) {
      self.events.push_back(Event::Stale {
        what: StaleKind::Operation,
      });
    }
  }
}
