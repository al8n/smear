//! A form in its connection: where it is begun, moved and ended, and what its readers report.

use core::{mem, num::NonZeroU32};
use std::{boxed::Box, sync::Arc, vec::Vec};

use super::{
  Finished, FormSide, Out, Step,
  deliver::{Files, Found},
};
use crate::{
  App, Connection, Event, ExchangeId, PartId, SpoolError, StaleKind, UploadError, UploadId,
  connection::{input::InputError, outlive::Outliving, phase::Phase, waits::Bound},
  http::{
    decode::{self, NotWellFormed},
    exchange::BodySide,
  },
};

impl<A: App> Connection<A> {
  /// Reads the content of the request in flight as a form, which its `Content-Type` describes.
  pub(in crate::http) fn read_form(&mut self) {
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    let kept = self.form_scratch.take();
    let scratch = kept.unwrap_or_else(|| self.protos.form_scratch());
    let content_type = exchange.head.header("Content-Type").unwrap_or_default();
    match self.protos.form(content_type, scratch) {
      Ok(parser) => {
        let form = FormSide::new(parser, &self.options);
        exchange.body = BodySide::Form(Box::new(form));
      }
      Err(_) => self.prepare(Err(NotWellFormed(
        "the request's `Content-Type` has no boundary that can be read",
      ))),
    }
  }

  /// Reads one event out of the octets that are the form's already. `None` when it has none, and
  /// h1-proto is to be asked for more.
  pub(in crate::http) fn read_tail(&mut self) -> Option<Result<Step, InputError>> {
    let (form, principal) = self.phase.exchange_mut()?.form_and_principal()?;
    if form.tail() == 0 {
      return None;
    }
    let mut out = Out {
      actions: &mut self.actions,
      events: &mut self.events,
      principal,
    };
    Some(form.read(&mut self.input, &mut out))
  }

  /// The body of a form was read to its end.
  pub(in crate::http) fn form_ended(&mut self) {
    let Some((form, principal)) = self
      .phase
      .exchange_mut()
      .and_then(|exchange| exchange.form_and_principal())
    else {
      return;
    };
    let Finished { step, scratch } = form.finish(&mut Out {
      actions: &mut self.actions,
      events: &mut self.events,
      principal,
    });
    if scratch.is_some() {
      self.form_scratch = scratch;
    }
    self.form_read(step);
  }

  /// Does what was read of a form asks for.
  pub(in crate::http) fn form_read(&mut self, step: Step) {
    match step {
      Step::Read => {}
      Step::Request { operations, map } => self.form_whole(operations, &map),
      Step::Refused(sentence) => self.prepare(Err(sentence)),
    }
  }

  /// Makes the operation of a form ready, whose first two parts are read.
  fn form_whole(&mut self, operations: Vec<u8>, map: &[u8]) {
    let depth = self.json_depth();
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    let head = Arc::clone(&exchange.head);
    let most = self.options.max_uploads();
    let id = exchange.id;
    let request = decode::form(operations, map, head, id, most, depth);
    let request = request.map(|(request, files)| {
      if let Some(form) = exchange.form_mut() {
        form.expect(Files::new(id, files, &self.options));
      }
      request
    });
    self.prepare(request);
  }

  /// Drops what is left of the content of the request in flight. h1-proto's items for it are read
  /// from here on only to find what stands behind it.
  ///
  /// Every response that is over comes through here, since a form has octets in the input that
  /// nobody else may take. Whether the connection stays is asked before this: those octets are
  /// still to come.
  ///
  /// Answers whether the exchange is still there. It is not where its form's octets were missing,
  /// over which the connection is cut.
  pub(in crate::http) fn drop_content(&mut self) -> bool {
    let Some(exchange) = self.phase.exchange_mut() else {
      return false;
    };
    let BodySide::Form(form) = mem::replace(&mut exchange.body, BodySide::Dropped) else {
      return true;
    };
    match form.end(&mut self.input) {
      Ok(scratch) => {
        if scratch.is_some() {
          self.form_scratch = scratch;
        }
        true
      }
      Err(_) => self.sound(false),
    }
  }

  /// Starts or ends the wait for the readers of the file that comes next.
  pub(in crate::http) fn mind_readers(&mut self) {
    if let Some(form) = self
      .phase
      .exchange_mut()
      .and_then(|exchange| exchange.form_mut())
    {
      let length = self.options.upload_wait_spool();
      let now = self.clock.mono();
      form.mind_readers(|| Bound::after(length, now));
    }
  }

  /// The readers of the file that comes next had their time to ask for it.
  pub(crate) fn end_wait(&mut self) {
    if let Some(form) = self
      .phase
      .exchange_mut()
      .and_then(|exchange| exchange.form_mut())
    {
      form.end_wait();
    }
  }

  /// Reads no more of the form in flight. Its files that are not whole end as `why`.
  pub(in crate::http) fn cut_form(&mut self, why: UploadError) {
    if let Some(form) = self
      .phase
      .exchange_mut()
      .and_then(|exchange| exchange.form_mut())
    {
      form.cut(
        why,
        &mut Out {
          actions: &mut self.actions,
          events: &mut self.events,
          principal: None,
        },
      );
    }
  }

  /// Ends the uploads of a request that is left, whose operation ends with it.
  pub(in crate::http) fn end_uploads(&mut self) {
    if let Some(files) = self
      .phase
      .exchange_mut()
      .and_then(|exchange| exchange.form_mut()?.files_mut())
    {
      files.end(&mut Out {
        actions: &mut self.actions,
        events: &mut self.events,
        principal: None,
      });
    }
  }

  /// Takes the files of the form in flight, for its mutation that outlives the request. Those that
  /// did not come whole end.
  pub(in crate::http) fn take_files(&mut self) -> Option<Files> {
    self.cut_form(UploadError::Truncated);
    self.phase.exchange_mut()?.form_mut()?.take_files()
  }

  /// Ends `files`, whose operation has ended or is about to be.
  pub(crate) fn end_files(&mut self, files: Option<Files>) {
    if let Some(mut files) = files {
      files.end(&mut Out {
        actions: &mut self.actions,
        events: &mut self.events,
        principal: None,
      });
    }
  }

  /// Takes a report about a file of the form that came in `exchange`, which `report` is about.
  /// `None` where that form is over.
  fn reported(
    &mut self,
    exchange: ExchangeId,
    report: impl FnOnce(&mut Files, &mut Out<'_, A>) -> Found,
  ) -> Option<Found> {
    let files = files_mut(&mut self.phase, &mut self.outliving, exchange)?;
    let mut out = Out {
      actions: &mut self.actions,
      events: &mut self.events,
      principal: None,
    };
    Some(report(files, &mut out))
  }

  /// Answers a report by what it `found`: one about something that is over is `stale`, and one
  /// about nothing that ever was is a mistake of the driver's.
  fn answer_report(&mut self, found: Option<Found>, stale: StaleKind) {
    match found {
      Some(Found::It) => {}
      Some(Found::Nothing) => {
        self.taken(false);
      }
      Some(Found::Gone) | None => self.events.push_back(Event::Stale { what: stale }),
    }
  }

  /// A reader asks for `credit` more octets of `upload`.
  pub(crate) fn upload_demanded(&mut self, upload: UploadId, credit: NonZeroU32) {
    let most = self.options.upload_credit_max();
    let found = self.reported(upload.part().exchange(), |files, _| {
      files.demand(upload, credit, most)
    });
    self.answer_report(found, StaleKind::Upload);
  }

  /// A reader lets go of `upload`.
  pub(crate) fn upload_released(&mut self, upload: UploadId) {
    let found = self.reported(upload.part().exchange(), |files, out| {
      files.release(upload, out)
    });
    self.answer_report(found, StaleKind::Upload);
  }

  /// The driver has written `octets` more of what it was given to spool for `part`.
  pub(crate) fn spool_written(&mut self, part: PartId, octets: u64) {
    if octets == 0 {
      return;
    }
    let found = self.reported(part.exchange(), |files, out| {
      files.written(part, octets, out)
    });
    self.answer_report(found, StaleKind::Spool);
  }

  /// The driver could not spool `part`.
  pub(crate) fn spool_lost(&mut self, part: PartId, error: SpoolError) {
    let found = self.reported(part.exchange(), |files, out| {
      files.spool_failed(part, error, out)
    });
    self.answer_report(found, StaleKind::Spool);
  }
}

/// The files of the form that came in `exchange`: those of the request in flight, or those that a
/// mutation without its client still has.
///
/// The exchange is compared in both places. On a connection that is kept alive, a report about an
/// earlier form can come while a later one's files stand in either.
fn files_mut<'c, A: App>(
  phase: &'c mut Phase<A>,
  outliving: &'c mut Option<Outliving>,
  exchange: ExchangeId,
) -> Option<&'c mut Files> {
  let in_flight = phase
    .exchange_mut()
    .and_then(|exchange| exchange.form_mut()?.files_mut());
  let outliving = outliving.as_mut().and_then(Outliving::files_mut);
  let mut files = [in_flight, outliving].into_iter().flatten();
  files.find(|files| files.exchange() == exchange)
}
