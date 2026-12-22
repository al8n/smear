//! A form in its connection: where it is begun, moved and ended, and what its readers report.

use core::{mem, num::NonZeroU32};
use std::{boxed::Box, sync::Arc, vec::Vec};

use super::{Finished, FormSide, Out, Step, files::Files};
use crate::{
  App, Connection, Event, ExchangeId, StaleKind, UploadError, UploadId,
  connection::input::InputError,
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
    let form = self.phase.exchange_mut()?.form_mut()?;
    if form.tail() == 0 {
      return None;
    }
    let mut out = Out {
      actions: &mut self.actions,
      events: &mut self.events,
    };
    Some(form.read(&mut self.input, &mut out))
  }

  /// The body of a form was read to its end.
  pub(in crate::http) fn form_ended(&mut self) {
    let Some(form) = self
      .phase
      .exchange_mut()
      .and_then(|exchange| exchange.form_mut())
    else {
      return;
    };
    let Finished { step, scratch } = form.finish(&mut Out {
      actions: &mut self.actions,
      events: &mut self.events,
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
    let request = decode::form(operations, map, head, exchange.id, most, depth);
    let request = request.map(|(request, files)| {
      if let Some(form) = exchange.form_mut() {
        form.expect(files);
      }
      request
    });
    self.prepare(request);
  }

  /// Drops what is left of the content of the request in flight. h1-proto's items for it are read
  /// from here on only to find what stands behind it.
  ///
  /// No other place drops a form's side while the connection still reads, since a form has octets
  /// in the input that nobody else may take. Whether the connection stays is asked before this:
  /// those octets are still to come.
  pub(in crate::http) fn drop_content(&mut self) {
    let Some(exchange) = self.phase.exchange_mut() else {
      return;
    };
    if let BodySide::Form(form) = mem::replace(&mut exchange.body, BodySide::Dropped) {
      let scratch = form.end(&mut self.input);
      if scratch.is_some() {
        self.form_scratch = scratch;
      }
    }
  }

  /// Ends the uploads of a request that is left, by either way out of its stage. A reader that
  /// still waits for one hears that the rest did not come.
  pub(in crate::http) fn end_uploads(&mut self) {
    if let Some(form) = self
      .phase
      .exchange_mut()
      .and_then(|exchange| exchange.form_mut())
    {
      form.files_mut().end(
        UploadError::Truncated,
        &mut Out {
          actions: &mut self.actions,
          events: &mut self.events,
        },
      );
    }
  }

  /// The files of the form that came in `exchange`, while its side is there.
  fn files_mut(&mut self, exchange: ExchangeId) -> Option<&mut Files> {
    let current = self.phase.exchange_mut()?;
    if current.id != exchange {
      return None;
    }
    Some(current.form_mut()?.files_mut())
  }

  /// A reader asks for `credit` more octets of `upload`.
  pub(crate) fn upload_demanded(&mut self, upload: UploadId, credit: NonZeroU32) {
    let most = self.options.upload_credit_max();
    let known = self
      .files_mut(upload.part().exchange())
      .map(|files| files.demand(upload, credit, most));
    self.upload_reported(known);
  }

  /// A reader lets go of `upload`.
  pub(crate) fn upload_released(&mut self, upload: UploadId) {
    let known = self
      .files_mut(upload.part().exchange())
      .map(|files| files.release(upload));
    self.upload_reported(known);
  }

  /// What a report about an upload comes to: `None` where its form is over, and else whether the
  /// form has such an upload.
  fn upload_reported(&mut self, known: Option<bool>) {
    match known {
      Some(known) => {
        self.taken(known);
      }
      None => self.events.push_back(Event::Stale {
        what: StaleKind::Upload,
      }),
    }
  }
}
