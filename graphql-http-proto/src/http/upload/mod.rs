//! Uploads: a request sent as a multipart form, and the files that come in it.
//!
//! The form's first two parts are the request. `operations` is what the body of an ordinary one is,
//! with a `null` where a file belongs, and `map` says which file belongs where. Its operation opens
//! once both are read, and the files are delivered while it runs.

pub(crate) mod deliver;
pub(crate) mod mapped;
mod part;
mod pump;

use core::mem;
use std::{boxed::Box, collections::VecDeque, vec::Vec};

use ::fulmar::proto::formdata::{Event as FormEvent, FormData, FormDataError};

use crate::{
  Action, App, Event, Options, UploadError,
  connection::{
    input::{InputBuffer, InputError},
    waits::Bound,
  },
  http::decode::NotWellFormed,
};

pub(crate) use deliver::File;
use deliver::{Files, Next};
use part::{is_encoded, is_named, why};

/// A form that is being read.
pub(crate) struct FormSide {
  /// `None` once the body was read to its end.
  parser: Option<FormData<Box<[u8]>>>,
  /// How many octets at the front of the input are the form's. h1-proto has handed them over and
  /// counts them as read, and nobody else may take them.
  tail: usize,
  form: Form,
}

/// What a form was found to mean so far.
struct Form {
  state: State,
  /// `None` until `map` is read, and once a mutation that outlives the request has taken them.
  files: Option<Files>,
  /// How long the readers of the current file still have to ask for its next octets. `None` while
  /// they are not waited for.
  wait: Option<Bound>,
  /// The most octets of `operations`, and of `map`.
  operations_max: usize,
  map_max: usize,
}

/// How far a form was read.
enum State {
  /// Up to its first part, which is `operations`.
  First,
  /// Inside `operations`.
  Operations(Vec<u8>),
  /// Up to its second part, which is `map`.
  Second { operations: Vec<u8> },
  /// Inside `map`.
  Map { operations: Vec<u8>, map: Vec<u8> },
  /// Its operation opens or is refused before anything more is read.
  Opening {
    /// What the files end as, where the form was over before the operation opened.
    over: Option<UploadError>,
  },
  /// Among its files.
  Files {
    /// The file whose octets come next, by its place in `map`. `None` between two parts, and in one
    /// that is dropped.
    current: Option<usize>,
  },
  /// It has ended, or what is left of it is dropped.
  Over,
}

/// Where what a form causes is queued.
pub(crate) struct Out<'c, A: App> {
  pub(crate) actions: &'c mut VecDeque<Action<A>>,
  pub(crate) events: &'c mut VecDeque<Event>,
  /// Who owns what is spooled, while the operation runs for the request.
  pub(crate) principal: Option<&'c A::Principal>,
}

/// What the request in flight does about what was read.
pub(crate) enum Step {
  /// Nothing: it reads on.
  Read,
  /// Both parts of the request are whole.
  Request { operations: Vec<u8>, map: Vec<u8> },
  /// The form is no request.
  Refused(NotWellFormed),
}

/// What the end of a form's body leaves.
pub(crate) struct Finished {
  pub(crate) step: Step,
  /// The parser's memory, for the next form.
  pub(crate) scratch: Option<Box<[u8]>>,
}

impl FormSide {
  pub(crate) fn new(parser: FormData<Box<[u8]>>, options: &Options) -> Self {
    let size = |octets: u32| usize::try_from(octets).unwrap_or(usize::MAX);
    Self {
      parser: Some(parser),
      tail: 0,
      form: Form {
        state: State::First,
        files: None,
        wait: None,
        operations_max: size(options.operations_max().get()),
        map_max: size(options.map_max().get()),
      },
    }
  }

  /// How many octets of the input are the form's, and were not read by it.
  pub(crate) const fn tail(&self) -> usize {
    self.tail
  }

  /// Takes the next chunk of the body, which stands at the front of the input and is `octets` long.
  pub(crate) const fn hand_over(&mut self, octets: usize) {
    self.tail = octets;
  }

  /// Whether it takes nothing more for now.
  pub(crate) fn waits(&self) -> bool {
    matches!(self.form.next(), Next::Wait | Next::Full)
  }

  /// Starts the wait for the readers of the current file, for the time that `bound` says, if it
  /// waits for them and did not before.
  fn mind_readers(&mut self, bound: impl FnOnce() -> Bound) {
    let form = &mut self.form;
    let waits = matches!(form.state, State::Files { .. }) && form.next() == Next::Wait;
    if waits {
      form.wait.get_or_insert_with(bound);
    } else if !form.has_waited() {
      form.wait = None;
    }
  }

  /// How long the readers of the current file still have, while they are waited for.
  pub(crate) const fn wait(&self) -> Option<Bound> {
    self.form.wait
  }

  /// The readers of the current file had their time.
  pub(crate) const fn end_wait(&mut self) {
    self.form.wait = Some(Bound::AtOnce);
  }

  /// Whether something will end each wait of its own: a time that runs, or a report that is owed.
  #[cfg(feature = "assert-contracts")]
  pub(crate) fn is_owed(&self) -> bool {
    match self.form.next() {
      Next::Wait => matches!(self.form.state, State::Opening { .. }) || self.form.wait.is_some(),
      Next::Full => self.files().is_some_and(Files::is_owed),
      Next::Discard | Next::Spool(_) | Next::Live(_) => true,
    }
  }

  /// Reads one event out of its own octets, and drops from `input` what that took and no more: an
  /// answer to it may leave the rest of the body unread.
  fn read<A: App>(
    &mut self,
    input: &mut InputBuffer,
    out: &mut Out<'_, A>,
  ) -> Result<Step, InputError> {
    let window = self.tail.min(self.form.allowed());
    let (step, consumed) = match &mut self.parser {
      Some(parser) if !matches!(self.form.state, State::Over) => {
        let octets = input.buffered();
        let mut events = parser.feed(octets.get(..window).unwrap_or(octets));
        let step = match events.next() {
          Some(event) => self.form.take(event, out),
          None => Step::Read,
        };
        (step, events.consumed())
      }
      _ => (Step::Read, self.tail),
    };
    input.consume(consumed)?;
    self.tail = self.tail.saturating_sub(consumed);
    Ok(step)
  }

  /// Takes the end of the body, which can prove the end of a part.
  pub(crate) fn finish<A: App>(&mut self, out: &mut Out<'_, A>) -> Finished {
    let mut step = Step::Read;
    let Some(mut parser) = self.parser.take() else {
      return Finished {
        step,
        scratch: None,
      };
    };
    if !matches!(self.form.state, State::Over) {
      let mut events = parser.finish();
      while let Some(event) = events.next() {
        let next = self.form.take(event, out);
        if matches!(step, Step::Read) {
          step = next;
        }
      }
    }
    Finished {
      step,
      scratch: Some(parser.into_scratch()),
    }
  }

  /// Takes the files that `map` names, before the operation is made ready.
  pub(crate) fn expect(&mut self, files: Files) {
    self.form.files = Some(files);
  }

  /// The application was given the ids of the uploads, so it is told how each ends.
  pub(crate) fn give_ids(&mut self) {
    if let Some(files) = &mut self.form.files {
      files.give_ids();
    }
  }

  /// The operation has opened, and its files are read from here on.
  pub(crate) fn open<A: App>(&mut self, out: &mut Out<'_, A>) {
    let State::Opening { over } = self.form.state else {
      return;
    };
    self.form.state = match over {
      None => State::Files { current: None },
      Some(why) => {
        self.form.cut(why, out);
        State::Over
      }
    };
  }

  /// Reads no more of the form. Its files that are not whole end as `why`.
  fn cut<A: App>(&mut self, why: UploadError, out: &mut Out<'_, A>) {
    self.form.cut(why, out);
    self.form.state = State::Over;
  }

  #[cfg(feature = "assert-contracts")]
  pub(crate) const fn files(&self) -> Option<&Files> {
    self.form.files.as_ref()
  }

  pub(crate) const fn files_mut(&mut self) -> Option<&mut Files> {
    self.form.files.as_mut()
  }

  /// Takes the files out, for a mutation that outlives the request.
  fn take_files(&mut self) -> Option<Files> {
    self.form.files.take()
  }

  /// Ends the form's side: drops its octets from `input`, and gives back the parser's memory.
  ///
  /// h1-proto has counted those octets. Left where they are, they would be read as what follows the
  /// body, and what a client put into a file would be its next request.
  ///
  /// It drops none where `input` holds fewer than it counts. Nobody can say then whose they are, so
  /// the connection may read nothing behind it.
  fn end(self, input: &mut InputBuffer) -> Result<Option<Box<[u8]>>, InputError> {
    input.consume(self.tail)?;
    Ok(self.parser.map(FormData::into_scratch))
  }
}

/// Appends `data` to `text`, unless that makes it longer than `most`.
fn append(text: &mut Vec<u8>, data: &[u8], most: usize) -> bool {
  let fits = data.len() <= most.saturating_sub(text.len());
  if fits {
    text.extend_from_slice(data);
  }
  fits
}

impl Form {
  /// What becomes of the octets that come next.
  fn next(&self) -> Next {
    match self.state {
      State::Opening { .. } => Next::Wait,
      State::Files {
        current: Some(file),
      } => {
        let files = self.files.as_ref();
        files.map_or(Next::Discard, |files| files.next(file, self.has_waited()))
      }
      State::First
      | State::Operations(_)
      | State::Second { .. }
      | State::Map { .. }
      | State::Files { current: None }
      | State::Over => Next::Discard,
    }
  }

  /// Whether the readers of the current file had their time.
  fn has_waited(&self) -> bool {
    self.wait == Some(Bound::AtOnce)
  }

  /// Ends the files that are not whole as `why`.
  fn cut<A: App>(&mut self, why: UploadError, out: &mut Out<'_, A>) {
    self.wait = None;
    if let Some(files) = &mut self.files {
      files.cut(why, out);
    }
  }

  /// How many octets it takes at once. A text that has a limit takes one more than that, so that
  /// the first octet too many is found at the same place however the octets came.
  fn allowed(&self) -> usize {
    match &self.state {
      State::Operations(operations) => room(operations, self.operations_max),
      State::Map { map, .. } => room(map, self.map_max),
      _ => match self.next() {
        Next::Spool(most) | Next::Live(most) => usize::try_from(most.get()).unwrap_or(usize::MAX),
        Next::Discard | Next::Full | Next::Wait => usize::MAX,
      },
    }
  }

  /// Takes one event, or the error that ends the form.
  fn take<A: App>(
    &mut self,
    event: Result<FormEvent<'_>, FormDataError>,
    out: &mut Out<'_, A>,
  ) -> Step {
    let event = match event {
      Ok(event) => event,
      Err(error) => return self.fail(&error, out),
    };
    // What is refused is over.
    let state = mem::replace(&mut self.state, State::Over);
    let mut step = Step::Read;
    self.state = match (state, event) {
      (State::First, FormEvent::Part(part)) if is_named(&part, "operations") => {
        if is_encoded(&part) {
          return refused("`operations` has a transfer encoding");
        }
        State::Operations(Vec::new())
      }
      (State::First, _) => return refused("the first part of the form is not `operations`"),
      (State::Operations(mut operations), FormEvent::Data(data)) => {
        if !append(&mut operations, data, self.operations_max) {
          return refused("`operations` is too long");
        }
        State::Operations(operations)
      }
      (State::Operations(operations), FormEvent::PartEnd) => State::Second { operations },
      (State::Second { operations }, FormEvent::Part(part)) if is_named(&part, "map") => {
        if is_encoded(&part) {
          return refused("`map` has a transfer encoding");
        }
        State::Map {
          operations,
          map: Vec::new(),
        }
      }
      (State::Second { .. }, _) => return refused("the second part of the form is not `map`"),
      (
        State::Map {
          operations,
          mut map,
        },
        FormEvent::Data(data),
      ) => {
        if !append(&mut map, data, self.map_max) {
          return refused("`map` is too long");
        }
        State::Map { operations, map }
      }
      (State::Map { operations, map }, FormEvent::PartEnd) => {
        step = Step::Request { operations, map };
        State::Opening { over: None }
      }
      // A part has an end before another begins, and before the form ends.
      (State::Operations(_) | State::Map { .. }, _) => return refused(NOT_A_FORM),
      (State::Opening { .. }, FormEvent::End) => State::Opening {
        over: Some(UploadError::Missing),
      },
      (State::Files { .. }, FormEvent::Part(part)) => {
        let files = self.files.as_mut();
        State::Files {
          current: files.and_then(|files| files.begin(&part, out)),
        }
      }
      (State::Files { current }, FormEvent::Data(data)) => {
        let waited = self.has_waited();
        if let (Some(file), Some(files)) = (current, &mut self.files) {
          files.deliver(file, data, waited, out);
        }
        self.wait = None;
        State::Files { current }
      }
      (State::Files { current }, FormEvent::PartEnd) => {
        if let (Some(file), Some(files)) = (current, &mut self.files) {
          files.finish(file, out);
        }
        self.wait = None;
        State::Files { current: None }
      }
      (State::Files { .. }, FormEvent::End) => {
        self.cut(UploadError::Missing, out);
        State::Over
      }
      (state @ (State::Opening { .. } | State::Over), _) => state,
    };
    step
  }

  /// Ends the form over `error`. The operation of one that has opened runs on, and its files that
  /// are not whole end.
  fn fail<A: App>(&mut self, error: &FormDataError, out: &mut Out<'_, A>) -> Step {
    match self.state {
      State::First | State::Operations(_) | State::Second { .. } | State::Map { .. } => {
        self.state = State::Over;
        return refused(NOT_A_FORM);
      }
      State::Opening { .. } => {
        self.state = State::Opening {
          over: Some(why(error)),
        };
      }
      State::Files { .. } => {
        self.cut(why(error), out);
        self.state = State::Over;
      }
      State::Over => {}
    }
    Step::Read
  }
}

/// How many octets a `text` of at most `most` takes at once.
const fn room(text: &[u8], most: usize) -> usize {
  most.saturating_sub(text.len()).saturating_add(1)
}

const NOT_A_FORM: &str = "the request body is not a multipart form";

const fn refused(sentence: &'static str) -> Step {
  Step::Refused(NotWellFormed(sentence))
}

#[cfg(all(test, feature = "std"))]
mod tests;
