use core::time::Duration;
use std::collections::VecDeque;

use ::fulmar::proto::h1::Item;

use super::{
  FormSide, Out, State, Step,
  deliver::{File, Files, Next},
};
use crate::{
  Instant, Options, PartId, UploadId,
  app::tests::MockApp,
  connection::{input::InputBuffer, waits::Bound},
  fulmar::{build::Protos, respond::H1},
};

const FORM: &[u8] = b"multipart/form-data; boundary=b";

/// A form whose body is `body`, which h1-proto has handed over, and the input it stands in.
fn handed_over(protos: &Protos, scratch: Box<[u8]>, body: &[u8]) -> (FormSide, InputBuffer) {
  let options = Options::new();
  let mut input = InputBuffer::new(options.input_buffer_max());
  input.read_buffer(true).unwrap()[..body.len()].copy_from_slice(body);
  input.commit_read(body.len()).unwrap();
  let mut form = FormSide::new(protos.form(FORM, scratch).unwrap(), &options);
  form.hand_over(body.len());
  (form, input)
}

#[test]
fn two_forms_use_one_scratch() {
  let protos = Protos::new(&Options::new());
  let scratch = protos.form_scratch();
  let place = scratch.as_ptr();

  // The first ends before its body does.
  let (form, mut input) = handed_over(&protos, scratch, b"--b\r\nCont");
  let scratch = form.end(&mut input).unwrap();
  assert_eq!(scratch.as_ptr(), place);

  // The second is read to its end.
  let (mut form, _) = handed_over(&protos, scratch, b"");
  let (mut actions, mut events) = (VecDeque::new(), VecDeque::new());
  let finished = form.finish::<MockApp>(&mut Out {
    actions: &mut actions,
    events: &mut events,
    principal: None,
  });
  assert!(matches!(finished.step, Step::Refused(_)));
  let scratch = finished.scratch.unwrap();
  assert_eq!(scratch.as_ptr(), place);
}

#[test]
fn the_end_takes_its_octets_and_no_other() {
  let protos = Protos::new(&Options::new());
  let body = b"--b\r\nCont";
  let (mut form, mut input) = handed_over(&protos, protos.form_scratch(), body);
  // The last three are the next request's.
  form.hand_over(body.len() - 3);
  form.end(&mut input);
  assert_eq!(input.buffered(), b"ont");
}

/// A form that is at the first octet of its one file, which nobody has asked for.
fn at_a_file() -> FormSide {
  let protos = Protos::new(&Options::new());
  let (mut form, _) = handed_over(&protos, protos.form_scratch(), b"");
  let mut h1 = H1::new();
  let mut items = h1.handle(b"GET / HTTP/1.1\r\nHost: x\r\n\r\n");
  let Some(Item::Head { exchange, .. }) = items.next().unwrap() else {
    panic!("no head");
  };
  let part = PartId::new(exchange, 0);
  let file = File::new("0", part, vec![UploadId::new(part, 0)]);
  form.expect(Files::new(exchange, vec![file], &Options::new()));
  form.give_ids();
  form.form.state = State::Files { current: Some(0) };
  form
}

#[test]
fn the_wait_is_a_bound() {
  // At 0 the clock could still say when `Duration::MAX` is over.
  let now = Instant::from_duration(Duration::from_millis(1));
  let waiting = |length| {
    let mut form = at_a_file();
    form.mind_readers(|| Bound::after(length, now));
    form
  };
  let form = waiting(Duration::ZERO);
  assert_eq!(form.wait(), Some(Bound::AtOnce));
  assert!(matches!(form.form.next(), Next::Spool(_)));

  let mut form = waiting(Duration::from_secs(1));
  let end = Bound::At(Instant::from_duration(Duration::from_millis(1_001)));
  assert_eq!(form.wait(), Some(end));
  assert_eq!(form.form.next(), Next::Wait);
  // It does not start again while it runs.
  form.mind_readers(|| panic!("it runs already"));
  assert_eq!(form.wait(), Some(end));
  form.end_wait();
  assert!(matches!(form.form.next(), Next::Spool(_)));

  let form = waiting(Duration::MAX);
  assert_eq!(form.wait(), Some(Bound::Never));
  assert_eq!(form.form.next(), Next::Wait);
}
