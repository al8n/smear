use std::collections::VecDeque;

use super::{FormSide, Out, Step};
use crate::{Options, app::tests::MockApp, connection::input::InputBuffer, fulmar::build::Protos};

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
  });
  assert!(matches!(finished.step, Step::Refused(_)));
  assert_eq!(finished.scratch.unwrap().as_ptr(), place);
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
