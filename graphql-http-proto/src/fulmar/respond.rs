//! Response-writing adapter over `h1-proto`.
//!
//! `Error::BufferTooSmall` never leaves this module: when the initial tail reservation is too
//! small, the tail byte run grows to the exact `need` reported by `h1-proto` and the encode is
//! retried once.

use ::fulmar::proto::h1::{self, BodyPlan, NO_TRAILERS};

use crate::connection::transmit::TxQueue;

#[allow(
  dead_code,
  reason = "used by response adapter helpers, which nothing calls yet"
)]
const INITIAL_INTERIM_CAP: usize = 64;
/// Holds the CORS heads a browser is answered with. A head that does not fit is encoded again.
#[allow(
  dead_code,
  reason = "used by response adapter helpers, which nothing calls yet"
)]
const INITIAL_HEAD_CAP: usize = 1_024;
#[allow(
  dead_code,
  reason = "used by response adapter helpers, which nothing calls yet"
)]
const INITIAL_FRAMING_CAP: usize = 32;
#[allow(
  dead_code,
  reason = "used by response adapter helpers, which nothing calls yet"
)]
const INITIAL_FINISH_CAP: usize = 16;

/// The server-side HTTP/1.1 connection type wrapped by this adapter.
#[allow(
  dead_code,
  reason = "used by build.rs and this adapter, which nothing calls yet"
)]
pub(crate) type H1 = h1::Connection<h1::Server, h1::General>;

/// A response head's fields, in written order. Names are field-name tokens and values are checked
/// field values.
#[allow(dead_code, reason = "nothing writes an HTTP response yet")]
pub(crate) struct Fields<'a>(pub(crate) &'a [(&'a str, &'a [u8])]);

/// Outbound response body framing plan.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[allow(dead_code, reason = "nothing writes an HTTP response yet")]
pub(crate) enum Plan {
  Empty,
  Counted(u64),
  Chunked,
  CloseDelimited,
}

#[allow(dead_code, reason = "called by head, which nothing calls yet")]
impl Plan {
  const fn into_body_plan(self) -> BodyPlan {
    match self {
      Self::Empty => BodyPlan::None,
      Self::Counted(n) => BodyPlan::ContentLength(n),
      Self::Chunked => BodyPlan::Chunked,
      Self::CloseDelimited => BodyPlan::CloseDelimited,
    }
  }
}

/// What [`framing`] leaves to write after the `n` spliced payload octets.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[allow(
  dead_code,
  reason = "returned by framing; nothing splices a download yet"
)]
pub(crate) struct Framing {
  pub(crate) suffix: &'static [u8],
}

/// Errors surfaced by the response adapter (`BufferTooSmall` is handled internally).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[allow(dead_code, reason = "nothing handles these errors yet")]
pub(crate) enum RespondError {
  InvalidState(&'static str),
  Refused,
  Protocol,
}

#[allow(
  dead_code,
  reason = "used by response adapter helpers, which nothing calls yet"
)]
fn map_error(error: h1::Error) -> RespondError {
  match error {
    h1::Error::InvalidState(reason) => RespondError::InvalidState(reason),
    h1::Error::Refused(_) => RespondError::Refused,
    h1::Error::Protocol(_) => RespondError::Protocol,
    h1::Error::BufferTooSmall { .. } => {
      RespondError::InvalidState("output buffer remained too small after growing")
    }
    _ => RespondError::InvalidState("unexpected h1-proto error"),
  }
}

/// Encodes into `tx`'s tail byte run, growing to `need` and retrying once on `BufferTooSmall`.
#[allow(
  dead_code,
  reason = "used by response adapter helpers, which nothing calls yet"
)]
fn encode_into_tx<T>(
  tx: &mut TxQueue,
  initial_cap: usize,
  mut encode: impl FnMut(&mut [u8]) -> Result<(usize, T), h1::Error>,
) -> Result<T, RespondError> {
  let mut run = tx
    .reserve_run(initial_cap)
    .ok_or(RespondError::InvalidState("transmit buffer size overflow"))?;
  match encode(run.as_mut_slice()) {
    Ok((written, value)) => {
      run.commit(written);
      Ok(value)
    }
    Err(h1::Error::BufferTooSmall { need, .. }) => {
      drop(run);
      let mut grown = tx
        .reserve_run(need)
        .ok_or(RespondError::InvalidState("transmit buffer size overflow"))?;
      match encode(grown.as_mut_slice()) {
        Ok((written, value)) => {
          grown.commit(written);
          Ok(value)
        }
        Err(error) => Err(map_error(error)),
      }
    }
    Err(error) => Err(map_error(error)),
  }
}

/// Queues a 1xx interim response via `send_interim` (empty reason: `HTTP/1.1 100 \r\n\r\n`).
#[allow(dead_code, reason = "nothing handles `Expect: 100-continue` yet")]
pub(crate) fn interim(
  c: &mut H1,
  code: u16,
  f: &Fields<'_>,
  tx: &mut TxQueue,
) -> Result<(), RespondError> {
  encode_into_tx(tx, INITIAL_INTERIM_CAP, |out| {
    c.send_interim(code, f.0, out).map(|written| (written, ()))
  })
}

/// Queues a final response head via `send_response`.
#[allow(dead_code, reason = "nothing writes an HTTP response yet")]
pub(crate) fn head(
  c: &mut H1,
  code: u16,
  reason: &'static [u8],
  f: &Fields<'_>,
  plan: Plan,
  tx: &mut TxQueue,
) -> Result<(), RespondError> {
  let body_plan = plan.into_body_plan();
  encode_into_tx(tx, INITIAL_HEAD_CAP, |out| {
    c.send_response(code, reason, f.0, body_plan, out)
      .map(|written| (written, ()))
  })
}

/// Queues the single bodiless error head from a latched `Error::Protocol` via
/// `send_error_response`; fulmar appends `Connection: close` after `f`, so `f` states no
/// `Connection` and no `Content-Length` above 0.
#[allow(dead_code, reason = "nothing handles protocol errors yet")]
pub(crate) fn error_head(
  c: &mut H1,
  code: u16,
  reason: &'static [u8],
  f: &Fields<'_>,
  tx: &mut TxQueue,
) -> Result<(), RespondError> {
  encode_into_tx(tx, INITIAL_HEAD_CAP, |out| {
    c.send_error_response(code, reason, f.0, out)
      .map(|written| (written, ()))
  })
}

/// Queues body octets, framed as the response's plan requires.
///
/// The octets go out between the prefix and the suffix of [`framing`], which are the bytes
/// `send_body` writes around them. So they are copied once, into space that was never zeroed.
#[allow(dead_code, reason = "no HTTP, SSE or download writer calls this yet")]
pub(crate) fn body(c: &mut H1, data: &[u8], tx: &mut TxQueue) -> Result<(), RespondError> {
  let n = u64::try_from(data.len())
    .map_err(|_| RespondError::InvalidState("response body length overflow"))?;
  let Framing { suffix } = framing(c, n, tx)?;
  tx.push_run_with_room(data, suffix.len());
  tx.push_run(suffix);
  Ok(())
}

/// Appends the framing prefix of `n` body octets as a byte run and returns its suffix.
#[allow(dead_code, reason = "called by body; nothing splices a download yet")]
pub(crate) fn framing(c: &mut H1, n: u64, tx: &mut TxQueue) -> Result<Framing, RespondError> {
  encode_into_tx(tx, INITIAL_FRAMING_CAP, |out| {
    c.send_body_framing(n, out)
      .map(|pf| (pf.prefix, Framing { suffix: pf.suffix }))
  })
}

/// Ends the response body via `finish_body` with no trailers.
#[allow(dead_code, reason = "no HTTP, SSE or download writer calls this yet")]
pub(crate) fn finish(c: &mut H1, tx: &mut TxQueue) -> Result<(), RespondError> {
  encode_into_tx(tx, INITIAL_FINISH_CAP, |out| {
    c.finish_body(NO_TRAILERS, out).map(|written| (written, ()))
  })
}

#[cfg(all(test, feature = "std"))]
mod tests;
