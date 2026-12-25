//! Single construction seam for every fulmar protocol machine the server embeds.
//!
//! When fulmar's constructors accept a scanning tier, this struct gains that one field and no
//! other module changes.

/// Every fulmar protocol machine the server uses is built here.
pub(crate) struct Protos {
  h1: h1::Limits,
  ws: ConnectionConfig,
  /// How long one WebSocket message may be.
  ws_max_message: usize,
  form: FormLimits,
}

impl Protos {
  /// Captures protocol limits from `options`.
  pub(crate) fn new(options: &Options) -> Self {
    let h1 = H1::default_limits()
      .with_max_body_bytes(options.max_body_bytes())
      .with_max_chunk_framing_bytes(options.max_chunk_framing_bytes());
    // An interval of zero would be due again at the instant it was met.
    let keepalive = options
      .ws_keepalive()
      .filter(|interval| !interval.is_zero());
    let ws = ConnectionConfig::new()
      .with_max_frame_payload(u64::from(options.ws_max_frame().get()))
      .with_max_message_size(u64::from(options.ws_max_message().get()))
      .with_keepalive(keepalive)
      .with_close_timeout(options.ws_close_timeout());
    // `operations` and `map` are parts too.
    let form = FormLimits::new()
      .with_max_parts(usize::from(options.max_uploads()).saturating_add(2))
      .with_max_part_head_bytes(
        usize::try_from(options.part_head_max().get()).unwrap_or(usize::MAX),
      )
      .with_max_total_bytes(options.upload_total_max());
    Self {
      h1,
      ws,
      form,
      ws_max_message: usize::try_from(options.ws_max_message().get()).unwrap_or(usize::MAX),
    }
  }

  /// Builds an HTTP/1.1 server connection configured with the captured limits.
  pub(crate) fn h1(&self) -> H1 {
    H1::with_limits(self.h1)
  }

#[cfg(all(test, feature = "std"))]
mod tests;
