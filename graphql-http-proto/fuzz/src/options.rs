//! The options a target picks by one octet of its input.
//!
//! No duration here is one the clock cannot reach, so whatever outlives its client has a time that
//! comes.

use core::{num::NonZeroU32, time::Duration};

use graphql_http_proto::{Options, RoutePath};

fn nz(value: u32) -> NonZeroU32 {
  NonZeroU32::new(value).unwrap()
}

fn base() -> Options {
  Options::new().with_download_prefix(RoutePath::new("/files").unwrap())
}

/// Sizes and counts that are small, and still admit a request.
fn small(options: Options) -> Options {
  options
    .with_input_buffer_max(nz(16_384))
    .with_transmit_high_water(nz(1))
    .with_ws_feed_chunk(nz(1))
    .with_plain_body_max(64)
    .with_upload_total_max(1_024)
    .with_max_body_bytes(2_048)
    .with_max_chunk_framing_bytes(64)
    .with_ws_max_frame(nz(128))
    .with_ws_max_message(nz(128))
    .with_part_head_max(nz(128))
    .with_operations_max(nz(128))
    .with_map_max(nz(64))
    .with_max_uploads(2)
    .with_bytes_per_upload(8)
    .with_upload_credit_max(nz(1))
    .with_spool_inflight_max(nz(1))
    .with_json_max_depth(nz(4))
    .with_document_bytes_max(nz(64))
    .with_response_bytes_max(nz(256))
    .with_splice_chunk_max(nz(3))
}

/// Every duration at zero, which for a timer is no limit.
fn timeless(options: Options) -> Options {
  let zero = Duration::ZERO;
  options
    .with_ws_keepalive(None)
    .with_ws_close_timeout(zero)
    .with_upload_wait_spool(zero)
    .with_init_timeout(zero)
    .with_header_timeout(zero)
    .with_idle_timeout(zero)
    .with_body_idle_timeout(zero)
    .with_write_stall_timeout(zero)
    .with_rate_window(zero)
    .with_sse_keepalive(zero)
    .with_linger_timeout(zero)
    .with_drain_timeout(zero)
    .with_abandoned_timeout(zero)
}

/// The options of a byte target. Every counted rest of a request is read, or an early answer's
/// `Connection` field would follow how the input arrived.
pub(crate) fn bytes(pick: u8) -> Options {
  let options = match pick % 3 {
    0 => base(),
    1 => small(base()),
    _ => timeless(base()),
  };
  options.with_discard_max(u64::MAX)
}

/// The options of a script.
pub(crate) fn script(pick: u8) -> Options {
  let second = Duration::from_secs(1);
  match pick % 3 {
    0 => base(),
    // Short times and low marks, so that a few steps reach a full queue and a timer.
    1 => base()
      .with_transmit_high_water(nz(64))
      .with_ws_feed_chunk(nz(8))
      .with_ws_max_message(nz(4_096))
      .with_ws_keepalive(Some(second))
      .with_ws_close_timeout(second)
      .with_max_uploads(4)
      .with_upload_credit_max(nz(32))
      .with_spool_inflight_max(nz(16))
      .with_upload_wait_spool(Duration::ZERO)
      .with_init_timeout(second)
      .with_header_timeout(2 * second)
      .with_idle_timeout(3 * second)
      .with_body_idle_timeout(2 * second)
      .with_write_stall_timeout(2 * second)
      .with_rate_window(2 * second)
      .with_sse_keepalive(second)
      .with_discard_max(16)
      .with_linger_timeout(second)
      .with_drain_timeout(2 * second)
      .with_abandoned_timeout(second)
      .with_splice_chunk_max(nz(7)),
    // What outlives its client has no time at all, and ends where it is spared.
    _ => base()
      .with_drain_timeout(Duration::ZERO)
      .with_abandoned_timeout(Duration::ZERO)
      .with_upload_wait_spool(Duration::ZERO),
  }
}
