//! Readers of what a connection wrote.

/// The status line of every response begins with this.
const VERSION: &[u8] = b"HTTP/1.1 ";

/// `output` up to the end of the head of the first 101 in it, or all of it.
pub(crate) fn upto_switch(output: &[u8]) -> &[u8] {
  let Some(at) = find(output, b"HTTP/1.1 101 ") else {
    return output;
  };
  let end = find(&output[at..], b"\r\n\r\n").map_or(output.len(), |end| at + end + 4);
  &output[..end]
}

fn find(octets: &[u8], wanted: &[u8]) -> Option<usize> {
  octets.windows(wanted.len()).position(|at| at == wanted)
}

/// Checks that `output` is responses one behind the other, each whole but for one that was cut,
/// which is then the last thing written. `head` is whether a response may have no body because its
/// request was a `HEAD`.
///
/// What a cut leaves cannot be told from a response that is still being written, so the last one
/// may end anywhere.
pub(crate) fn http(output: &[u8], head: bool) {
  let mut rest = output;
  while !rest.is_empty() {
    let shared = rest.len().min(VERSION.len());
    assert_eq!(
      &rest[..shared],
      &VERSION[..shared],
      "what follows a response is no response"
    );
    let Some(end) = find(rest, b"\r\n\r\n") else {
      return;
    };
    let text = core::str::from_utf8(&rest[..end]).expect("a head is text");
    let mut lines = text.split("\r\n");
    let status: u16 = lines
      .next()
      .and_then(|line| line.get(9..12))
      .and_then(|status| status.parse().ok())
      .expect("a status line has a status");
    let mut length = None;
    let mut chunked = false;
    for line in lines {
      let (name, value) = line.split_once(':').expect("a field has a colon");
      if name.eq_ignore_ascii_case("content-length") {
        assert!(length.is_none(), "a response states its length twice");
        length = Some(value.trim().parse::<usize>().expect("a length is a number"));
      }
      if name.eq_ignore_ascii_case("transfer-encoding") {
        assert_eq!(value.trim(), "chunked");
        chunked = true;
      }
    }
    assert!(!(chunked && length.is_some()), "a response is framed twice");
    rest = &rest[end + 4..];
    match status {
      101 => return frames(rest),
      100..=199 | 204 | 304 => continue,
      _ => {}
    }
    // The answer to a `HEAD` states what it leaves out.
    if head && (rest.is_empty() || rest.starts_with(VERSION)) {
      continue;
    }
    if chunked {
      match after_chunks(rest) {
        Some(after) => rest = after,
        None => return,
      }
    } else if let Some(length) = length {
      let Some(after) = rest.get(length..) else {
        return;
      };
      rest = after;
    } else {
      // Its body ends with the connection. A response behind it would begin a line, which no
      // field value that the application echoes can do.
      assert!(
        find(rest, b"\nHTTP/1.1 ").is_none(),
        "a response follows one that ends with the connection"
      );
      return;
    }
  }
}

/// What follows a chunked body, or `None` where it was cut.
fn after_chunks(mut rest: &[u8]) -> Option<&[u8]> {
  loop {
    let line = find(rest, b"\r\n")?;
    let size = core::str::from_utf8(&rest[..line]).expect("a chunk states its size as text");
    let size = usize::from_str_radix(size, 16).expect("a chunk states its size in hex");
    rest = &rest[line + 2..];
    let data = rest.get(size..)?;
    let end = data.get(..2)?;
    assert_eq!(end, b"\r\n", "a chunk does not end where it said");
    rest = &data[2..];
    if size == 0 {
      return Some(rest);
    }
  }
}

/// Checks that `output` is the frames of a server (RFC 6455 §5), the last of which may be cut.
pub(crate) fn frames(output: &[u8]) {
  let mut rest = output;
  let mut in_message = false;
  let mut closed = false;
  while let [first, second, after @ ..] = rest {
    assert_eq!(first & 0x70, 0, "a reserved bit is set");
    assert_eq!(second & 0x80, 0, "a server does not mask");
    let fin = first & 0x80 != 0;
    let opcode = first & 0x0f;
    // RFC 6455 §5.5.1 forbids data frames behind a Close, while §5.5.2 still owes a Pong until the
    // peer's Close is received.
    assert!(!closed || opcode == 10, "opcode {opcode} follows a Close");
    let (length, after) = match second & 0x7f {
      126 => {
        let Some((octets, after)) = after.split_first_chunk::<2>() else {
          return;
        };
        (u64::from(u16::from_be_bytes(*octets)), after)
      }
      127 => {
        let Some((octets, after)) = after.split_first_chunk::<8>() else {
          return;
        };
        (u64::from_be_bytes(*octets), after)
      }
      short => (u64::from(short), after),
    };
    match opcode {
      0 => assert!(in_message, "a continuation continues nothing"),
      1 | 2 => assert!(!in_message, "a message begins inside another"),
      8..=10 => assert!(fin && length <= 125, "a control frame is whole and short"),
      opcode => panic!("the server sent the opcode {opcode}"),
    }
    if opcode < 8 {
      in_message = !fin;
    }
    let Ok(length) = usize::try_from(length) else {
      return;
    };
    let Some((payload, after)) = after.split_at_checked(length) else {
      return;
    };
    if opcode == 1 && fin {
      assert!(core::str::from_utf8(payload).is_ok(), "text is not UTF-8");
    }
    if opcode == 8 {
      closed = true;
      if let [high, low, reason @ ..] = payload {
        let code = u16::from_be_bytes([*high, *low]);
        assert!(
          matches!(code, 1000..=1003 | 1007..=1014 | 3000..=4999),
          "{code} is no code a Close may carry"
        );
        assert!(
          core::str::from_utf8(reason).is_ok(),
          "a reason is not UTF-8"
        );
      } else {
        assert!(payload.is_empty(), "a Close has half a code");
      }
    }
    rest = after;
  }
}
