//! The two targets whose input is what a client sends.

use std::collections::BTreeMap;

use graphql_http_proto::{Body, Representation, UploadError, UploadId};

use crate::{
  Reach,
  app::Class,
  check::{self, Tally},
  harness::{DownloadScript, Harness, Reader, Reads, Seen, who},
  options, read,
};

static HTTP: Tally = Tally::new("http_bytes");
static MULTIPART: Tally = Tally::new("multipart_bytes");

/// The first octet picks the options. The rest is what a client sends, in one piece and cut where
/// its own last octets say, and both give the same output.
pub fn http(data: &[u8]) -> Reach {
  let Some((&pick, input)) = data.split_first() else {
    return Reach::default();
  };
  let setup = |harness: &mut Harness| {
    for length in [300, 0, 70_000] {
      harness.download(Ok(file(length)));
    }
  };
  let whole = fed(pick, input, &[], setup);
  let cut = fed(pick, input, &cuts(input, input.len()), setup);

  // A chunked form closes its connection where its operation answers before the last chunk is
  // there, and what follows a 101 stops what it would not stop a moment later.
  let lower = input.to_ascii_lowercase();
  let has = |word: &[u8]| lower.windows(word.len()).any(|at| at == word);
  if !(has(b"multipart") && has(b"chunked")) {
    assert_eq!(
      read::upto_switch(whole.0.output()),
      read::upto_switch(cut.0.output()),
      "the output follows how the input was cut"
    );
  }
  finish(whole.0, cut.0, &HTTP, whole.1)
}

/// The first octet picks how files are read. The rest is the content of a form.
pub fn multipart(data: &[u8]) -> Reach {
  let Some((&pick, content)) = data.split_first() else {
    return Reach::default();
  };
  let mut input = format!(
    "POST /graphql HTTP/1.1\r\nHost: x\r\nContent-Type: multipart/form-data; boundary=b\r\n\
     GraphQL-Require-Preflight: 1\r\nContent-Length: {}\r\n\r\n",
    content.len()
  )
  .into_bytes();
  input.extend_from_slice(content);
  let reader = match pick % 6 {
    0 => Reader::All,
    1 => Reader::Each { octets: 1 },
    2 => Reader::Each { octets: 13 },
    3 => Reader::Each { octets: 4_096 },
    4 => Reader::StopsAt { octets: 3 },
    _ => Reader::Never,
  };
  let setup = |harness: &mut Harness| {
    for number in 0..16 {
      harness.reader(number, reader);
    }
  };
  // The options are the defaults, and those of small sizes, by the same octet.
  let options = pick / 6;
  let whole = fed(options, &input, &[], setup);
  let cut = fed(options, &input, &cuts(content, input.len()), setup);
  // A failure that finds a reader still holding its upload errors the field, and one behind a reader
  // that let go is never told to it. Both answers are right, and the cut decides which is given.
  let raced = match reader {
    Reader::StopsAt { octets } => {
      failed_past_let_go(&whole.0, &cut.0, octets) || failed_past_let_go(&cut.0, &whole.0, octets)
    }
    _ => false,
  };
  if !raced {
    assert_eq!(
      read::upto_switch(whole.0.output()),
      read::upto_switch(cut.0.output()),
      "the output follows how the input was cut"
    );
  }
  if matches!(reader, Reader::All | Reader::Each { .. }) {
    // How the input was cut decides whether a reader had taken a file's octets when the machine met
    // an error behind them. So of a failed upload one reader may have got more than the other.
    let mut others = read_files(&cut.0);
    for (upload, (content, end)) in read_files(&whole.0) {
      let Some((other, other_end)) = others.remove(&upload) else {
        panic!("{upload:?} ends only where the input is in one piece");
      };
      assert_eq!(
        end, other_end,
        "how {upload:?} ends follows how the input was cut"
      );
      let same = match end {
        Ok(()) => content == other,
        Err(_) => content.starts_with(&other) || other.starts_with(&content),
      };
      assert!(
        same,
        "what was read of {upload:?} follows how the input was cut"
      );
    }
    if let Some(upload) = others.keys().next() {
      panic!("{upload:?} ends only where the input is cut");
    }
  }
  finish(whole.0, cut.0, &MULTIPART, whole.1)
}

fn finish(mut whole: Harness, mut cut: Harness, tally: &Tally, reach: Reach) -> Reach {
  check::end(&mut whole);
  check::end(&mut cut);
  tally.count(reach);
  reach
}

/// Feeds `input` to a new connection in the pieces that `cuts` makes, and answers every question
/// as the operator.
fn fed(
  pick: u8,
  input: &[u8],
  cuts: &[usize],
  setup: impl FnOnce(&mut Harness),
) -> (Harness, Reach) {
  let mut harness = Harness::new(options::bytes(pick));
  harness.bound_big(300_000);
  setup(&mut harness);
  let mut reach = Reach::default();
  let mut from = 0;
  for &to in cuts.iter().chain([input.len()].iter()) {
    harness.feed(&input[from..to]);
    while harness.questions() > 0 {
      harness.authenticate(who(Class::Operator));
      reach.see(&harness);
    }
    reach.see(&harness);
    check::assert_timed(&harness);
    from = to;
  }
  (harness, reach)
}

/// Offsets into an input of `length` octets, in order, as `seed`'s last octets say.
fn cuts(seed: &[u8], length: usize) -> Vec<usize> {
  let mut octets = seed.iter().rev().map(|&octet| usize::from(octet));
  let count = octets.next().map_or(0, |octet| 1 + octet % 8);
  let mut cuts: Vec<usize> = (0..count)
    .filter_map(|_| {
      let at = octets.next()? * 256 + octets.next().unwrap_or(0);
      (length > 1).then(|| 1 + at % (length - 1))
    })
    .collect();
  cuts.sort_unstable();
  cuts.dedup();
  cuts
}

/// Whether an upload failed in `one` whose reader had let go of it in `other`: there it got the
/// `octets` it stops at, and was told of no end.
fn failed_past_let_go(one: &Harness, other: &Harness, octets: u64) -> bool {
  let told = read_files(other);
  read_files(one).into_iter().any(|(upload, (_, end))| {
    let got = u64::try_from(other.content(upload).len()).unwrap();
    end.is_err() && !told.contains_key(&upload) && got >= octets
  })
}

/// What each reader was told of its upload: the octets it got, and how it ended.
fn read_files(harness: &Harness) -> BTreeMap<UploadId, (Vec<u8>, Result<(), UploadError>)> {
  let mut ends = BTreeMap::new();
  for seen in harness.actions() {
    match seen {
      Seen::UploadEnd { upload, result } => {
        ends.insert(*upload, *result);
      }
      Seen::UploadReplay { upload, .. } => {
        ends.insert(*upload, Ok(()));
      }
      _ => {}
    }
  }
  ends
    .into_iter()
    .map(|(upload, end)| (upload, (harness.content(upload).to_vec(), end)))
    .collect()
}

/// A file of this length for the application to open.
fn file(length: usize) -> DownloadScript {
  DownloadScript {
    representation: Representation {
      content_type: Box::from(&b"application/octet-stream"[..]),
      etag: Some(Box::from(&b"\"x\""[..])),
      last_modified_unix: None,
      extra_headers: Vec::new(),
      body: Body::Pull {
        length: Some(u64::try_from(length).unwrap()),
      },
      seekable: true,
    },
    octets: (0..length)
      .map(|i| u8::try_from((i * 7 + 3) % 251).unwrap())
      .collect(),
    reads: Reads::AtOnce,
  }
}
