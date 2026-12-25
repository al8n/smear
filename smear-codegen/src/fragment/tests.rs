//! The measurement behind [`FRAME`](super::FRAME) and
//! [`MODULE_FRAME`](crate::print::MODULE_FRAME), and the door's own refusals.

use std::{env, process::Command};

use syn::{Expr, ExprPath, Item, Type, parse_quote};

use super::{LIMIT, Refused, parse};
use crate::keyword;

/// The variable that makes a run of this binary one trial of [`measure_frames`]: `<shape> <depth>
/// <stack bytes>`.
const TRIAL: &str = "SMEAR_CODEGEN_FRAME_TRIAL";

/// Each shape the limit is measured over, as a fragment `depth` levels deep, and what it parses as.
fn shape(name: &str, depth: usize) -> (&'static str, String) {
  let levels = |text: &str| text.repeat(depth);
  match name {
    "unary" => ("expr", format!("{}true", levels("!"))),
    "reference" => ("type", format!("{}u8", levels("&"))),
    "pointer" => ("type", format!("{}u8", levels("*const "))),
    "parentheses" => ("expr", format!("{}x{}", levels("("), levels(")"))),
    "brackets" => ("expr", format!("{}x{}", levels("["), levels("]"))),
    "blocks" => ("expr", format!("{}x{}", levels("{"), levels("}"))),
    "generics" => ("type", format!("{}u8{}", levels("A<"), levels(">"))),
    "path generics" => ("path", format!("a{}{}", levels("::<a"), levels(">"))),
    "closures" => ("expr", format!("{}x", levels("||"))),
    _ => panic!("no shape `{name}`"),
  }
}

/// The shapes, by name: a fragment's, then `modules`, an item printed inside that many modules.
const SHAPES: [&str; 10] = [
  "unary",
  "reference",
  "pointer",
  "parentheses",
  "brackets",
  "blocks",
  "generics",
  "path generics",
  "closures",
  "modules",
];

/// What the pipeline does with the shape `name` at `depth`. For a fragment: syn's parse, the walk
/// for a bare keyword, an item that holds it, its tokens checked for a group with no delimiter, and
/// published through the one boundary, each writer's text lexed back and its tokens compared:
/// prettyplease's, and the layout's, which the boundary falls back to when prettyplease's differs,
/// and which it writes past the deepest depth; `Display`, the boundary's last net; and the drops.
/// The door's limit is passed over, so that a trial can go past it. For `modules`: an item printed
/// inside `depth` modules, past the boundary's own bound.
fn work(name: &str, depth: usize) {
  if name == "modules" {
    let unit: Item = parse_quote!(
      pub struct Unit;
    );
    assert!(crate::print::pretty(&unit, depth).is_some());
    return;
  }
  let (kind, text) = shape(name, depth);
  let text = text.as_str();
  let item: Item = match kind {
    "expr" => {
      let expr: Expr = syn::parse_str(text).expect("an expression");
      let _ = keyword::bare(&expr);
      parse_quote!(pub const _: () = { let _ = #expr; };)
    }
    "type" => {
      let ty: Type = syn::parse_str(text).expect("a type");
      let _ = keyword::bare(&ty);
      parse_quote!(pub type T = #ty;)
    }
    _ => {
      let path: ExprPath = syn::parse_str(text).expect("a path");
      let _ = keyword::bare(&path);
      parse_quote!(pub const _: () = { let _ = #path; };)
    }
  };
  let tokens = quote::ToTokens::to_token_stream(&item);
  assert!(crate::print::unspellable(&tokens).is_none());
  for depth in [3, crate::print::MAX_DEPTH + 1] {
    let printed = crate::print::item(&item, &tokens, depth).expect("a published text");
    assert!(printed.ends_with('\n'));
  }
  assert!(!tokens.to_string().is_empty());
}

/// One trial: the work of `shape` at `depth`, on a thread of `stack` bytes. A stack too small
/// aborts the process, which is how the parent tells.
fn trial(spec: &str) {
  let mut parts = spec.rsplitn(3, ' ');
  let stack: usize = parts
    .next()
    .and_then(|part| part.parse().ok())
    .expect("a stack");
  let depth: usize = parts
    .next()
    .and_then(|part| part.parse().ok())
    .expect("a depth");
  let name = parts.next().expect("a shape").to_owned();
  std::thread::Builder::new()
    .stack_size(stack)
    .spawn(move || work(&name, depth))
    .expect("the thread starts")
    .join()
    .expect("the work ends");
}

/// Whether the work of `name` at `depth` fits in `stack` bytes, run in a child of this binary. A
/// child that fails for any other reason than its stack fails the measurement.
fn fits(name: &str, depth: usize, stack: usize) -> bool {
  let output = Command::new(env::current_exe().expect("this binary"))
    .args([
      "--ignored",
      "--exact",
      "fragment::tests::measure_frames",
      "--test-threads=1",
    ])
    .env(TRIAL, format!("{name} {depth} {stack}"))
    .output()
    .expect("the child runs");
  if output.status.success() {
    return true;
  }
  let stderr = String::from_utf8_lossy(&output.stderr);
  assert!(
    stderr.contains("has overflowed its stack"),
    "{name} at depth {depth} failed otherwise: {stderr}"
  );
  false
}

/// The deepest depth of `name` that fits in `stack` bytes, to a hundredth. Each depth that does not
/// fit is a child that aborts, so the search doubles from below until one fails, then halves the
/// gap.
fn deepest(name: &str, stack: usize) -> usize {
  let mut fits_at = 1;
  assert!(fits(name, fits_at, stack), "{name} does not fit at depth 1");
  let mut fails_at = 2;
  while fits(name, fails_at, stack) {
    fits_at = fails_at;
    fails_at *= 2;
    assert!(fails_at <= 1 << 20, "{name} fits at depth {fits_at}");
  }
  while fails_at - fits_at > (fits_at / 100).max(1) {
    let middle = fits_at + (fails_at - fits_at) / 2;
    if fits(name, middle, stack) {
      fits_at = middle;
    } else {
      fails_at = middle;
    }
  }
  fits_at
}

/// The measurement behind `FRAME` and `MODULE_FRAME`, in the profile it is built in: for each
/// shape, the deepest depth that fits a stack of 4 MiB and of 8 MiB, run in children of this
/// binary, and the bytes one level costs between them. Run it in the debug profile, as a build
/// script compiles:
/// `cargo test -p smear-codegen --lib fragment::tests::measure_frames -- --ignored --nocapture`.
#[test]
#[ignore = "a measurement, run by hand: it prints the bytes each level of each shape costs"]
fn measure_frames() {
  if let Ok(spec) = env::var(TRIAL) {
    trial(&spec);
    return;
  }
  let (small, large) = (4usize << 20, 8usize << 20);
  for name in SHAPES {
    let (at_small, at_large) = (deepest(name, small), deepest(name, large));
    let frame = (large - small) / at_large.saturating_sub(at_small).max(1);
    println!("{name}: depth {at_small} in 4 MiB, {at_large} in 8 MiB: {frame} bytes a level");
  }
}

#[test]
fn the_door_refuses_past_the_limit_and_names_a_bare_keyword() {
  // On the build's stack, which a fragment at the limit is measured against.
  std::thread::Builder::new()
    .stack_size(crate::build::STACK)
    .spawn(|| {
      let at = "!".repeat(LIMIT - 4) + "true";
      assert!(parse::<Expr>(&at).is_ok());
      let over = "!".repeat(LIMIT - 3) + "true";
      assert!(matches!(parse::<Expr>(&over), Err(Refused::TooLong(length)) if length == LIMIT + 1));
      assert!(matches!(parse::<Expr>("1 +"), Err(Refused::Syntax(_))));
      assert!(matches!(parse::<Expr>("gen::x"), Err(Refused::Keyword(_))));
    })
    .expect("the thread starts")
    .join()
    .expect("the checks pass");
}

#[test]
fn a_refusal_says_what_it_refused() {
  let long = Refused::TooLong(LIMIT + 44);
  assert_eq!(
    long.to_string(),
    format!(
      "the fragment holds {} bytes, past the {LIMIT} a Rust fragment may hold",
      LIMIT + 44
    )
  );
  assert!(core::error::Error::source(&long).is_none());
  let keyword = parse::<Type>("&'gen str").unwrap_err();
  assert_eq!(
    keyword.to_string(),
    "it names `gen`, a keyword of Rust 2024: `'gen` names no lifetime there, so give it another \
     name"
  );
  let syntax = parse::<Expr>("1 +").unwrap_err();
  assert!(core::error::Error::source(&syntax).is_some());
}
