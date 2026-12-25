//! The `smear-codegen` command.

use std::{
  fs::File,
  io::{self, BufReader},
  path::{Path, PathBuf},
  process::ExitCode,
};

use clap::{Parser, Subcommand};
use smear_codegen_cli::{Command, MANIFEST, explain, run};

/// Writes the Rust and GraphQL files that a manifest names from GraphQLx schemas, or checks that
/// what is written is still what they generate.
#[derive(Parser)]
#[command(name = "smear-codegen", version)]
struct Arguments {
  /// The manifest.
  #[arg(long, global = true, default_value = MANIFEST)]
  manifest: PathBuf,
  #[command(subcommand)]
  command: Subcommands,
}

/// What to do with each output.
#[derive(Subcommand)]
enum Subcommands {
  /// Write every output the manifest names, each file that differs.
  Generate,
  /// Exit with 1 when an output is not what would be written.
  Check,
  /// Say which lines of the schema rustc's errors in generated code come from: reads
  /// `cargo check --message-format=json`.
  Explain {
    /// Read the messages from this file, and not from stdin.
    #[arg(long)]
    messages: Option<PathBuf>,
    /// Where a relative file name of a message is looked for, after the working directory.
    #[arg(long, default_value = ".")]
    root: PathBuf,
  },
}

fn main() -> ExitCode {
  let arguments = Arguments::parse();
  let command = match arguments.command {
    Subcommands::Generate => Command::Generate,
    Subcommands::Check => Command::Check,
    Subcommands::Explain { messages, root } => {
      return ExitCode::from(explained(messages.as_deref(), &root));
    }
  };
  ExitCode::from(run(
    command,
    &arguments.manifest,
    &mut io::stdout().lock(),
    &mut io::stderr().lock(),
  ))
}

/// [`explain`] over the file at `messages`, or stdin.
fn explained(messages: Option<&Path>, root: &Path) -> u8 {
  let (mut out, mut err) = (io::stdout().lock(), io::stderr().lock());
  match messages {
    None => explain(&mut io::stdin().lock(), root, &mut out, &mut err),
    Some(path) => match File::open(path) {
      Ok(file) => explain(&mut BufReader::new(file), root, &mut out, &mut err),
      Err(error) => {
        eprintln!("error: could not read {}: {error}", path.display());
        2
      }
    },
  }
}
