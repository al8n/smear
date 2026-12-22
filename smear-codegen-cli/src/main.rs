//! The `smear-codegen` command.

use std::{io, path::PathBuf, process::ExitCode};

use clap::{Parser, Subcommand};
use smear_codegen_cli::{Command, MANIFEST, run};

/// Writes the Rust that a manifest names from GraphQLx schemas, or checks that what is written is
/// still what they generate.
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
}

fn main() -> ExitCode {
  let arguments = Arguments::parse();
  let command = match arguments.command {
    Subcommands::Generate => Command::Generate,
    Subcommands::Check => Command::Check,
  };
  ExitCode::from(run(
    command,
    &arguments.manifest,
    &mut io::stdout().lock(),
    &mut io::stderr().lock(),
  ))
}
