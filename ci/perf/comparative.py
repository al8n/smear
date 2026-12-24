#!/usr/bin/env python3
"""Read smear's parsers against the other Rust GraphQL parsers, and write the tables.

`.github/workflows/comparative.yml` builds `smear`'s `comparative_count` and `comparative_memory`
bench targets twice, without and with `rowan_0_17` (the AST parsers, then the lossless pair), and
hands the binaries here. `smear/benches/comparative/parsers/mod.rs` says what each parser does and
leaves out. Three readings of every parser over every text it accepts:

  instructions  callgrind over the count binary's `--only` mode, by `icount.py`'s own runs and
                arithmetic: (Ir(3n) - Ir(n)) / 2n, one build against another on one machine
  time          the count binary's `--time` mode, which interleaves the pairs round by round
  memory        the memory binary: peak bytes and allocations of one parse, and the definitions
                and fields each result holds

Every table gives smear's reading as it is and each other parser as a multiple of it, and marks a
row smear is not first in. IT INFORMS AND FAILS NOTHING: a reading that could not be taken is shown
as `?`, and the exit status is non-zero only when a binary could not be run at all.

Usage:
    comparative.py --count <bin>... --memory <bin>... --out <dir> [--summary <file>]
                   [--rounds N] [--timeout SECONDS] [--jobs J]

Python 3.9, like the rest of `ci/perf/`.
"""

import argparse
import json
import os
import shutil
import subprocess
import sys

sys.dont_write_bytecode = True
from icount import host_facts, list_rows, per_iteration, run_all  # noqa: E402

SMEAR = ("smear-parser", "smear-lossless")

TITLES = {
  "executable": "Executable documents, to an AST",
  "type_system": "Type-system documents, to an AST",
  "lossless_executable": "Executable documents, lossless tree",
  "lossless_type_system": "Type-system documents, lossless tree",
}


def run(command):
  done = subprocess.run(command, capture_output=True, text=True, timeout=3600)
  if done.returncode != 0:
    sys.stdout.write(done.stdout)
    sys.stderr.write(done.stderr)
    sys.exit(f"::error::{' '.join(command)} exited {done.returncode}")
  return done.stdout


def read_memory(binaries):
  """`(rows, refused)`, keyed by (class, parser, text), in the order the binaries print them."""
  rows, refused = {}, {}
  for binary in binaries:
    for line in run([binary]).splitlines():
      fields = line.split("\t")
      if fields[0] == "row":
        _, kind, parser, text, size, definitions, held, peak, allocations = fields
        rows[(kind, parser, text)] = {
          "bytes": int(size),
          "definitions": int(definitions),
          "fields": None if held == "-" else int(held),
          "peak": int(peak),
          "allocations": int(allocations),
        }
      elif fields[0] == "refused":
        _, kind, parser, text, why = fields
        refused[(kind, parser, text)] = why
  return rows, refused


def read_time(binaries, rounds, rows):
  """Adds `time`, the median, and `spread`, half the middle half's width, in ns and per cent."""
  for binary, listed in binaries:
    for line in run([binary, "--time", "--rounds", str(rounds)]).splitlines():
      name, lower, median, upper = line.split()
      parser, text = name.split("@")
      row = rows.get((listed[name][0], parser, text))
      if row is not None:
        row["time"] = float(median)
        row["spread"] = (float(upper) - float(lower)) / 2 / float(median) * 100.0


def read_counts(binaries, rows, scratch, timeout, jobs):
  """Adds `ir`, instructions per parse, from runs at n, 2n and 3n."""
  tasks = []
  for index, (binary, listed) in enumerate(binaries):
    for name, (_, n, _) in listed.items():
      tasks += [
        (f"build{index}", binary, name, "lo", point, take)
        for take, point in enumerate((n, 2 * n, 3 * n))
      ]
  width = len(str(max(task[4] for task in tasks)))
  results = run_all(tasks, scratch, timeout, False, width, jobs, "")
  for index, (binary, listed) in enumerate(binaries):
    for name, (kind, n, _) in listed.items():
      runs = [
        results[(f"build{index}", binary, name, "lo", point, take)]
        for take, point in enumerate((n, 2 * n, 3 * n))
      ]
      broken = [each["error"] for each in runs if "error" in each]
      reading, problem = (None, broken[0]) if broken else (None, None)
      if not broken:
        reading, _, problem = per_iteration("Ir", [each["totals"] for each in runs], n)
      if problem:
        print(f"::warning::comparative: {name} not counted: {problem}")
      parser, text = name.split("@")
      row = rows.get((kind, parser, text))
      if row is not None:
        row["ir"] = reading


def ordered(keys):
  seen = []
  for key in keys:
    if key not in seen:
      seen.append(key)
  return seen


def table(rows, refused, kind, parsers, texts, key, unit, show):
  """One table of `key` for class `kind`, and the rows smear is not first in."""
  subject = parsers[0]
  lines = [
    f"| text | {subject} ({unit}) | " + " | ".join(parsers[1:]) + " | first |",
    "|---|" + "---:|" * len(parsers) + "---|",
  ]
  behind = []
  for text in texts:
    readings = {
      parser: rows[(kind, parser, text)].get(key)
      for parser in parsers
      if (kind, parser, text) in rows
    }
    ours = readings.get(subject)
    cells = []
    for parser in parsers:
      if (kind, parser, text) in refused:
        cells.append("refused")
        continue
      value = readings.get(parser)
      if value is None:
        cells.append("?")
        continue
      spread = ""
      if key == "time":
        spread = f" ±{rows[(kind, parser, text)]['spread']:.0f}%"
      if parser == subject:
        cells.append(show(value) + spread)
      elif ours:
        cells.append(f"{value / ours:.2f}x{spread}")
      else:
        cells.append(show(value) + spread)
    known = {parser: value for parser, value in readings.items() if value is not None}
    name = text
    if ours is None:
      first = "?"
    else:
      best = min(known, key=known.get)
      if known[best] < ours:
        share = f"{known[best] / ours:.2f}x" if ours else show(known[best])
        first = f"**NOT smear: {best} {share}**"
        name = f"**{text}**"
        behind.append((text, best, share))
      else:
        first = "smear"
    lines.append(f"| {name} | " + " | ".join(cells) + f" | {first} |")
  return lines, behind


def results_table(rows, kind, parsers, texts):
  """What smear's result holds for each text, and every parser whose result holds something else."""
  lines = ["| text | bytes | definitions | fields | parsers that read another number |"]
  lines.append("|---|---:|---:|---:|---|")
  for text in texts:
    ours = rows.get((kind, parsers[0], text))
    if ours is None:
      lines.append(f"| {text} | ? | ? | ? | smear refused it |")
      continue
    other = []
    for parser in parsers[1:]:
      row = rows.get((kind, parser, text))
      if row is None:
        continue
      held = row["fields"]
      if row["definitions"] != ours["definitions"] or held not in (None, ours["fields"]):
        other.append(f"{parser}: {row['definitions']} / {'-' if held is None else held}")
      elif held is None:
        other.append(f"{parser}: fields not given out")
    lines.append(
      f"| {text} | {ours['bytes']:,} | {ours['definitions']:,} | {ours['fields']:,} | "
      f"{'; '.join(other) or 'none'} |"
    )
  return lines


def report(rows, refused, host, rounds):
  measures = (
    ("ir", "Instructions a parse (callgrind)", "Ir", lambda v: f"{v:,.0f}"),
    ("time", f"Time a parse, median of {rounds} interleaved rounds", "ns", lambda v: f"{v:,.0f}"),
    ("peak", "Peak bytes held during one parse and drop", "bytes", lambda v: f"{v:,}"),
    ("allocations", "Allocations in one parse", "count", lambda v: f"{v:,}"),
  )
  keys = list(rows) + list(refused)
  body, headline = [], []
  for kind in ordered(key[0] for key in keys):
    parsers = ordered(key[1] for key in keys if key[0] == kind)
    parsers.sort(key=lambda parser: parser not in SMEAR)
    texts = ordered(key[2] for key in keys if key[0] == kind)
    title = TITLES.get(kind, kind)
    body += [f"### {title}", ""]
    for key, what, unit, show in measures:
      lines, behind = table(rows, refused, kind, parsers, texts, key, unit, show)
      body += [f"#### {what}", ""] + lines + [""]
      read = sum(1 for text in texts if rows.get((kind, parsers[0], text), {}).get(key) is not None)
      headline.append(f"| {title} | {what} | {read - len(behind)} of {read} |")
    body += ["#### What the results hold", ""] + results_table(rows, kind, parsers, texts) + [""]
  if refused:
    body += ["### Refused", "", "| class | parser | text | why |", "|---|---|---|---|"]
    body += [
      f"| {kind} | {parser} | {text} | {why.replace('|', '/')} |"
      for (kind, parser, text), why in refused.items()
    ]
    body.append("")
  head = [
    "## smear against other Rust GraphQL parsers",
    "",
    f"{host['image']}: {host['os']}, {host['arch']}, CPU {host['cpu']}, {host['valgrind']}. "
    "Every parser in one build: `opt-level=3`, `lto=fat`, `codegen-units=1`.",
    "",
    "A multiple under 1.00x is less than smear's. A row smear is not first in is bold. "
    "`smear/benches/comparative/parsers/mod.rs` says what each parser does and leaves out: "
    "`apollo-parser` builds a tree, not an AST. This informs and fails nothing.",
    "",
    "| comparison | reading | smear first in |",
    "|---|---|---:|",
  ]
  return "\n".join(head + headline + [""] + body) + "\n"


def main():
  parser = argparse.ArgumentParser()
  parser.add_argument("--count", action="append", required=True, help="a comparative_count binary")
  parser.add_argument("--memory", action="append", required=True, help="a comparative_memory binary")
  parser.add_argument("--out", required=True)
  parser.add_argument("--summary", help="where the tables are appended")
  parser.add_argument("--rounds", type=int, default=11)
  parser.add_argument("--timeout", type=float, default=1800.0, help="seconds, per callgrind run")
  parser.add_argument("--jobs", type=int, default=0, help="parallel callgrind runs; 0 is one a CPU")
  args = parser.parse_args()

  if shutil.which("valgrind") is None:
    sys.exit("::error::comparative: valgrind is not installed on this host")
  os.makedirs(args.out, exist_ok=True)
  scratch = os.path.join(args.out, "runs")
  os.makedirs(scratch, exist_ok=True)
  outcome = os.path.join(args.out, "outcome")
  jobs = args.jobs if args.jobs > 0 else (os.cpu_count() or 1)

  rows, refused = read_memory(args.memory)
  binaries = [
    (binary, list_rows(binary, f"build{index}", outcome))
    for index, binary in enumerate(args.count)
  ]
  # Time before the counts, so that no callgrind run loads a timed one.
  read_time(binaries, args.rounds, rows)
  read_counts(binaries, rows, scratch, args.timeout, jobs)
  shutil.rmtree(scratch, ignore_errors=True)

  host = host_facts()
  text = report(rows, refused, host, args.rounds)
  print(text)
  with open(os.path.join(args.out, "summary.md"), "w", encoding="utf-8") as handle:
    handle.write(text)
  if args.summary:
    with open(args.summary, "a", encoding="utf-8") as handle:
      handle.write(text)
  with open(os.path.join(args.out, "readings.json"), "w", encoding="utf-8") as handle:
    document = {
      "host": host,
      "rows": [dict(zip(("class", "parser", "text"), key), **row) for key, row in rows.items()],
      "refused": [
        dict(zip(("class", "parser", "text"), key), why=why) for key, why in refused.items()
      ],
    }
    json.dump(document, handle, indent=2)
    handle.write("\n")
  return 0


if __name__ == "__main__":
  sys.exit(main())
