#!/usr/bin/env python3
"""Certifies the downstream frame and prints the legs `ci/downstream.sh` runs.

# What this gate answers, and why nothing inside the workspace can

`smear` re-exports whole member crates. A feature of `smear` therefore gates what it advertises
ONLY where `smear/src/lib.rs` writes the `#[cfg]` itself; where it merely forwards to a member
feature, the `#[cfg]` lives inside the member — and cargo unifies a package's features across the
whole graph, so any other dependency naming that member can switch the capability on.

Every gate in this repository builds THIS workspace, where nothing else requests those member
features. The leak needs a **second requester in a downstream graph**, so it needs a downstream.
`ci/downstream/` is one: its own workspace root, a path dependency on every published crate, no
dev-dependencies, and no smear feature in its manifest.

Measured before the repair, with `smear = { default-features = false, features = ["std",
"parser"] }` and a second dependency on `smear-parser` at its own defaults: `smear::parser::graphqlx`
COMPILED. The same source without the second dependency failed with `unresolved import`. Ten of ten
forwarded pairs behaved that way. The four features `smear` `#[cfg]`s itself — `parser`,
`validator`, `proto`, and `smear-schema/build` behind them — did not.

# The two leg families, and why both are needed

    EQ-POS(member, f)   smear/std, smear/f, member/f          must COMPILE
    EQ-LEAK(member, f)  smear/std,           member/f         must FAIL, on the equivalence assert

An `alloc` pair's EQ-LEAK drops `smear/std` too, so its `smear` has no tier at all; a `std` pair
has none, because every base carries `smear/std`.

EQ is **total over every member feature** but a pure alias (see `ALIAS_VERSION`) — the pair list
comes out of `cargo metadata`, so a feature added to a member without a leg here is an error rather
than a silent gap. It needs no consumer code: the assertion lives in `smear`, so the disagreeing
graph fails to compile on its own.

    CTL(pair)   uses-<pair>, smear/std[, …]                   must FAIL, unresolved path
    POS(pair)   uses-<pair>, smear/std[, …], smear/f          must COMPILE
    LEAK(pair)  uses-<pair>, smear/std[, …], member/f         must FAIL, on the equivalence assert

The path family is smaller — only the pairs with an OBSERVABLE public path or impl — and it is what
makes the EQ family mean something. EQ proves the assertion fires; CTL/POS prove there was a real
capability behind the feature to leak in the first place. Without CTL a `uses-` module that stopped
naming its path would leave POS compiling vacuously forever, which is pql's R5.

# What is deliberately NOT derived, and what checks it

THE FENCE'S SCOPE IS MEMBER FEATURES, and several `smear` features also forward to third-party
ones — `bytes_1` forwards `tokora/bytes_1`, and the `Source for bytes::Bytes` impl is tokora's rather
than `smear-lexer`'s. Measured: a consumer with `smear/bytes_1` off and `tokora/bytes_1` on directly
gets that impl and no assertion fires, because tokora publishes no feature witnesses. It is not a
regression from the split — the same forward is in `origin/feat/proto`'s manifest — but it is the
boundary of what the equivalence can hold, and it is stated rather than implied by a green run.

`PROBES` below is written down: which public path a feature gates is a judgement, and `cargo
metadata` does not carry it. What is derived is its COMPLETENESS in the direction that matters —
C1 requires a `uses-` feature in the fixture for every probe, and C2 requires an EQ leg for every
(member, feature) pair cargo reports. A probe naming a pair that no longer exists is C4.

# Interpreter

Stdlib only, and 3.9-safe — verified on `/usr/bin/python3` 3.9.6. `ci/feature_reachability.py`
checks that: it fails if any gate here imports a floor-bearing stdlib module, `ci/miri_scope.py`
and its `tomllib` being the single recorded exception.

Usage:
  ci/downstream_pairs.py plan <workspace-manifest> <fixture-manifest>   certify, print the legs
  ci/downstream_pairs.py judge <kind> <label> <cargo-json>              judge one failed leg
"""

from __future__ import annotations

import json
import pathlib
import re
import subprocess
import sys

UMBRELLA = "smear"

# Members whose features `smear` forwards. `smear-smoke`, `smear-noatomic` and `source-census` are
# not re-exported by anything and have no features; the planner rejects an unexpected member rather
# than skipping it, so a new layer cannot arrive unnoticed. `smear-compiler` is the one member whose
# features `smear` forwards under names that are not its own: see `EQ_TWIN`.
MEMBERS = ("smear-lexer", "smear-parser", "smear-compiler", "graphql-proto")

# Members that `smear` does not mount: it does not depend on them, so it forwards none of their
# features and asserts none of their witnesses. This is the third kind of member beside the mounted
# (`MEMBERS`) and the featureless (`EXEMPT_MEMBERS` in `ci/feature_reachability.py`). Each entry
# carries the reason it is unmounted, and is checked both ways: `check_unmounted` in
# `ci/feature_reachability.py`, which reads this literal with `read_constant`, refuses an entry for a
# member `smear` depends on, for a name that is no workspace member or has no feature, and for an
# empty reason; the planner's C4 admits an unmounted member's features, and its C6 refuses an entry
# that is mounted. An unmounted member has no pair, no probe and no leg.
UNMOUNTED = {
  "graphql-http-proto": "the GraphQL server machine; the facade mounts it as `smear::http` (design "
  "§17.6) in O2, once the owner decides to publish it, and O2 removes this entry in that commit",
  "smear-reactor": "the async driver of that machine, which is not published either; the facade "
  "does not depend on it, and its features choose a runtime, which no dependent of `smear` has",
}

# THE ONLY ESCAPE FROM BEING ASSERTED IS TO NAME A DIFFERENT TWIN, never to be left out.
#
# This used to be `EQ_EXEMPT`, a table of pairs to SKIP, and it had one entry: `smear-schema/build`,
# excused because "a consumer with `smear-schema/build` on and `smear/validator` off cannot name
# `SchemaBuilder`". That measurement was over PATHS and it was true. `build` also gates
# `impl Diagnose for SchemaError`, and the argument this whole fence rests on is that an impl is not
# namespaced — so the exemption was justified with exactly the evidence the fence had already
# declared insufficient, in the same commit. The gate then honoured it, reported "all 25 pairs", and
# was green over the leak.
#
# So there is no skip. A pair whose umbrella twin is not its namesake declares the twin here; a pair
# with neither is a FINDING. `plan()` asserts the table is total in both directions. A pure alias
# (`ALIAS_VERSION`, below) is not an escape from that: it is not a pair, because it holds no state.
#
# `smear-schema` is part of `smear-compiler` now, and its `build` is the compiler's `graphql`. The
# compiler's `graphql` and `graphqlx` are the two compilers, which `validator` and `analysis` turn
# on; `smear`'s own `graphql` and `graphqlx` are the dialects, which turn on no compiler. The two
# pairs share a name with the umbrella's features and are not their twins, so each is written out:
# an explicit entry wins over a namesake.
EQ_TWIN = {
  ("smear-compiler", "graphql"): "validator",
  ("smear-compiler", "graphqlx"): "analysis",
}

# A PURE ALIAS IS NOT A PAIR. A dependency's feature is versioned — `bytes_1`, `packvec_0_1` —
# and the unversioned name is a feature that does nothing but turn the versioned one on:
# `bytes = ["bytes_1"]`. It carries no state of its own, so there is nothing for a witness to say
# about it: enabling the alias on a member turns its versioned feature on, which is the pair
# asserted and the pair the legs below put into disagreement. An equivalence ON the alias could not
# even hold — `smear/bytes` forwards `smear-lexer/bytes_1` and not `smear-lexer/bytes`, so the
# member's alias reads false under an umbrella alias that reads true.
#
# Derived from the manifest and not listed: an alias is a feature whose whole list is one other
# feature of the same member, spelled as its own name plus a version suffix. The suffix is what keeps
# `smear-compiler`'s `introspection = ["graphql"]` and `smear-parser`'s
# `lossless-coverage = ["rowan_0_17"]` out of it: each is a single forward and each is a capability
# with a witness of its own.
# `ci/feature_reachability.py` carries the same rule over the same suffix and reads this literal to
# check that the two agree.
ALIAS_VERSION = r"_[0-9]+(?:_[0-9]+)*"

# ── BOUND: THE COMPLETENESS OF THIS LIST IS NOT DERIVABLE ───────────────────────────────────
#
# Which public path or impl a feature gates is a JUDGEMENT, and `cargo metadata` does not carry it.
# Nothing here can tell you that a gated path exists with no probe watching it.
#
# What that costs is bounded, and the bound is why the list is allowed to be a judgement at all:
# the EQ family is TOTAL over every member feature cargo reports, so a missing probe costs an
# observable path and never a whole pair — the equivalence for that feature is still asserted and
# still tested. C1 additionally requires each probe to name a real pair and to have a matching
# `uses-` feature in the fixture, so an entry cannot describe nothing.
#
# Stated here rather than only in a report: a bound recorded where nobody meets it is the shape
# that produced two exemption tables whose reasons nobody re-ran.
#
# Each entry is
#   (label, member, feature, extra smear features the path needs, extra fixture features)
# and requires a `uses-<label>` feature in the fixture manifest.
PROBES = (
  ("lexer-graphql", "smear-lexer", "graphql", (), ()),
  ("lexer-graphqlx", "smear-lexer", "graphqlx", (), ()),
  ("lexer-bytes", "smear-lexer", "bytes_1", (), ()),
  ("parser-graphql", "smear-parser", "graphql", ("parser",), ()),
  ("parser-graphqlx", "smear-parser", "graphqlx", ("parser",), ()),
  ("parser-rowan", "smear-parser", "rowan_0_17", ("parser",), ()),
  ("parser-test-support", "smear-parser", "test-support", ("parser", "graphql", "rowan_0_17"), ()),
  # The pair the hand-written exemption removed from the fence, and the reason it matters: it is
  # impl-bearing. Its smear twin is `validator`, not a namesake — `EQ_TWIN` carries that.
  ("compiler-graphql", "smear-compiler", "graphql", ("parser", "graphql"), ()),
  ("schema-introspection", "smear-compiler", "introspection",
   ("parser", "graphql", "validator"), ()),
  ("compiler-introspection", "smear-compiler", "introspection",
   ("parser", "graphql", "validator"), ()),
  # The other pair whose twin is not a namesake, and so one a probe must watch: its control fails
  # on an unresolved import, `smear::analysis` being absent without `smear/analysis`.
  ("compiler-graphqlx", "smear-compiler", "graphqlx", ("parser", "graphqlx"), ()),
)

# The smear features a member's dependency edge needs before that member is in the graph at all.
PRESENCE = {
  "smear-lexer": (),
  "smear-parser": ("parser",),
  "smear-compiler": (),
  "graphql-proto": ("parser", "graphql", "validator", "proto"),
}


def is_alias(features: dict, name: str) -> bool:
  """Whether `name` is a pure alias in `features`, a member's `[features]` table."""
  entries = features.get(name, [])
  return (len(entries) == 1 and entries[0] in features
          and re.fullmatch(re.escape(name) + ALIAS_VERSION, entries[0]) is not None)


def die(message: str) -> None:
  print(f"::error::downstream_pairs: {message}", file=sys.stderr)
  raise SystemExit(1)


def umbrella_closure(meta: dict) -> set[str]:
  """The workspace members `smear` depends on, directly or through another member.

  The closure of `smear`'s normal dependencies, optional ones included, over the workspace's
  members, from one `cargo metadata --no-deps`: each member's declared dependencies are matched by
  package name. A member that a mounted member depends on is in every dependent's graph, so it is
  mounted too, and `UNMOUNTED` may not name it.

  `ci/feature_reachability.py` holds a copy that its selftest plants against. One gate never runs
  another's code, so the two are kept in step by reading them side by side.
  """
  ids = set(meta["workspace_members"])
  members = {p["name"]: p for p in meta["packages"] if p["id"] in ids}
  closure: set[str] = set()
  pending = [UMBRELLA]
  while pending:
    package = members.get(pending.pop())
    if package is None:
      continue
    for dependency in package["dependencies"]:
      if dependency.get("kind") is not None:
        continue
      name = dependency["name"]
      if name in members and name != UMBRELLA and name not in closure:
        closure.add(name)
        pending.append(name)
  return closure


def metadata(manifest: pathlib.Path) -> dict:
  out = subprocess.run(
    ["cargo", "metadata", "--no-deps", "--format-version", "1",
     "--manifest-path", str(manifest)],
    capture_output=True, text=True,
  )
  if out.returncode != 0:
    die(f"cargo metadata failed for {manifest}: {out.stderr.strip()}")
  return json.loads(out.stdout)


def plan(workspace_manifest: pathlib.Path, fixture_manifest: pathlib.Path) -> int:
  ws = metadata(workspace_manifest)
  ids = set(ws["workspace_members"])
  pkgs = {p["name"]: p for p in ws["packages"] if p["id"] in ids}

  if UMBRELLA not in pkgs:
    die(f"no `{UMBRELLA}` in the workspace, so there is no umbrella to check against")
  umbrella_features = set(pkgs[UMBRELLA]["features"])

  missing_members = [m for m in MEMBERS if m not in pkgs]
  if missing_members:
    die(f"MEMBERS names packages the workspace does not have: {missing_members}")

  # C4 — a member that gained public API and is not in MEMBERS would be unchecked. Derived: any
  # workspace member with a `[features]` table other than the umbrella and the three tripwires.
  known = (set(MEMBERS) | set(UNMOUNTED)
           | {UMBRELLA, "smear-smoke", "smear-noatomic", "source-census"})
  unknown = sorted(n for n, p in pkgs.items()
                   if n not in known and [f for f in p["features"] if f != "default"])
  if unknown:
    die(f"workspace members with features that this gate does not know about: {unknown}. "
        f"Add them to MEMBERS, with a probe if they carry a gated public path, or to UNMOUNTED, "
        f"with the reason `smear` does not mount them.")

  # C6 — an UNMOUNTED entry is a member `smear` does not depend on. One that is in MEMBERS, or that
  # `smear` reaches through another member, is in every dependent's graph: its features are
  # forwarded and asserted, and it needs pairs, not an exemption. The closure is a copy of
  # `ci/feature_reachability.py`'s `umbrella_closure`, which is where it is planted.
  closure = umbrella_closure(ws)
  mounted = sorted(n for n in UNMOUNTED if n in MEMBERS or n in closure)
  if mounted:
    die("; ".join(f"`{n}` is mounted; it needs pairs, not an exemption" for n in mounted))

  # C2 — the EQ family, total over cargo's own view of every member feature. Every pair gets a
  # twin; none is skipped. `eq_pairs` carries the twin so a caller cannot re-derive it wrongly.
  eq_pairs = []
  used_twin = set()
  for member in MEMBERS:
    for feature in sorted(f for f in pkgs[member]["features"] if f != "default"):
      if is_alias(pkgs[member]["features"], feature):
        continue
      twin = EQ_TWIN.get((member, feature))
      if twin is not None:
        used_twin.add((member, feature))
      elif feature in umbrella_features:
        twin = feature
      else:
        die(f"`{member}/{feature}` has no `{UMBRELLA}/{feature}` and no EQ_TWIN entry, so this "
            f"gate cannot say what it should be equivalent to. Add the twin — there is no way to "
            f"leave a pair out.")
      if twin not in umbrella_features:
        die(f"EQ_TWIN sends `{member}/{feature}` to `{UMBRELLA}/{twin}`, which does not exist")
      eq_pairs.append((member, feature, twin))
  stale = sorted(set(EQ_TWIN) - used_twin)
  if stale:
    die(f"EQ_TWIN entries that match nothing: {stale}")

  # C1 — every probe names a real pair, and the fixture declares its `uses-` feature.
  fixture = metadata(fixture_manifest)
  fx = next(p for p in fixture["packages"] if p["name"] == "smear-downstream")
  fixture_features = set(fx["features"])
  for label, member, feature, _, _ in PROBES:
    if member not in pkgs or feature not in pkgs[member]["features"]:
      die(f"probe `{label}` names `{member}/{feature}`, which no longer exists")
    if f"uses-{label}" not in fixture_features:
      die(f"probe `{label}` has no `uses-{label}` feature in the fixture manifest")

  # C3 — no dev- or build-dependency in the fixture. `cargo metadata` resolves those and
  # `cargo build` does not, so one would split this plan from what the legs actually build.
  bad = sorted({d["name"] for d in fx["dependencies"] if d["kind"] in ("dev", "build")})
  if bad:
    die(f"the fixture has dev/build dependencies, which the plan cannot see: {bad}")

  # C5 — the fixture enters `smear` with no features of its own. A feature here would be an
  # ambient input to every leg at once, which is the shape of pql's R6.
  entry = next((d for d in fx["dependencies"] if d["name"] == UMBRELLA), None)
  if entry is None:
    die("the fixture does not depend on `smear`")
  if entry.get("features") or entry.get("uses_default_features", True):
    die(f"the fixture's `smear` entry must be `default-features = false` with no features; it is "
        f"features={entry.get('features')} default={entry.get('uses_default_features')}")

  # A member feature can forward to OTHER member features — `smear-compiler/graphql` activates
  # `smear-parser/graphql` — so a leg that enables it alone puts two pairs into disagreement and the
  # build fails on whichever assertion rustc reaches first. That leg would pass a judge looking only
  # for "an equivalence fired", while proving nothing about the pair under test. Measured, on the
  # pair that is now `smear-compiler/graphql`: the leg failed on `smear-lexer/graphql`.
  #
  # So every other pair the closure activates gets its umbrella twin composed into the leg's base,
  # and exactly one disagreement is left. Derived from the members' own `[features]` tables.
  def activated(member: str, feature: str) -> set[tuple[str, str]]:
    seen: set[tuple[str, str]] = set()
    stack = [(member, feature)]
    while stack:
      m, f = stack.pop()
      if (m, f) in seen or m not in pkgs:
        continue
      seen.add((m, f))
      for entry in pkgs[m]["features"].get(f, []):
        if entry.startswith("dep:"):
          continue
        if "/" in entry:
          dep, _, sub = entry.partition("/")
          stack.append((dep.removesuffix("?"), sub))
        else:
          stack.append((m, entry))
    return seen

  twin_of = {(m, f): tw for m, f, tw in eq_pairs}

  legs = []
  for member, feature, twin in eq_pairs:
    base = ["smear/std"] + [f"smear/{f}" for f in PRESENCE[member]]
    # Never the pair's OWN twin: composing it would satisfy the assertion under test and the leg
    # would compile for the wrong reason. A sibling pair sharing this twin therefore disagrees
    # alongside — which is fine, because the judge requires THIS pair to be named in the message.
    for other in sorted(activated(member, feature) - {(member, feature)}):
      other_twin = twin_of.get(other)
      if other_twin and other_twin != twin and f"smear/{other_twin}" not in base:
        base.append(f"smear/{other_twin}")
    legs.append(("EQ-POS", f"{member}/{feature}",
                 ",".join(base + [f"smear/{twin}", f"{member}/{feature}"])))
    # A pair whose base already implies its twin cannot be put into disagreement, so there is no
    # graph to build: a twin among the presence features, or `std`, which every base carries.
    # Recorded rather than skipped in silence.
    if twin in PRESENCE[member] or twin == "std":
      legs.append(("EQ-LEAK-NA", f"{member}/{feature}", ",".join(base)))
    # An `alloc` pair leaks on the base without `smear/std`: the presence features alone, the one
    # graph where the member has `alloc` and `smear` has no tier at all. `smear/std` does not imply
    # `smear/alloc`, so the full base would disagree too; the narrower graph is the one built.
    elif twin == "alloc":
      leak_base = [f for f in base if f != "smear/std"]
      legs.append(("EQ-LEAK", f"{member}/{feature}",
                   ",".join(leak_base + [f"{member}/{feature}"])))
    else:
      legs.append(("EQ-LEAK", f"{member}/{feature}",
                   ",".join(base + [f"{member}/{feature}"])))

  for label, member, feature, extra, fx_extra in PROBES:
    twin = twin_of[(member, feature)]
    base = ["smear/std"] + [f"smear/{f}" for f in extra]
    for other in sorted(activated(member, feature) - {(member, feature)}):
      other_twin = twin_of.get(other)
      if other_twin and other_twin != twin and f"smear/{other_twin}" not in base:
        base.append(f"smear/{other_twin}")
    uses = [f"uses-{label}"] + list(fx_extra)
    legs.append(("CTL", label, ",".join(uses + base)))
    legs.append(("POS", label, ",".join(uses + base + [f"smear/{twin}"])))
    legs.append(("LEAK", label, ",".join(uses + base + [f"{member}/{feature}"])))

  # UNION — every probe at once, with every feature it needs. The only configuration worth
  # linting: the negative legs are SUPPOSED not to compile. The fixture is outside smear's
  # workspace, so `cargo fmt --all` and `cargo clippy --workspace` at the root do not reach it, and
  # a gate this repository's own gates do not check is a gate that rots.
  union_uses = sorted({f"uses-{label}" for label, *_ in PROBES})
  union_smear = sorted({f"smear/{twin_of[(m, f)]}" for _, m, f, _, _ in PROBES}
                       | {f"smear/{f}" for _, _, _, extra, _ in PROBES for f in extra}
                       | {"smear/std"})
  legs.append(("UNION", "all-probes", ",".join(union_uses + union_smear)))

  print(f"certified: {len(eq_pairs)} member features, {len(PROBES)} observable probes, "
        f"{len(EQ_TWIN)} non-namesake twin, {len(legs)} legs", file=sys.stderr)
  for kind, label, features in legs:
    print(f"{kind}\t{label}\t{features}")
  return 0


# The reasons a failing leg is allowed to fail. Anything else means the leg proved something other
# than the property — pql's R6, where "failed for the right reason" was a grep for a token the
# fixture itself supplied.
REASONS = {
  # The equivalence assertion is a `const _: () = { assert!(…) }` in `smear`, so a violating graph
  # fails const evaluation. E0080 alone would accept an unrelated const panic from anywhere in the
  # graph; "disagree" alone would accept ANOTHER pair's assertion firing, which is not a hypothetical
  # — the `build` leg of the schema crate, now `smear-compiler/graphql`, did exactly that before the
  # legs were made to isolate one pair.
  # So the label is required in the message, and the label IS the pair.
  "EQ-LEAK": ("E0080", "@label"),
  "LEAK": ("E0080", "@label"),
  # The control must fail because the CAPABILITY is absent, and rustc spells that four ways
  # depending on where the probe names it: E0432 for a `use`, E0433 for a path in an expression,
  # E0425 for a name in a signature, E0277 for an unsatisfied bound when the item exists but the
  # impl does not. NOT E0080 — a CTL that failed on the equivalence assertion would mean the leg is
  # measuring the fence instead of the capability, which is the whole thing it is a control for.
  "CTL": ("E0432|E0433|E0425|E0599|E0277", None),
}


def judge(kind: str, label: str, json_log: pathlib.Path) -> int:
  if kind not in REASONS:
    die(f"no reason is recorded for a `{kind}` leg, so its failure cannot be judged")
  codes, needle = REASONS[kind]
  # `@label` means "the message must name the pair under test". For a probe leg the label is the
  # probe's name, so the pair is looked up rather than spelled twice.
  if needle == "@label":
    pair = label if "/" in label else None
    if pair is None:
      match = next((f"{m}/{f}" for lbl, m, f, _, _ in PROBES if lbl == label), None)
      if match is None:
        die(f"no pair is known for probe `{label}`, so its failure cannot be attributed")
      pair = match
    needle = f"`{pair}` and `smear/"
  wanted = set(codes.split("|"))
  seen_codes: set[str] = set()
  text = []
  for line in json_log.read_text().splitlines():
    try:
      msg = json.loads(line)
    except json.JSONDecodeError:
      continue
    if msg.get("reason") != "compiler-message":
      continue
    m = msg.get("message", {})
    code = (m.get("code") or {}).get("code")
    if code:
      seen_codes.add(code)
    if m.get("level") == "error":
      text.append(m.get("rendered") or m.get("message") or "")
  if not seen_codes & wanted:
    print(f"::error::{kind}({label}) failed, but with {sorted(seen_codes) or 'no error code'} and "
          f"not one of {sorted(wanted)}", file=sys.stderr)
    return 1
  if needle and not any(needle in t for t in text):
    print(f"::error::{kind}({label}) failed with the right code and the wrong message: "
          f"'{needle}' appears nowhere, so this is some other const panic", file=sys.stderr)
    return 1
  return 0


def main() -> int:
  if len(sys.argv) >= 2 and sys.argv[1] == "plan":
    if len(sys.argv) != 4:
      die("plan takes <workspace-manifest> <fixture-manifest>")
    return plan(pathlib.Path(sys.argv[2]), pathlib.Path(sys.argv[3]))
  if len(sys.argv) >= 2 and sys.argv[1] == "judge":
    if len(sys.argv) != 5:
      die("judge takes <kind> <label> <cargo-json>")
    return judge(sys.argv[2], sys.argv[3], pathlib.Path(sys.argv[4]))
  die("usage: downstream_pairs.py plan <workspace> <fixture> | judge <kind> <label> <json>")
  return 1


if __name__ == "__main__":
  sys.exit(main())
