#!/usr/bin/env bash
#
# ci/against_main/run.sh <graphql|graphqlx> [<revision>]
#
# Asks the syntactic productions of this tree and of <revision>, `origin/main` if it is not named, the
# same questions, and compares every answer: the tree, or the errors with their kind, place, number
# and order, what the emitter was told, and what is read next. `compare.py` lists the differences that
# are meant, and anything else fails.
#
# The questions are each production over the corpus, over its texts with a token left out, doubled or
# exchanged, over cut texts, over every short text of some pieces, and under limits.
set -euo pipefail

dialect="${1:?graphql or graphqlx}"
revision="$(git rev-parse --verify "${2:-origin/main}^{commit}")"
here="$(cd "$(dirname "$0")" && pwd)"
root="$(git -C "$here" rev-parse --show-toplevel)"
work="${AGAINST_MAIN_WORK:-$(mktemp -d)}/$dialect"
mkdir -p "$work/main"
git -C "$root" archive "$revision" | tar -xmf - -C "$work/main"

case "$dialect" in
  graphql) pattern='\.graphqls?$' ;;
  graphqlx) pattern='\.graphqlx$' ;;
  *) echo "no such dialect: $dialect" >&2 && exit 2 ;;
esac
# The texts of <revision>, so that both sides read the same whatever this tree adds.
git -C "$root" ls-tree -r --name-only "$revision" | grep -E "$pattern" | LC_ALL=C sort > "$work/texts"

for side in before after; do
  smear="$root"
  [ "$side" = after ] || smear="$work/main"
  mkdir -p "$work/$side/src"
  cp "$here/$dialect/$side.rs" "$work/$side/src/main.rs"
  cp "$here/$dialect/questions.rs" "$work/$side/src/questions.rs"
  cat > "$work/$side/Cargo.toml" <<MANIFEST
[package]
name = "answers-$side"
version = "0.0.0"
edition = "2024"
publish = false

[workspace]

[dependencies]
smear-parser = { path = "$smear/smear-parser", features = ["std", "$dialect"] }
MANIFEST
  CARGO_TARGET_DIR="$work/target-$side" cargo build --release --manifest-path "$work/$side/Cargo.toml"
done
for side in before after; do
  (cd "$work/main" && tr '\n' '\0' < "$work/texts" | xargs -0 "$work/target-$side/release/answers-$side" "$work/$side.out")
done
python3 "$here/compare.py" "$work/before.out" "$work/after.out"
