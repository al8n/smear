#!/usr/bin/env python3
"""Verify every GraphQLx lowering plant patch against the lowering test suite.

Runs baseline control tests first, then for each patch in
`ci/verify_lowering_plants/patches/`:
  1. applies the patch with `git apply`;
  2. compiles the targeted test binary with `-Dwarnings` (`cargo test --no-run`);
  3. runs the targeted lowering tests and verifies they exit non-zero with
     `test result: FAILED` and at least one failing test;
  4. reverts the working tree cleanly in a `finally` block.

Prints a Markdown verdict table to stdout and appends it to
`$GITHUB_STEP_SUMMARY` when set. Exits non-zero if baseline controls fail or
if any patch fails to apply, fails to compile warning-free, or goes uncaught.
"""

from __future__ import annotations

import os
import pathlib
import re
import subprocess
import sys
import time
from dataclasses import dataclass

ROOT = pathlib.Path(__file__).resolve().parents[2]
PATCH_DIR = pathlib.Path(__file__).resolve().parent / "patches"
EXPECTED_PATCH_COUNT = 23

RUSTFLAGS_VALUE = "-Dwarnings -C debuginfo=0 -C codegen-units=16"

BASELINE_CONTROLS: list[tuple[str, list[str]]] = [
    (
        "smear-compiler::graphqlx::lowered::tests",
        [
            "cargo",
            "test",
            "--color",
            "never",
            "-p",
            "smear-compiler",
            "--no-default-features",
            "--features",
            "std,graphql,graphqlx",
            "--lib",
            "graphqlx::lowered::tests",
        ],
    ),
    (
        "smear::analysis_lowering",
        [
            "cargo",
            "test",
            "--color",
            "never",
            "-p",
            "smear",
            "--no-default-features",
            "--features",
            "std,analysis,proto",
            "--test",
            "analysis_lowering",
        ],
    ),
    (
        "smear::analysis_lowering_defaults",
        [
            "cargo",
            "test",
            "--color",
            "never",
            "-p",
            "smear",
            "--no-default-features",
            "--features",
            "std,analysis,proto",
            "--test",
            "analysis_lowering_defaults",
        ],
    ),
]

PLANT_BUILD_CMD = [
    "cargo",
    "test",
    "--color",
    "never",
    "-p",
    "smear",
    "--no-default-features",
    "--features",
    "std,analysis,proto",
    "--test",
    "analysis_lowering_defaults",
    "--no-run",
]

PLANT_RUN_CMD = [
    "cargo",
    "test",
    "--color",
    "never",
    "-p",
    "smear",
    "--no-default-features",
    "--features",
    "std,analysis,proto",
    "--test",
    "analysis_lowering_defaults",
    "--",
    "--skip",
    "corpora::",
    "--test-threads=1",
    "--nocapture",
]

RUNNING_RE = re.compile(r"^running (\d+) tests?$", re.MULTILINE)
FAILED_TEST_RE = re.compile(r"^test (\S+) \.\.\. FAILED$", re.MULTILINE)
PANIC_HEADER_RE = re.compile(
    r"^thread '([^']+)'(?:\s+\(\d+\))?\s+panicked at ([^:\n]+:\d+:\d+):$"
)
PATCH_TARGET_RE = re.compile(r"^\+\+\+ b/(.+)$", re.MULTILINE)


@dataclass
class ControlResult:
    name: str
    passed: bool
    test_count: int
    returncode: int


@dataclass
class PlantResult:
    index: int
    patch: str
    applies: bool
    compiles: bool
    caught: bool
    failing_tests: list[str]
    assertion: str
    note: str = ""

    @property
    def ok(self) -> bool:
        return self.applies and self.compiles and self.caught


def cargo_env(*, backtrace: str) -> dict[str, str]:
    env = os.environ.copy()
    env["RUSTFLAGS"] = RUSTFLAGS_VALUE
    env["CARGO_TERM_COLOR"] = "never"
    env["RUST_BACKTRACE"] = backtrace
    return env


def run_cmd(
    cmd: list[str], *, env: dict[str, str] | None = None
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=ROOT,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        check=False,
    )


def git_status_porcelain() -> str:
    res = subprocess.run(
        ["git", "status", "--porcelain"],
        cwd=ROOT,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        check=True,
    )
    return res.stdout.strip()


def require_clean_tree(context: str) -> None:
    dirty = git_status_porcelain()
    if dirty:
        raise RuntimeError(f"working tree is not clean ({context}):\n{dirty}")


def revert_tree() -> None:
    res = subprocess.run(
        ["git", "checkout", "--", "."],
        cwd=ROOT,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        check=False,
    )
    if res.returncode != 0:
        raise RuntimeError(f"`git checkout -- .` failed:\n{res.stdout}")
    require_clean_tree("after revert")


def count_tests_run(output: str) -> int:
    return sum(int(match.group(1)) for match in RUNNING_RE.finditer(output))


def extract_failing_tests(output: str) -> list[str]:
    seen: set[str] = set()
    ordered: list[str] = []
    for match in FAILED_TEST_RE.finditer(output):
        name = match.group(1)
        if name not in seen:
            seen.add(name)
            ordered.append(name)
    return ordered


def extract_first_assertion(output: str) -> str:
    lines = output.splitlines()
    for idx, line in enumerate(lines):
        match = PANIC_HEADER_RE.match(line.strip())
        if match:
            location = match.group(2)
            details: list[str] = []
            for follow in lines[idx + 1 : idx + 6]:
                stripped = follow.strip()
                if not stripped or stripped.startswith("note: run with"):
                    break
                details.append(stripped)
            summary = " ".join(details) if details else location
            return f"{location}: {summary}"
    for line in lines:
        stripped = line.strip()
        if "panicked at" in stripped or "assertion" in stripped:
            return stripped
    return ""


def md_cell(text: str, *, limit: int = 160) -> str:
    collapsed = re.sub(r"\s+", " ", text).strip()
    if len(collapsed) > limit:
        collapsed = collapsed[: limit - 3] + "..."
    return collapsed.replace("|", "\\|")


def patch_targets(patch_path: pathlib.Path) -> list[pathlib.Path]:
    text = patch_path.read_text(encoding="utf-8")
    return [ROOT / match.group(1).strip() for match in PATCH_TARGET_RE.finditer(text)]


def run_baseline_controls() -> list[ControlResult]:
    print("=== Baseline Controls ===", flush=True)
    env = cargo_env(backtrace="1")
    results: list[ControlResult] = []
    for name, cmd in BASELINE_CONTROLS:
        print(f"\n--- Control: {name} ---", flush=True)
        res = run_cmd(cmd, env=env)
        ran = count_tests_run(res.stdout)
        passed = res.returncode == 0 and ran > 0 and "test result: ok." in res.stdout
        print(
            f"Control {name}: exit={res.returncode}, tests={ran}, passed={passed}",
            flush=True,
        )
        if not passed:
            print(res.stdout, flush=True)
        results.append(
            ControlResult(
                name=name,
                passed=passed,
                test_count=ran,
                returncode=res.returncode,
            )
        )
    return results


def verify_patch(index: int, patch_path: pathlib.Path) -> PlantResult:
    name = patch_path.name
    print(f"\n=== [{index:02d}] {name} ===", flush=True)
    require_clean_tree(f"before {name}")

    targets = patch_targets(patch_path)
    before_mtimes = {
        path: path.stat().st_mtime_ns for path in targets if path.exists()
    }

    applies = False
    compiles = False
    caught = False
    failing_tests: list[str] = []
    assertion = ""
    note = ""

    try:
        apply_res = run_cmd(["git", "apply", str(patch_path)])
        if apply_res.returncode != 0:
            note = f"git apply failed: {apply_res.stdout.strip()}"
            print(note, flush=True)
            return PlantResult(
                index=index,
                patch=name,
                applies=False,
                compiles=False,
                caught=False,
                failing_tests=[],
                assertion="",
                note=note,
            )
        applies = True

        # Ensure mtime advances strictly past the pre-apply stamp so Cargo always
        # recompiles the patched files even on coarse filesystem timestamps.
        for path, old_ns in before_mtimes.items():
            if path.exists() and path.stat().st_mtime_ns <= old_ns:
                time.sleep(0.02)
                os.utime(path, None)

        env = cargo_env(backtrace="0")
        build_res = run_cmd(PLANT_BUILD_CMD, env=env)
        if build_res.returncode != 0:
            note = "compile failed under -Dwarnings"
            print(f"{name}: {note}", flush=True)
            print(build_res.stdout, flush=True)
            return PlantResult(
                index=index,
                patch=name,
                applies=True,
                compiles=False,
                caught=False,
                failing_tests=[],
                assertion="",
                note=note,
            )
        compiles = True

        test_res = run_cmd(PLANT_RUN_CMD, env=env)
        ran = count_tests_run(test_res.stdout)
        has_failed = "test result: FAILED." in test_res.stdout
        failing_tests = extract_failing_tests(test_res.stdout)
        assertion = extract_first_assertion(test_res.stdout)
        caught = (
            test_res.returncode != 0
            and ran > 0
            and has_failed
            and len(failing_tests) > 0
        )
        print(
            f"{name}: exit={test_res.returncode}, ran={ran}, caught={caught}, "
            f"failing={failing_tests}",
            flush=True,
        )
        if assertion:
            print(f"  first panic: {assertion}", flush=True)
        if not caught:
            note = f"uncaught (exit={test_res.returncode}, ran={ran})"
            print(test_res.stdout, flush=True)

        return PlantResult(
            index=index,
            patch=name,
            applies=applies,
            compiles=compiles,
            caught=caught,
            failing_tests=failing_tests,
            assertion=assertion,
            note=note,
        )
    finally:
        revert_tree()


def render_summary(
    controls: list[ControlResult], results: list[PlantResult]
) -> str:
    lines: list[str] = []
    lines.append("## GraphQLx Lowering Plant Verification")
    lines.append("")
    lines.append("### Baseline Controls (`RUSTFLAGS=\"-Dwarnings\"`)")
    lines.append("")
    lines.append("| Control | Tests | Exit | Verdict |")
    lines.append("|---|---:|---:|---|")
    for ctrl in controls:
        verdict = "PASS" if ctrl.passed else "FAIL"
        lines.append(
            f"| `{ctrl.name}` | {ctrl.test_count} | {ctrl.returncode} | {verdict} |"
        )
    lines.append("")
    lines.append("### Plant Patches (`01`..`23`)")
    lines.append("")
    lines.append(
        "| # | Patch | Applies | Compiles (`-Dwarnings`) | Caught? | Failing Test(s) | First Panic / Assertion |"
    )
    lines.append("|---:|---|---|---|---|---|---|")
    for row in results:
        applies = "yes" if row.applies else "FAIL"
        compiles = "yes" if row.compiles else ("FAIL" if row.applies else "-")
        caught = "yes" if row.caught else ("NO" if row.compiles else "-")
        tests_str = (
            ", ".join(f"`{test}`" for test in row.failing_tests)
            if row.failing_tests
            else (md_cell(row.note) if row.note else "-")
        )
        assertion_str = md_cell(row.assertion) if row.assertion else "-"
        lines.append(
            f"| {row.index} | `{row.patch}` | {applies} | {compiles} | {caught} | {tests_str} | {assertion_str} |"
        )
    applied_ok = sum(1 for row in results if row.applies)
    compiled_ok = sum(1 for row in results if row.compiles)
    caught_ok = sum(1 for row in results if row.caught)
    lines.append("")
    lines.append(
        f"**Totals:** {applied_ok}/{len(results)} applied, "
        f"{compiled_ok}/{len(results)} compiled (`-Dwarnings`), "
        f"{caught_ok}/{len(results)} caught."
    )
    lines.append("")
    return "\n".join(lines)


def main() -> int:
    require_clean_tree("at startup")

    patches = sorted(PATCH_DIR.glob("*.patch"))
    if len(patches) != EXPECTED_PATCH_COUNT:
        print(
            f"ERROR: expected {EXPECTED_PATCH_COUNT} patches in {PATCH_DIR}, "
            f"found {len(patches)}",
            file=sys.stderr,
        )
        return 1

    controls = run_baseline_controls()
    if not all(ctrl.passed for ctrl in controls):
        summary = render_summary(controls, [])
        print("\n" + summary, flush=True)
        step_summary = os.environ.get("GITHUB_STEP_SUMMARY")
        if step_summary:
            with open(step_summary, "a", encoding="utf-8") as handle:
                handle.write(summary)
        return 1

    results: list[PlantResult] = []
    for idx, patch_path in enumerate(patches, start=1):
        results.append(verify_patch(idx, patch_path))

    summary = render_summary(controls, results)
    print("\n" + summary, flush=True)
    step_summary = os.environ.get("GITHUB_STEP_SUMMARY")
    if step_summary:
        with open(step_summary, "a", encoding="utf-8") as handle:
            handle.write(summary)

    return 0 if all(row.ok for row in results) else 1


if __name__ == "__main__":
    raise SystemExit(main())
