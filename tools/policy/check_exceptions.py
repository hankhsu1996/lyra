#!/usr/bin/env python3
"""Check exception policy compliance.

Rules:
  E001: No std::runtime_error or std::logic_error
  E002: No catch(...) except at the entry point
  E003: No throw except InternalError (a compiler-invariant violation),
        SimulationError (a failure of the simulated design), the runtime's
        control effect, or a counting build's allocation failing; rethrow
        'throw;' also banned outside the entry point
  E004: No assert() or <cassert>/<assert.h> (use InternalError for invariants)
  E005: Bug report messages only in internal_error.hpp (prevents duplicates)

Usage:
  python3 tools/policy/check_exceptions.py                          # All files
  python3 tools/policy/check_exceptions.py --diff-base origin/main  # Changed files
  python3 tools/policy/check_exceptions.py --staged                 # Staged files
"""

import argparse
import re
import subprocess
import sys
from pathlib import Path

INCLUDE_PATHS = ("src/lyra", "include/lyra")
# The one place a catch-all belongs is where an escaped throw would otherwise
# abort the process: the command's own top frame, which turns anything reaching
# it into an exit status and a message. Naming that directory is what keeps the
# allowance from spreading, and it moves when the entry point moves -- so what
# decides this list is which file holds `main`, not what a directory is called.
CATCH_ALL_ALLOWLIST = ("src/lyra/cli",)
# E003 governs the error channel. A control effect is not an error: leaving a
# disabled scope (LRM 9.6.2) raises one, and the region owning that scope
# consumes it. It travels by the same mechanism an exception does but reports
# no failure, so it is admitted -- confined to the one runtime translation unit
# that raises it, and named explicitly so no other type rides the allowance --
# which means every throw of it spells the type out, re-raise included.
#
# That file also tells the effect apart from a fault for the rest of the
# runtime, which needs the two constructs E002 and the rethrow rule otherwise
# ban: re-raising into a handler is the only way to read the type of an
# exception already in flight, and the catch-all beside it is what carries a
# fault back out. Both are confined to the same file for the same reason.
CONTROL_EFFECT_ALLOWLIST = ("src/lyra/runtime/cancellation.cpp",)
# The allocation functions a program built to count its run links in place of
# the C++ library's fail as the language defines a throwing allocation function
# to, by `std::bad_alloc` ([new.delete.single]), which is what the C++
# library's own raise in every other build; no error Lyra reports could be
# built there, since building its message allocates. The allocator the counting
# keeps its own records with, off what it counts, fails the same way, as the
# C++ library's allocator does ([allocator.members]). Confined to those two
# files, by name.
ALLOCATION_FAILURE_ALLOWLIST = (
    "src/lyra/runtime/counted_allocation.cpp",
    "include/lyra/runtime/run_work.hpp",
)
RE_ALLOCATION_FAILURE = re.compile(r'^std::bad_alloc\(\)$')
FULL_ALLOWLIST = frozenset({
    "include/lyra/base/internal_error.hpp",
    "src/lyra/base/internal_error.cpp",
    "include/lyra/base/simulation_error.hpp",
    "src/lyra/base/simulation_error.cpp",
})
EXTENSIONS = frozenset({".cpp", ".hpp", ".cc", ".cxx",
                       ".h", ".hh", ".hxx", ".inl", ".ipp"})

# Compiled patterns
RE_BLOCK_COMMENT = re.compile(r'/\*.*?\*/', re.DOTALL)
RE_LINE_COMMENT = re.compile(r'//[^\n]*')
RE_STRING_LITERAL = re.compile(r'"(?:[^"\\]|\\.)*"')
RE_RAW_STRING = re.compile(r'R"([^(]*)\(.*?\)\1"', re.DOTALL)
RE_CHAR_LITERAL = re.compile(r"'(?:[^'\\]|\\.)*'")

RE_BANNED_EXCEPTION = re.compile(r'\bstd::(runtime_error|logic_error)\b')
RE_CATCH_ALL = re.compile(r'\bcatch\s*\(\s*\.\.\.\s*\)', re.DOTALL)
RE_THROW_STMT = re.compile(r'\bthrow\s+([^;]+);', re.DOTALL)
RE_RETHROW = re.compile(r'\bthrow\s*;')
RE_INTERNAL_ERROR = re.compile(r'\b(support::)?InternalError\b')
RE_SIMULATION_ERROR = re.compile(r'\bSimulationError\b')
RE_CONTROL_EFFECT = re.compile(r'\b(runtime::)?ControlEffect\b')
RE_ASSERT_CALL = re.compile(r'\bassert\s*\(')
RE_CASSERT_INCLUDE = re.compile(r'^\s*#\s*include\s*<\s*cassert\s*>', re.MULTILINE)
RE_ASSERT_H_INCLUDE = re.compile(r'^\s*#\s*include\s*<\s*assert\.h\s*>', re.MULTILINE)
# Match bug report phrases inside string literals only (single line)
RE_BUG_REPORT_STRING = re.compile(r'"[^"\n]*(?:Please report|This is a bug|github\.com/[^/]+/lyra/issues)[^"\n]*"')

# Files allowed to contain bug report messages
BUG_REPORT_ALLOWLIST = frozenset({"include/lyra/base/internal_error.hpp"})


def run_git(repo_root: Path, args: list[str]) -> list[str]:
    """Run one git command against `repo_root`, returning its output lines.

    The working directory is given rather than inherited. A run launched from
    another checkout would otherwise answer about that one, and such an answer
    is indistinguishable from a correct one: it carries a real file count.
    """
    result = subprocess.run(
        ["git"] + args,
        capture_output=True, text=True, check=True, cwd=repo_root
    )
    return [f for f in result.stdout.strip().split("\n") if f]


def changed_files(repo_root: Path, base: str) -> list[str]:
    """Files differing from `base`, including ones git does not track yet.

    `git diff` reports nothing for a file git has never seen, so without the
    second listing a run over work in progress answers about the tracked half
    in the same words it uses for a whole clean tree.
    """
    return run_git(
        repo_root, ["diff", "--name-only", "--diff-filter=ACMRT", base]
    ) + run_git(repo_root, ["ls-files", "--others", "--exclude-standard"])


def normalize_path(filepath: Path, repo_root: Path) -> str:
    """Normalize to repo-relative POSIX path."""
    try:
        resolved = filepath.resolve()
        return resolved.relative_to(repo_root.resolve()).as_posix()
    except ValueError:
        return filepath.as_posix()


def get_all_files(repo_root: Path) -> list[str]:
    """Get all C++ files in include paths (single scan)."""
    files = []
    for include_path in INCLUDE_PATHS:
        path = repo_root / include_path
        if path.exists():
            for f in path.rglob("*"):
                if f.is_file() and f.suffix in EXTENSIONS:
                    files.append(normalize_path(f, repo_root))
    return files


def strip_comments_and_strings(content: str) -> str:
    """Remove comments, strings, and char literals to reduce false positives."""
    # Order matters: raw strings before regular strings
    content = RE_RAW_STRING.sub('""', content)
    content = RE_BLOCK_COMMENT.sub(' ', content)
    content = RE_LINE_COMMENT.sub(' ', content)
    content = RE_STRING_LITERAL.sub('""', content)
    content = RE_CHAR_LITERAL.sub("' '", content)
    return content


def offset_to_line(content: str, offset: int) -> int:
    """Convert character offset to 1-based line number."""
    return content[:offset].count('\n') + 1


def check_file(filepath: str, repo_root: Path) -> list[str]:
    """Check a single file for policy violations."""
    errors = []
    full_path = repo_root / filepath
    at_entry_point = any(filepath.startswith(a) for a in CATCH_ALL_ALLOWLIST)
    raises_control_effect = any(
        filepath.startswith(a) for a in CONTROL_EFFECT_ALLOWLIST)
    raises_allocation_failure = filepath in ALLOCATION_FAILURE_ALLOWLIST

    try:
        original = full_path.read_text(encoding="utf-8", errors="replace")
    except OSError as e:
        return [f"{filepath}: failed to read: {e}"]

    content = strip_comments_and_strings(original)

    # E001: No std::runtime_error or std::logic_error
    for match in RE_BANNED_EXCEPTION.finditer(content):
        line = offset_to_line(original, match.start())
        errors.append(
            f"{filepath}:{line}: E001 std::{match.group(1)} is banned")

    # E002: No catch(...) except at the entry point
    if not at_entry_point and not raises_control_effect:
        for match in RE_CATCH_ALL.finditer(content):
            line = offset_to_line(original, match.start())
            errors.append(
                f"{filepath}:{line}: "
                "E002 catch(...) banned outside the entry point")

    # E003: No throw except InternalError, SimulationError, the runtime's
    # control effect, or a counting build's allocation failing
    for match in RE_THROW_STMT.finditer(content):
        thrown_expr = match.group(1).strip()
        if RE_INTERNAL_ERROR.search(thrown_expr):
            continue
        if RE_SIMULATION_ERROR.search(thrown_expr):
            continue
        if raises_control_effect and RE_CONTROL_EFFECT.search(thrown_expr):
            continue
        if raises_allocation_failure and RE_ALLOCATION_FAILURE.match(
                thrown_expr):
            continue
        line = offset_to_line(original, match.start())
        snippet = thrown_expr.replace('\n', ' ')[:40]
        if len(thrown_expr) > 40:
            snippet += "..."
        errors.append(
            f"{filepath}:{line}: E003 throw {snippet} - "
            "use InternalError or SimulationError")

    # E003: Rethrow 'throw;' also banned outside the entry point
    if not at_entry_point and not raises_control_effect:
        for match in RE_RETHROW.finditer(content):
            line = offset_to_line(original, match.start())
            errors.append(
                f"{filepath}:{line}: "
                "E003 rethrow banned outside the entry point")

    # E004: No assert() or <cassert>/<assert.h>
    for match in RE_ASSERT_CALL.finditer(content):
        line = offset_to_line(original, match.start())
        errors.append(
            f"{filepath}:{line}: E004 assert() banned - use InternalError")

    for match in RE_CASSERT_INCLUDE.finditer(content):
        line = offset_to_line(original, match.start())
        errors.append(
            f"{filepath}:{line}: E004 <cassert> banned - use InternalError")

    for match in RE_ASSERT_H_INCLUDE.finditer(content):
        line = offset_to_line(original, match.start())
        errors.append(
            f"{filepath}:{line}: E004 <assert.h> banned - use InternalError")

    # E005: Bug report messages only in internal_error.hpp
    # Only check string literals (comments are OK)
    if filepath not in BUG_REPORT_ALLOWLIST:
        for match in RE_BUG_REPORT_STRING.finditer(original):
            line = offset_to_line(original, match.start())
            snippet = match.group(0)[:40]
            if len(match.group(0)) > 40:
                snippet += "..."
            errors.append(
                f"{filepath}:{line}: E005 bug report message belongs in internal_error.hpp: {snippet}")

    return errors


def main() -> int:
    parser = argparse.ArgumentParser(description="Check exception policy")
    parser.add_argument(
        "--diff-base", help="Check files changed since git ref")
    parser.add_argument("--staged", action="store_true",
                        help="Check staged files")
    args = parser.parse_args()

    repo_root = Path(__file__).resolve().parent.parent.parent

    if args.staged:
        files = run_git(
            repo_root,
            ["diff", "--name-only", "--diff-filter=ACMRT", "--cached"],
        )
    elif args.diff_base:
        files = changed_files(repo_root, args.diff_base)
    else:
        files = get_all_files(repo_root)

    # Filter to relevant paths/extensions, exclude allowlisted
    files = [
        f for f in files
        if any(f.startswith(inc) for inc in INCLUDE_PATHS)
        and Path(f).suffix in EXTENSIONS
        and f not in FULL_ALLOWLIST
    ]

    if not files:
        print("No files to check")
        return 0

    all_errors = []
    for filepath in sorted(set(files)):
        if (repo_root / filepath).exists():
            all_errors.extend(check_file(filepath, repo_root))

    if all_errors:
        print("Exception policy violations:\n")
        for error in all_errors:
            print(f"  {error}")
        print(f"\nTotal: {len(all_errors)} violations")
        print("\nRules:")
        print("  E001: Use std::expected<T, Diagnostic> instead of std exceptions")
        print("  E002: catch(...) allowed only in "
              f"{', '.join(a + '/' for a in CATCH_ALL_ALLOWLIST)}")
        print("  E003: Only throw InternalError for compiler bugs, "
              "SimulationError for the design's failures, the runtime's "
              "control effect, or a counting build's allocation failure")
        print("  E004: Use InternalError for invariants, not assert()")
        print("  E005: Bug report messages only in internal_error.hpp")
        return 1

    print(f"Checked {len(files)} files, no violations")
    return 0


if __name__ == "__main__":
    sys.exit(main())
