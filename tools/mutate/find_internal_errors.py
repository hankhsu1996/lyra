#!/usr/bin/env python3
"""Find programs that make Lyra end in an internal error, by changing test cases.

Whatever text it is given, Lyra builds the design or says why it does not. A
program that ends it in an internal error, a signal or no answer at all is a
defect, whether or not the program is legal.

Each program is an existing case with one or more pieces of its syntax tree
replaced by another piece that can stand there: an expression by an expression,
a data type by a data type, a statement by a statement, an item by an item. The
piece comes from the same file more often than from another, since the names it
holds then mean something. Each distinct failure is kept once, reduced to the
least text that still fails the same way.

A program is made from the seed and its number alone, so a run is repeated by
giving the seed again, over the same cases and with the same pyslang.

Usage:
  python3 tools/mutate/find_internal_errors.py -o <dir> [--stage llvm|cpp|run]
      [--count N] [--seed N] [-j N] [cases...]

Needs pyslang, at the version of the front end MODULE.bazel names.
"""

import argparse
import os
import random
import re
import resource
import signal
import subprocess
import sys
import tempfile
import time
from collections.abc import Iterator
from concurrent.futures import ProcessPoolExecutor
from dataclasses import dataclass
from functools import cache
from pathlib import Path

from pyslang import syntax

REPOSITORY = Path(__file__).resolve().parents[2]
CASES = (REPOSITORY / "conformance/cases", REPOSITORY / "tests/choices")
TOP = re.compile(r"^// @top: (.*)$", re.MULTILINE)

# What each stage asks of Lyra. Each one takes a program further than the one
# before it, and costs more. A built program is of use to no other run, so what
# the build caches goes with it rather than in place of what other builds keep.
STAGES = {
    "llvm": ("dump", "llvm"),
    "cpp": ("emit", "cpp", "-o", "emitted"),
    "run": ("run", "-O", "0", "--cache-dir", "cache"),
}

# A piece is replaced by one of the same family, any of which the grammar takes
# in its place more often than not.
FAMILIES = (
    syntax.ExpressionSyntax,
    syntax.DataTypeSyntax,
    syntax.StatementSyntax,
    syntax.MemberSyntax,
    syntax.PropertyExprSyntax,
    syntax.SequenceExprSyntax,
)

# The signals a process brings on itself by what it does wrong.
CRASHES = (signal.SIGABRT, signal.SIGBUS, signal.SIGFPE, signal.SIGILL, signal.SIGSEGV)

# What one program may take before it is stopped. A changed design may well ask
# for more memory than there is, print without end, or never end.
SECONDS = 60
MEMORY_BYTES = 1 << 30
FILE_BYTES = 128 << 20

# How long one failure is made smaller for. A text that gives no answer takes the
# whole of its time at every step.
REDUCING_SECONDS = 600

# How much of the end of what a program printed is read.
SAID_BYTES = 1 << 20


def bounded() -> None:
    resource.setrlimit(resource.RLIMIT_DATA, (MEMORY_BYTES, MEMORY_BYTES))
    resource.setrlimit(resource.RLIMIT_FSIZE, (FILE_BYTES, FILE_BYTES))
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))


@dataclass(frozen=True)
class Piece:
    """A node of a syntax tree, by where its text stands."""

    family: int
    start: int
    end: int


@dataclass(frozen=True)
class Failure:
    """How a program ended Lyra, and the program."""

    how: str
    said: str
    text: str
    top: str
    made_from: str


def nodes_of(root: syntax.SyntaxNode) -> Iterator[syntax.SyntaxNode]:
    """Every node of a tree, each before the ones below it.

    A tree is as deep as its longest chain of operators, which the interpreter's
    own stack does not hold.
    """
    waiting = [root]
    while waiting:
        node = waiting.pop()
        yield node
        below = [child for child in node if isinstance(child, syntax.SyntaxNode)]
        waiting.extend(reversed(below))


def pieces_of(text: str) -> list[Piece]:
    pieces = []
    for node in nodes_of(syntax.SyntaxTree.fromText(text).root):
        start, end = node.sourceRange.start.offset, node.sourceRange.end.offset
        if not 0 <= start < end <= len(text):
            continue
        for family, kind in enumerate(FAMILIES):
            if isinstance(node, kind):
                pieces.append(Piece(family, start, end))
                break
    return pieces


@cache
def case_of(path: Path) -> tuple[str, str, list[Piece]]:
    """The text of a case, its top, and the pieces it is made of."""
    text = path.read_text()
    top = TOP.search(text)
    return text, top.group(1) if top else "Top", pieces_of(text)


def cases_under(given: Path) -> Iterator[Path]:
    """The cases of a directory, but for those of several files, or the one named."""
    if given.is_file():
        yield given
        return
    for path in given.rglob("main.sv"):
        if len(list(path.parent.iterdir())) == 1:
            yield path


def usable(path: Path) -> bool:
    """Whether a case is a text that a tree says all of.

    A directive stands in no tree, so its text and the tree's part. A design
    that runs a command of the system could run any.
    """
    text = path.read_text()
    return text.isascii() and "`" not in text and "$system" not in text


def mutated(paths: list[Path], seed: int, number: int) -> tuple[str, str, Path]:
    """Program `number` of a run: its text, its top, and the case it began as."""
    choose = random.Random(f"{seed}/{number}")
    path = choose.choice(paths)
    text, top, pieces = case_of(path)
    for _ in range(choose.choice((1, 1, 1, 2, 3))):
        if not pieces:
            break
        replaced = choose.choice(pieces)
        source, _, offered = case_of(
            path if choose.random() < 0.7 else choose.choice(paths)
        )
        fitting = [piece for piece in offered if piece.family == replaced.family]
        if not fitting:
            continue
        put = choose.choice(fitting)
        text = text[: replaced.start] + source[put.start : put.end] + text[replaced.end :]
        pieces = pieces_of(text)
    return text, top, path


def shape_of(said: str) -> str:
    """What an internal error says, without what differs between programs."""
    return re.sub(r"\d+", "N", re.sub(r"'[^']*'|\"[^\"]*\"", "'_'", said))


def ended(lyra: Path, stage: str, text: str, top: str) -> tuple[str, str] | None:
    """How Lyra failed on a program, and what it said, or None where it did not."""
    with tempfile.TemporaryDirectory() as held, tempfile.TemporaryFile() as printed:
        (Path(held) / "main.sv").write_text(text)
        started = subprocess.Popen(
            [lyra, *STAGES[stage], "--top", *top.split(), "main.sv"],
            cwd=held,
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=printed,
            start_new_session=True,
            preexec_fn=bounded,
        )
        try:
            started.wait(SECONDS)
        except subprocess.TimeoutExpired:
            # The whole session, since the program Lyra runs is a process too.
            os.killpg(started.pid, signal.SIGKILL)
            started.wait()
            # A changed design may well run forever, which is its own doing. The
            # stages before ask whether compiling it ends.
            return None if stage == "run" else ("no answer", "")
        printed.seek(max(0, printed.seek(0, os.SEEK_END) - SAID_BYTES))
        said = printed.read().decode(errors="replace")
    lines = said.strip().splitlines()
    for line in lines:
        if "internal error: " in line:
            return shape_of(line.split("internal error: ", 1)[1]), line
    if "needed more stack than the program was started with" in said:
        # The design calls itself without end, and was told so.
        return None
    # A shell states a program a signal ended as 128 and the signal's number.
    ended_by = -started.returncode if started.returncode < 0 else started.returncode - 128
    if ended_by in CRASHES:
        last = shape_of(lines[-1]) if lines else ""
        return f"{signal.Signals(ended_by).name} {last}".strip(), said[-2000:]
    return None


def attempt(
    lyra: Path, stage: str, paths: list[Path], seed: int, number: int
) -> Failure | None:
    text, top, path = mutated(paths, seed, number)
    failed = ended(lyra, stage, text, top)
    if failed is None:
        return None
    made_from = f"{os.path.relpath(path, REPOSITORY)} {seed}/{number}"
    return Failure(*failed, text, top, made_from)


def smaller(text: str) -> Iterator[str]:
    """The texts one step smaller than `text`, the largest steps first."""
    spans = {
        (node.sourceRange.start.offset, node.sourceRange.end.offset)
        for node in nodes_of(syntax.SyntaxTree.fromText(text).root)
    }
    inside = [span for span in spans if 0 <= span[0] < span[1] <= len(text)]
    for start, end in sorted(inside, key=lambda span: span[0] - span[1]):
        yield text[:start] + text[end:]
        for at, to in inside:
            if start <= at and to <= end and to - at < end - start:
                yield text[:start] + text[at:to] + text[end:]


def reduced(lyra: Path, stage: str, failure: Failure) -> Failure:
    text = re.sub(r"\s*//[^\n]*", "", failure.text)
    if (ended(lyra, stage, text, failure.top) or ("", ""))[0] != failure.how:
        text = failure.text
    shrinking = True
    until = time.monotonic() + REDUCING_SECONDS
    while shrinking:
        shrinking = False
        for candidate in smaller(text):
            if time.monotonic() > until:
                break
            failed = ended(lyra, stage, candidate, failure.top)
            if failed is not None and failed[0] == failure.how:
                text, shrinking = candidate, True
                break
    text = re.sub(r"\n\s*\n", "\n", text)
    said = (ended(lyra, stage, text, failure.top) or ("", failure.said))[1]
    return Failure(failure.how, said, text, failure.top, failure.made_from)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("cases", nargs="*", type=Path, default=list(CASES))
    parser.add_argument("-o", "--out", type=Path, required=True)
    parser.add_argument("--lyra", type=Path, default=REPOSITORY / "bazel-bin/lyra")
    parser.add_argument("--stage", choices=STAGES, default="llvm")
    parser.add_argument("--count", type=int, default=10000)
    parser.add_argument("--seed", type=int, default=1)
    parser.add_argument("-j", "--jobs", type=int, default=2)
    asked = parser.parse_args()

    lyra = asked.lyra.resolve()
    paths = sorted(
        path.resolve()
        for given in asked.cases
        for path in cases_under(given)
        if usable(path)
    )
    if not paths:
        sys.exit("no case there can be changed")
    asked.out.mkdir(parents=True, exist_ok=True)

    found: dict[str, int] = {}
    with ProcessPoolExecutor(asked.jobs) as workers:
        tries = [
            workers.submit(attempt, lyra, asked.stage, paths, asked.seed, number)
            for number in range(asked.count)
        ]
        for one in tries:
            failure = one.result()
            if failure is None:
                continue
            found[failure.how] = found.get(failure.how, 0) + 1
            if found[failure.how] > 1:
                continue
            least = reduced(lyra, asked.stage, failure)
            kept = asked.out / f"{asked.stage}-{asked.seed}-{len(found)}.sv"
            kept.write_text(
                f"// {least.how}\n// top: {least.top}, from {least.made_from}\n{least.text}"
            )
            print(f"{kept}: {least.how}", flush=True)
    print(f"{asked.count} programs of {len(paths)} cases, {len(found)} distinct failures")
    for how, times in sorted(found.items(), key=lambda item: -item[1]):
        print(f"  {times:6} {how}")
    return 1 if found else 0


if __name__ == "__main__":
    sys.exit(main())
