#!/usr/bin/env python3
"""Check that every construct Lyra says it does not carry out yet is tested.

A program that meets such a message is legal, so the message is all its author
has, and the test beside it is what says the refusal stands at the right line
and reaches no further. A refusal is written in one form, "<construct> is not
yet supported", so its text is what names it here.

Rules:
  R001: Every text saying "not yet supported" is said by a test: a design under
        tests/refusals, or its foreign code, marks the line it is said at, or a
        C++ test holds it.
  R002: What raises a refusal writes it in that form, where it raises it, so
        R001 sees it. A mistake of the design's author takes a code of kind
        kError, whose text does not say it, and a state no legal program
        reaches is an InternalError.
  R003: A refusal names the construct in its own words. A replacement field
        before the form stands in quotes, holding a name; one that does not
        holds part of the sentence, and a test of one such sentence would
        answer for every other.

What a mark says is held true by //tests:refusal_tests, which compares it with
what Lyra printed.

A text names what differs from one program to the next by a replacement field.
Where a tested message fits several texts, it is a test of the one that spells
out the most of it, so a text that is nearly all fields is not held by every
test there is. Two places writing one text are one refusal to this check.

Usage:
  python3 tools/policy/check_refusals.py
"""

import re
import sys
from collections.abc import Iterator
from dataclasses import dataclass, field
from pathlib import Path

SOURCES = ("include/lyra", "src/lyra")
CPP = frozenset({".cpp", ".hpp"})
MARKED = frozenset({".sv", ".c"})
FORM = "not yet supported"
MARK = re.compile(r"// refused: (.*)$", re.MULTILINE)

# A function that raises a refusal of the text it is handed, whose call is held
# to R002 as a call naming a code is.
RAISING = ("Unsupported", "VpiNotYet")

# Where a code is named beside no text: the body of such a function, and the
# table saying the kind of each code.
WITHOUT_TEXT = (
    "include/lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp",
    "src/lyra/diag/diag_code.cpp",
)

# The tokens that matter to reading a call: what may hold a quote or a
# parenthesis that is not one, and every punctuator a call is read by.
TOKEN = re.compile(
    r"""(?P<comment>//[^\n]*|/\*.*?\*/)
      | (?P<raw>R"(?P<mark>[^(\s]*)\(.*?\)(?P=mark)")
      | (?P<text>"(?:[^"\\\n]|\\.)*")
      | (?P<char>(?<![0-9a-fA-F])'(?:[^'\\\n]|\\.)+')
      | (?P<code>\bDiagCode::k(?:Unsupported|Error)\w+)
      | (?P<raising>(?<!auto\ )\b(?:"""
    + "|".join(RAISING)
    + r""")(?=\())
      | (?P<punct>[()])""",
    re.VERBOSE | re.DOTALL,
)
FIELD = re.compile(r"\{[^{}]*\}")
BARE_FIELD = re.compile(r"(?<!')\{[^{}]*\}|\{[^{}]*\}(?!')")


@dataclass(frozen=True)
class Text:
    """One string literal, its adjacent pieces joined."""

    value: str
    line: int


@dataclass(frozen=True)
class Raise:
    """A call that says what kind of failure it raises, and its text."""

    line: int
    refuses: bool
    texts: tuple[str, ...]


@dataclass
class OpenCall:
    """A call whose closing parenthesis is not reached yet."""

    first_text: int
    raises: list[tuple[int, bool]] = field(default_factory=list)


def unescaped(literal: str) -> str:
    return re.sub(r"\\(.)", r"\1", literal[1:-1])


def read(source: str) -> tuple[list[Text], list[Raise]]:
    """The string literals of a file, and the calls that raise a diagnostic."""
    texts: list[Text] = []
    raises: list[Raise] = []
    open_calls: list[OpenCall] = []
    raising_next: list[tuple[int, bool]] = []
    joined_from = None
    for token in TOKEN.finditer(source):
        kind = token.lastgroup
        line = source.count("\n", 0, token.start()) + 1
        if kind == "text":
            between = source[joined_from : token.start()] if joined_from else "x"
            if between.strip():
                texts.append(Text(unescaped(token.group()), line))
            else:
                last = texts[-1]
                texts[-1] = Text(last.value + unescaped(token.group()), last.line)
            joined_from = token.end()
        elif kind == "code" and open_calls:
            refuses = "::kUnsupported" in token.group()
            open_calls[-1].raises.append((line, refuses))
        elif kind == "raising":
            raising_next = [(line, True)]
        elif token.group() == "(":
            open_calls.append(OpenCall(len(texts), raising_next))
            raising_next = []
        elif token.group() == ")" and open_calls:
            call = open_calls.pop()
            said = tuple(text.value for text in texts[call.first_text :])
            raises.extend(Raise(at, refuses, said) for at, refuses in call.raises)
    return texts, raises


def files(directory: Path, suffixes: frozenset[str]) -> list[Path]:
    return sorted(path for path in directory.rglob("*") if path.suffix in suffixes)


def spelled_out(text: str) -> int:
    return len(FIELD.sub("", text))


def pattern_of(text: str) -> re.Pattern[str]:
    return re.compile(".+".join(re.escape(part) for part in FIELD.split(text)))


def first(candidates: Iterator[str]) -> list[str]:
    found = next(candidates, None)
    return [] if found is None else [found]


def held_texts(texts: set[str], marks: set[str], literals: set[str]) -> set[str]:
    """The texts a test says, each tested message counting for one."""
    patterns = {
        text: pattern_of(text) for text in sorted(texts, key=spelled_out, reverse=True)
    }
    held: set[str] = set()
    for message in marks:
        held.update(first(t for t, p in patterns.items() if p.fullmatch(message)))
    for message in literals:
        held.update(first(t for t, p in patterns.items() if p.search(message)))
    return held


def names_a_part_by_a_field(text: str) -> bool:
    """Whether a field of the clause saying the form stands outside quotes."""
    clause = text[: text.index(FORM)].rpartition(";")[2]
    return BARE_FIELD.search(clause) is not None


def said_wrongly(raised: Raise, where: str) -> str | None:
    says_it = any(FORM in text for text in raised.texts)
    if raised.refuses and not raised.texts:
        if where in WITHOUT_TEXT:
            return None
        return "raises a refusal whose text is not written here"
    if raised.refuses and not says_it:
        return (
            f"'{raised.texts[0]}' is raised as something Lyra does not carry "
            f'out, and does not say "{FORM}"'
        )
    if not raised.refuses and says_it:
        return (
            f"'{raised.texts[0]}' is raised as a mistake of the design, and says "
            f'"{FORM}"'
        )
    return None


def main() -> int:
    root = Path(__file__).resolve().parents[2]

    written: dict[str, str] = {}
    violations: list[str] = []
    for directory in SOURCES:
        for path in files(root / directory, CPP):
            texts, raises = read(path.read_text())
            where = str(path.relative_to(root))
            for text in texts:
                if FORM in text.value:
                    written.setdefault(text.value, f"{where}:{text.line}")
            violations.extend(
                f"{where}:{raised.line}: R002: {wrong}"
                for raised in raises
                if (wrong := said_wrongly(raised, where))
            )

    marks = {
        mark.group(1)
        for path in files(root / "tests/refusals", MARKED)
        for mark in MARK.finditer(path.read_text())
    }
    literals = {
        text.value
        for path in files(root / "tests", CPP)
        for text in read(path.read_text())[0]
        if FORM in text.value
    }
    if not written or not marks:
        print("found no refusal, or no mark of one: the check reads the wrong place")
        return 1

    held = held_texts(set(written), marks, literals)
    for text, where in written.items():
        if text not in held:
            violations.append(f"{where}: R001: no test says '{text}'")
        if names_a_part_by_a_field(text):
            violations.append(
                f"{where}: R003: '{text}' names what is refused by a field "
                "outside quotes"
            )
    for violation in sorted(violations):
        print(violation)
    if violations:
        print(
            f"\n{len(violations)} violations. A refusal is tested by a design under "
            "tests/refusals that marks the line Lyra answers with it."
        )
        return 1
    print(f"{len(written)} refusals, each said by a test")
    return 0


if __name__ == "__main__":
    sys.exit(main())
