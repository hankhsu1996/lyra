#!/usr/bin/env python3
"""Say what clang-tidy finds in Lyra's C++, or add the includes it finds missing.

    tidy.py                             every C++ file
    tidy.py src/lyra/mir include        the files under these paths
    tidy.py --changed-since main        the files changed since then
    tidy.py --missing-includes ...      the missing includes alone
    tidy.py --add-includes ...          add each missing include

It exits with 1 where something is found. `.clang-tidy` says what is asked.

The build does the reading (`//tools/bazel:tidy.bzl`), an action for each file,
and keeps what it answers, so only a file some change reached is read again. A
file no target of `bazel build //...` compiles, such as a benchmark's, is named
and not read.

An include is missing where a file uses a name and reaches it through a header
it included for something else: the file builds until that header stops
including it, and the change that then breaks it never touched the file. What
`--add-includes` adds is not sorted, which is clang-format's to do.
"""

import argparse
import json
import re
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import NamedTuple

REPO = Path(__file__).resolve().parents[2]
SUFFIXES = (".cpp", ".hpp")

INCLUDE = re.compile(rb"^[ \t]*#[ \t]*include\b")
CONDITION_OPENS = re.compile(rb"^[ \t]*#[ \t]*if")
CONDITION_CLOSES = re.compile(rb"^[ \t]*#[ \t]*endif\b")
PRAGMA_ONCE = re.compile(rb"^#pragma once\b")

# The first fields of a finding in the file clang-tidy exports its fixes to.
FINDING = re.compile(
    r"""^\ \ -\ DiagnosticName:\s+(?P<check>\S+)$
        \n\s+DiagnosticMessage:$
        \n\s+Message:\s+(?P<message>.*)$
        \n\s+FilePath:\s+'?(?P<path>[^'\n]*)'?$
        \n\s+FileOffset:\s+(?P<offset>\d+)$
        \n\s+Replacements:(?:\s+\[\])?$
        (?P<rest>(?:\n(?!\ \ -\ ).*$)*)""",
    re.MULTILINE | re.VERBOSE,
)
STARTS = re.compile(r"^  - DiagnosticName:", re.MULTILINE)
# The directory an action runs in, remotely or here, which a path it reports may
# begin with.
BUILD_DIRECTORY = re.compile(r"^(?:/.*/execroot/_main/|/buildbuddy-execroot/)?(?:\./)?")
# How the include check opens what it says of a missing include. It reports one
# that looks unused as well.
MISSING = "no header providing "
ADDED_INCLUDE = re.compile(
    r'ReplacementText: "#include (<[^>]+>|\\"[^"\\]+\\")\\n"$', re.MULTILINE
)


class Finding(NamedTuple):
    offset: int
    check: str
    message: str
    # The include it asks for. A report names each header once, at the first
    # name in the file that needs it.
    header: str | None


def run(*command: str) -> str:
    return subprocess.run(
        command, cwd=REPO, check=True, stdout=subprocess.PIPE, text=True
    ).stdout


def wanted_files(paths: list[str], since: str | None) -> list[str]:
    if since is None:
        listed = run("git", "ls-files", "--", *paths)
    else:
        listed = run(
            "git", "diff", "--merge-base", "--name-only", "--diff-filter=d", since, "--", *paths
        )
    listed += run("git", "ls-files", "--others", "--exclude-standard", "--", *paths)
    return [f for f in listed.splitlines() if f.endswith(SUFFIXES)]


def reports() -> dict[Path, str]:
    """The reports the build makes, each with the file it was made reading. A
    file that several targets compile has one from each.

    The build says which it made, since the directory it makes them in keeps
    the report of a file the tree no longer has."""
    with tempfile.TemporaryDirectory() as directory:
        events = Path(directory, "events.json")
        subprocess.run(
            [
                "bazel",
                "build",
                "//...",
                "--aspects=//tools/bazel:tidy.bzl%tidy_reports",
                "--output_groups=tidy_reports",
                r"--remote_download_regex=.*\.tidy/.*\.yaml$",
                f"--build_event_json_file={events}",
            ],
            cwd=REPO,
            check=True,
        )
        said = [json.loads(line) for line in events.read_text().splitlines()]
    root = Path(run("bazel", "info", "execution_root").strip())
    made = {}
    for event in said:
        for output in event.get("namedSetOfFiles", {}).get("files", ()):
            _, found, file = output["name"].partition(".tidy/")
            if found:
                report = root.joinpath(*output["pathPrefix"], output["name"])
                made[report] = file.removesuffix(".yaml")
    return made


def spelled(header: str) -> str:
    """The include as Lyra writes it: a header of this repository is quoted."""
    path = header.replace('\\"', '"')[1:-1]
    ours = (REPO / path).exists() or (REPO / "include" / path).exists()
    return f'"{path}"' if ours else f"<{path}>"


def unquoted(scalar: str) -> str:
    if scalar.startswith("'"):
        return scalar[1:-1].replace("''", "'")
    return scalar.strip('"')


def findings(report: Path) -> list[tuple[str, Finding]]:
    """What a report finds and the file each is in, which is the file read or a
    header it includes."""
    text = report.read_text()
    matches = list(FINDING.finditer(text))
    if len(matches) != len(STARTS.findall(text)):
        sys.exit(f"{report}: a finding is written in a form this script cannot read")
    found = []
    for m in matches:
        header = ADDED_INCLUDE.search(m["rest"])
        finding = Finding(
            int(m["offset"]),
            m["check"],
            unquoted(m["message"]),
            header and spelled(header[1]),
        )
        found.append((BUILD_DIRECTORY.sub("", m["path"]), finding))
    return found


def add(file: Path, headers: list[str]) -> None:
    """Add the includes after the file's first one, which in a source is its own
    header and stays first. An include under a condition is no place for one
    needed always; a file with no other takes them after `#pragma once`, or at
    its head."""
    lines = file.read_bytes().splitlines(keepends=True)
    added = [f"#include {h}\n".encode() for h in headers]
    at, block = 0, [*added, b"\n"]
    depth = 0
    for number, line in enumerate(lines, start=1):
        if CONDITION_OPENS.match(line):
            depth += 1
        elif CONDITION_CLOSES.match(line):
            depth -= 1
        elif PRAGMA_ONCE.match(line):
            at, block = number, [b"\n", *added]
        elif depth == 0 and INCLUDE.match(line):
            at, block = number, added
            break
    file.write_bytes(b"".join(lines[:at] + block + lines[at:]))


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("paths", nargs="*", help="files or directories, all when none")
    parser.add_argument("--changed-since", metavar="REVISION")
    parser.add_argument("--missing-includes", action="store_true")
    parser.add_argument("--add-includes", action="store_true")
    args = parser.parse_args()

    files = wanted_files(args.paths, args.changed_since)
    if not files:
        print("No C++ file to read.")
        return 0

    made = reports()
    by_file: dict[str, set[Finding]] = {}
    for report in made:
        for file, finding in findings(report):
            by_file.setdefault(file, set()).add(finding)

    count = 0
    changed = []
    for file in files:
        found = sorted(
            by_file.get(file, ()), key=lambda f: (f.offset, f.check, f.message)
        )
        if args.add_includes:
            headers = {f.header for f in found if f.header}
            if headers:
                add(REPO / file, sorted(headers))
                changed.append(file)
            continue
        text = (REPO / file).read_bytes()
        for f in found:
            if f.message.startswith(MISSING) or not args.missing_includes:
                count += 1
                line = text.count(b"\n", 0, f.offset) + 1
                needs = f" (include {f.header})" if f.header else ""
                print(f"{file}:{line}: {f.message}{needs} [{f.check}]")

    read = set(made.values())
    for file in files:
        if file not in read:
            print(f"{file}: not read, since no target of the build compiles it")
    if args.add_includes:
        print("\n".join(changed))
        print(f"Includes are added to {len(changed)} files. Sort them with clang-format.")
        return 0
    print(f"{count} findings in {len(files)} files")
    if count:
        print("Add missing includes with: python3 tools/tidy/tidy.py --add-includes")
    return 1 if count else 0


if __name__ == "__main__":
    sys.exit(main())
