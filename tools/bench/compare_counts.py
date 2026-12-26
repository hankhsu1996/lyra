#!/usr/bin/env python3
"""Compare two instruction-count runs.

Reads the result files `run_benchmarks.py --count` wrote for two compilers --
a base and a head -- and prints how many instructions each measurement cost
each of them and how far that moved: the real designs first, since they are
what someone building a design waits on, and then the corpus cases, each one
cost family, which say which path a move came from.

A measurement is marked where it moved by `MARK_PERCENT` or more, or where base
counted it and head could not. A corpus case whose own two counts disagree by
too much to resolve that has no count, so a mark is never a count's
disagreement with itself. A corpus case that moved by less is listed only in
the collapsed table. One counted at different amounts of work on the two sides
has no change, and is listed apart.

Each design's build is also split by the stages of `BUILD_STAGES`, and each
randomizing case's call by those of `RANDOMIZE_STAGES`, each in a collapsed
table of its own and never marked: a stage says where a move of the whole came
from, and work moved from one stage to another is no move of the whole. A
stage's change is shown only where both sides were split into the same stages,
since a stage one of them lacks puts its work in that one's rest. Both sides
are split by one table, so a stage missing from head's split is lost, as a
measurement is; a stage base lacks is only a gap, since base may predate it.

The exit status is 0 whatever moved: what is done about a number is for
whoever reads the table to decide. It is 1 only when a file cannot be read as
a count run.

Usage:
    python3 tools/bench/compare_counts.py BASE HEAD

BASE and HEAD are each a result file, or a directory whose result files are
read together.
"""

import argparse
import sys
from pathlib import Path

from run_benchmarks import (
    BUILD_SPLIT_ROWS,
    BUILD_STAGES,
    CELL_FAILED,
    CELL_NOT_RUN,
    DESIGN_FAMILY,
    LYRA,
    MARK_PERCENT,
    MEASURE_BUILD,
    MEASURE_RUN,
    RANDOMIZE_FAMILY,
    RANDOMIZE_SPLIT_ROWS,
    RANDOMIZE_STAGES,
    STATUS_OK,
    read_count_file,
)


def read_side(path: str) -> tuple[str, dict[tuple[str, str, str], dict]]:
    """The revision a side was counted at and Lyra's results, by measurement.

    A hand-written program a case holds is counted beside Lyra in each run,
    and is the same program on both sides, so what it counts is no move of
    the compiler's.
    """
    given = Path(path)
    files = sorted(given.glob("*.json")) if given.is_dir() else [given]
    if not files:
        raise ValueError(f"{path} holds no result file")
    revisions = set()
    results: dict[tuple[str, str, str], dict] = {}
    for file in files:
        data = read_count_file(str(file))
        revisions.add(data["git"])
        for r in data["results"]:
            if r["tool"] == LYRA:
                results[(r["case"], r["measure"], r["backend"])] = r
    if len(revisions) != 1:
        raise ValueError(
            f"{path} holds counts of more than one revision: "
            f"{', '.join(sorted(revisions))}")
    return revisions.pop(), results


def counted(result: dict | None) -> bool:
    return result is not None and result["status"] == STATUS_OK


def amounts(result: dict) -> list[int]:
    """The amounts of work a result was counted at."""
    return [amount for amount, _ in result["readings"]]


def comparable(base: dict | None, head: dict | None) -> bool:
    """Whether both sides were counted, at the same amounts of work: what a
    unit costs may follow which unit it is, so counts taken at different
    amounts are not of the same thing."""
    return (counted(base) and counted(head)
            and amounts(base) == amounts(head))


def change_percent(base: dict | None, head: dict | None) -> float | None:
    """How far head moved from base, or None where the two do not compare."""
    if not comparable(base, head) or base["instructions_per_unit"] <= 0.0:
        return None
    return (head["instructions_per_unit"] / base["instructions_per_unit"]
            - 1.0) * 100.0


def cell(result: dict | None) -> str:
    if result is None:
        return CELL_NOT_RUN
    if result["status"] != STATUS_OK:
        return CELL_FAILED
    return f"{result['instructions_per_unit']:,.0f}"


def percent(factor: float) -> str:
    """Head over base, as the change a table shows."""
    return f"{(factor - 1.0) * 100.0:+.1f}%"


def stage_factors(base: dict, head: dict) -> dict[str, float]:
    """Each stage's head over base, where both sides were split into the same
    stages; a stage one of them lacks puts its work in that one's rest, so no
    row of two different splits compares."""
    b, h = base.get("stages", {}), head.get("stages", {})
    if not b or b.keys() != h.keys():
        return {}
    return {stage: h[stage] / count for stage, count in b.items() if count > 0}


def stage_cell(result: dict | None, stage: str) -> str:
    """A stage's count of what a measurement counted, as a cell."""
    if not counted(result):
        return cell(result)
    count = result.get("stages", {}).get(stage)
    return CELL_NOT_RUN if count is None else f"{count:,}"


def stage_rows(
    base: dict[tuple[str, str, str], dict],
    head: dict[tuple[str, str, str], dict],
    family: str, measure: str, split_rows: tuple[str, ...],
    entries: dict[str, str],
) -> tuple[list[tuple], list[tuple[str, str]]]:
    """The stages of every measurement of this family and measure, base against
    head, and why each stage of one head counted is missing from its split.
    `entries` is what begins each stage."""
    rows: list[tuple] = []
    lost: list[tuple[str, str]] = []
    for key in sorted(base | head):
        b, h = base.get(key), head.get(key)
        if key[1] != measure or (h or b)["family"] != family:
            continue
        factors = stage_factors(b, h) if comparable(b, h) else {}
        split = h.get("stages", {}) if counted(h) else None
        for stage in split_rows:
            if split is not None and stage not in split:
                lost.append((
                    f"{'/'.join(key)}: {stage}",
                    f"what begins it was not found: {entries[stage]}"
                    if split else
                    f"the {measure} could not be split, and the count job's "
                    f"log says why"))
            text = percent(factors[stage]) if stage in factors else "-"
            rows.append((0.0, key[0], key[2], stage, stage_cell(b, stage),
                         stage_cell(h, stage), text))
    return rows, lost


def print_table(header: str, rows: list[tuple]) -> None:
    print(header)
    print("|------|---------|------|-----:|-----:|-------:|")
    for _, case, backend, unit, b, h, text in rows:
        print(f"| {case} | {backend} | {unit} | {b} | {h} | {text} |")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("base")
    parser.add_argument("head")
    args = parser.parse_args()

    try:
        base_revision, base = read_side(args.base)
        head_revision, head = read_side(args.head)
    except (OSError, ValueError, KeyError) as e:
        print(f"error: {e}", file=sys.stderr)
        sys.exit(1)

    primary: list[tuple] = []
    secondary: list[tuple] = []
    secondary_marked: list[tuple] = []
    for key in sorted(base | head):
        b, h = base.get(key), head.get(key)
        change = change_percent(b, h)
        # Only what this change did is marked, so a measurement that could
        # not be counted on either side is not news on every merge; it is
        # listed under what head could not count all the same.
        case_lost = counted(b) and not counted(h)
        marked = case_lost or (
            change is not None and abs(change) >= MARK_PERCENT)
        text = "-" if change is None else f"{change:+.1f}%"
        if marked:
            text = f"**{text}**"
        either = h or b
        # Largest change first, either way; a count lost on head first of all,
        # since that is a measurement that no longer builds or runs.
        order = float("inf") if case_lost else abs(change or 0.0)
        row = (order, key[0], key[2], either["work_unit"], cell(b), cell(h),
               text)
        if either["family"] == DESIGN_FAMILY:
            primary.append(row)
        else:
            secondary.append(row)
            if marked:
                secondary_marked.append(row)
    for rows in (primary, secondary, secondary_marked):
        rows.sort(key=lambda row: (-row[0], row[1], row[2]))
    stages, stages_lost = stage_rows(
        base, head, DESIGN_FAMILY, MEASURE_BUILD, BUILD_SPLIT_ROWS,
        dict(BUILD_STAGES))
    call_stages, call_stages_lost = stage_rows(
        base, head, RANDOMIZE_FAMILY, MEASURE_RUN, RANDOMIZE_SPLIT_ROWS,
        {stage.name: ", ".join(stage.entries) for stage in RANDOMIZE_STAGES})
    stages_lost += call_stages_lost

    print("## Instruction count")
    print()
    print(
        f"> base `{base_revision}` -> head `{head_revision}` | under "
        f"callgrind | a change of {MARK_PERCENT:g}% or more is in bold")
    header = "| {} | Backend | {} | Base | Head | Change |"
    if primary:
        print()
        print("### Real designs")
        print()
        print("Instructions Lyra executes building each design, and that its "
              "program executes running the case named.")
        print()
        print_table(header.format("Design", "Measure"), primary)
    if stages:
        print()
        print("<details><summary>Where each build went</summary>")
        print()
        print_table(header.format("Design", "Stage"), stages)
        print()
        print("</details>")
    if secondary:
        print()
        print("### Cost families")
        print()
        print("Instructions per unit of each corpus case's work.")
        print()
        if secondary_marked:
            print_table(header.format("Case", "Unit"), secondary_marked)
            print()
        print("<details><summary>Every case</summary>")
        print()
        print_table(header.format("Case", "Unit"), secondary)
        print()
        print("</details>")
    if call_stages:
        print()
        print("<details><summary>Where each randomize() call went</summary>")
        print()
        print_table(header.format("Case", "Stage"), call_stages)
        print()
        print("</details>")

    apart = [
        (key, base[key], h) for key, h in sorted(head.items())
        if counted(base.get(key)) and counted(h)
        and not comparable(base[key], h)
    ]
    if apart:
        print()
        print("### Counted at different amounts")
        print()
        print("These have no change to show. Count head with `--amounts` and "
              "base's file.")
        print()
        for (case, measure, backend), b, h in apart:
            print(f"- **{case}/{measure}/{backend}**: base at {amounts(b)}, "
                  f"head at {amounts(h)}")

    failed = [
        (key, r) for key, r in sorted(head.items())
        if r["status"] != STATUS_OK
    ]
    if failed or stages_lost:
        print()
        print("### Not counted on head")
        print()
        for (case, measure, backend), r in failed:
            print(f"- **{case}/{measure}/{backend}**: {r['detail']}")
        for stage, why in stages_lost:
            print(f"- **{stage}**: {why}")
    print()


if __name__ == "__main__":
    main()
