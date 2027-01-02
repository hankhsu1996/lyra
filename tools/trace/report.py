#!/usr/bin/env python3
"""Reads what a Lyra run recorded about itself.

A run asked with `--time-trace` and `--stats-file` writes where its time went
and its numbers; the compiler prints no summary of either, because which
reading is wanted depends on who is reading. This is two of those readings. A
program run with `+lyra+stats=<file>` writes its own numbers: how many times it
did each kind of scheduling work, and the time and memory the run itself, each
procedure, each `randomize()` and each scope took.

`summary` prints one run: the stages that ran alone with their time and peak
memory, the time each per-unit stage took summed over units with the slowest
unit, the bodies by what they left behind, how often each kind of work ran, how
long each tool the build ran took, and for a program's run the procedures that
took the most time, each named by what the source writes it as and where, the
same added up over every instance of the text they are written as and over
every procedure of each construct, the texts whose runs told nothing most often
with what woke them and why they waited on it, where those evaluating assertions
are counted in one line, the texts whose waits changes reached while nothing was
stopped there, the `randomize()` calls that took the most time with what one of
them asks of the solver, what those calls drew by kind of constraint with
nothing the design names, and the scopes that allocated the most. A table prints
the rows that cost the most, 20 of them or as many as `--rows` says, and then
how many more there are with their share of the whole.

`compare` holds a run against a base and exits with the number of regressions,
so a check can be built on it. Counts -- bodies, and for each definition its
bodies, their files, how many of each kind of thing they hold in each of their
forms, and how often each kind of work ran -- are exact and any growth is a
regression. A size or a peak regresses only past both a percentage and an
absolute floor, so noise on a small number is not reported. Time is not
compared: it moves with the machine, and a regression in it is found by
measuring instructions outside the run.

Usage:
    python3 tools/trace/report.py summary --stats STATS [--trace TRACE]
                                  [--rows N|all]
    python3 tools/trace/report.py compare BASE_STATS STATS
                                  [--percent P] [--floor-bytes B]
"""

import argparse
import json
import sys
from collections import defaultdict, namedtuple
from pathlib import Path

# The stages a unit passes through, which overlap between units and so are
# summed over units rather than read as one interval.
PER_UNIT_SPANS = (
    "declare unit",
    "lower to HIR",
    "lower to MIR",
    "lower to LIR",
    "emit C++",
    "emit LLVM IR",
    "generate object",
)

DEFAULT_PERCENT = 5.0
DEFAULT_FLOOR_BYTES = 1 << 20

# How many rows of a table a summary prints when it is not told.
DEFAULT_ROWS = 20

# How many of the inputs that woke one text's procedures a row names.
INPUTS_SHOWN = 4


def load(path):
    with Path(path).open() as handle:
        return json.load(handle)


def print_costliest(entries, rows, cost, show, unit):
    """Prints the `rows` of `entries` that cost the most, each by `show`, or all
    of them where `rows` is none, and then one line for the rest together: how
    many there are, and their share of the cost of all, which `unit` writes."""
    ordered = sorted(entries, key=cost, reverse=True)
    shown = ordered[:rows]
    for entry in shown:
        show(entry)
    rest = ordered[len(shown) :]
    if rest:
        whole = sum(cost(entry) for entry in ordered)
        share = sum(cost(entry) for entry in rest) / max(whole, 1)
        print(f"  {len(rest)} more, {share:.1%} of {unit(whole)}")


def nanoseconds(count):
    return f"{count / 1e9:.6f} s"


def allocated(count):
    return f"{count} bytes allocated"


def mib(count):
    return f"{count / (1 << 20):.1f} MiB"


def seconds(microseconds):
    return f"{microseconds / 1e6:.3f} s"


def stage_times(trace):
    """The duration of each span name that ran once, outermost first."""
    times = {}
    for event in trace["traceEvents"]:
        if event.get("ph") == "X" and not event["name"].startswith("Total "):
            times.setdefault(event["name"], event["dur"])
    return times


def per_unit_times(trace):
    """For each per-unit stage, the time summed over units and the slowest."""
    summed = defaultdict(int)
    slowest = {}
    for event in trace["traceEvents"]:
        name = event.get("name")
        if event.get("ph") != "X" or name not in PER_UNIT_SPANS:
            continue
        summed[name] += event["dur"]
        unit = event.get("args", {}).get("detail", "")
        if name not in slowest or event["dur"] > slowest[name][1]:
            slowest[name] = (unit, event["dur"])
    return summed, slowest


def rows_of(table, name):
    """The rows of a table a run wrote, each value by the name of its column."""
    return list(map(namedtuple(name, table["columns"])._make, table["rows"]))


def place(written):
    return f"{written['file']}:{written['line']}:{written['column']}"


def written_as(text):
    """What the source writes a procedure as: the construct, and its name."""
    name = text["name"]
    return text["construct"] + (f" {name}" if name else "")


def grouped_by(procedures, key):
    """The procedures each value `key` gives is given by."""
    grouped = {}
    for procedure in procedures:
        grouped.setdefault(key(procedure), []).append(procedure)
    return grouped


def totals_by(procedures, key):
    """The procedures summed for each value `key` gives."""
    return [
        (
            value,
            {
                "instances": len({p.scope for p in group}),
                "procedures": len(group),
                "runs": sum(p.runs for p in group),
                "busy_ns": sum(p.busy_ns for p in group),
                "bytes_allocated": sum(p.bytes_allocated for p in group),
            },
        )
        for value, group in grouped_by(procedures, key).items()
    ]


def usage(busy_ns, bytes_allocated):
    return f"{busy_ns / 1e9:>12.6f} s{bytes_allocated:>14} bytes allocated"


def input_name(read):
    """An input as its text names it: what the procedure's own instance holds
    from the scope there that holds it, and anything else in full."""
    name = read["name"] or "an input with no name"
    return f"part of {name}" if read["part"] else name


def woken_through(group, waits):
    """Through which inputs the procedures of one text were woken, the one that
    woke them most first."""
    woken = defaultdict(int)
    for wait, alike in grouped_by(group, lambda p: p.wait).items():
        for at, read in enumerate(waits[wait]["inputs"]):
            woken[input_name(read)] += sum(p.woken_through[at] for p in alike)
    ranked = sorted(woken.items(), key=lambda item: -item[1])
    inputs = [f"{name} {count}" for name, count in ranked[:INPUTS_SHOWN]]
    rest = ranked[INPUTS_SHOWN:]
    if rest:
        inputs.append(f"{len(rest)} more {sum(count for _, count in rest)}")
    elsewhere = sum(p.woken for p in group) - sum(woken.values())
    if inputs and elsewhere:
        inputs.append(f"no input {elsewhere}")
    return ", ".join(inputs)


def what_it_waited_on(group, waits, waited_again_because):
    """Why the procedures of one text waited on every input throughout, and what
    came of asking those that did not."""
    reasons = defaultdict(int)
    for procedure in group:
        reason = waits[procedure.wait].get("waits_on_every_input")
        if reason is not None:
            reasons[reason] += 1
    lines = [
        f"waits on every input, since {reason}"
        + (f" ({count} of {len(group)})" if count < len(group) else "")
        for reason, count in sorted(reasons.items(), key=lambda item: -item[1])
    ]
    asked = sum(p.asked for p in group)
    stopped = sum(p.stopped_waiting for p in group)
    if asked or stopped:
        again = defaultdict(int)
        for procedure in group:
            # One that never waited on every input again counts no reason.
            for reason, count in zip(waited_again_because, procedure.waited_again):
                again[reason] += count
        returned = ", ".join(
            f"{reason} {count}"
            for reason, count in sorted(again.items(), key=lambda item: -item[1])
            if count
        )
        lines.append(
            f"asked {asked} times and stopped waiting on some input {stopped}"
            + (
                f"; waited on every one again since {returned}"
                if returned
                else ""
            )
        )
    return lines


def runs_for_nothing(stats, procedures, rows):
    """The texts whose procedures ran and told nothing of it, with what woke
    them and why they waited on what did.

    Nothing waits on the evaluation of an assertion, so a run of one that tells
    nothing is no run the design could have been written without. Those are
    counted in one line instead, with the statements their outcomes run."""
    texts, waits = stats["texts"], stats["waits"]
    for_assertions = sum(
        p.runs for p in procedures if texts[p.text]["for_assertions"]
    )
    by_text = [
        (texts[text], sum(p.told_nothing for p in group), group)
        for text, group in grouped_by(procedures, lambda p: p.text).items()
        if not texts[text]["for_assertions"]
    ]

    def show(entry):
        text, told_nothing, group = entry
        print(
            f"  {written_as(text):<48}{place(text):<32}{told_nothing:>10}"
            f" of {sum(p.runs for p in group):>10} runs"
        )
        woken = woken_through(group, waits)
        if woken:
            print(f"      woken through {woken}")
        for line in what_it_waited_on(group, waits, stats["waited_again_because"]):
            print(f"      {line}")

    print()
    print(
        "runs that told nothing, by written text: none told a change to "
        "anything waiting, and none scheduled an update or a timer"
    )
    print_costliest(
        [entry for entry in by_text if entry[1]],
        rows,
        lambda entry: entry[1],
        show,
        lambda count: f"{count} such runs",
    )
    if for_assertions:
        print(
            f"  {for_assertions} of {sum(p.runs for p in procedures)} runs "
            "evaluated assertions or sampled value histories, and are not listed"
        )


def visits_for_nothing(texts, procedures, rows):
    """The texts whose waits changes reached while the process was not stopped
    there."""
    by_text = [
        (texts[text], sum(p.reached_while_not_waiting for p in group), group)
        for text, group in grouped_by(procedures, lambda p: p.text).items()
    ]

    def show(entry):
        text, reached, group = entry
        print(
            f"  {written_as(text):<48}{place(text):<32}{reached:>10} times, "
            f"and woken{sum(p.woken for p in group):>11}"
        )

    print()
    print(
        "waits reached while not waited at, by written text: a change reached "
        "a wait of a process that was not stopped there"
    )
    print_costliest(
        [entry for entry in by_text if entry[1]],
        rows,
        lambda entry: entry[1],
        show,
        lambda count: f"{count} such visits",
    )


def kinds_drawn(calls, rows):
    """What the `randomize()` calls drew, by kind of constraint and with nothing
    the design names, so a table of a design that is not public may be shown."""
    kinds = {}
    for call in calls:
        for drawn in call["drawn"]:
            values = ", ".join(
                f"{count} of {width} bits" for width, count in drawn["widths"].items()
            )
            operations = ", ".join(
                f"{count} {name}" for name, count in drawn["operations"].items()
            )
            kind = kinds.setdefault(
                (values, operations),
                {"draws": 0, "uneven": 0, "most_finding": 0, "drawing": 0},
            )
            for count in ("draws", "uneven", "drawing"):
                kind[count] += drawn[count]
            kind["most_finding"] = max(kind["most_finding"], drawn["most_finding"])
    print()
    print("what randomize() drew together, with the work of finding the values once and of")
    print("every draw; one with neither a draw nor a finding ran its call out of work")
    print(f"  {'draws':>10}{'uneven':>10}{'most finding':>14}{'drawing':>14}")

    def show(entry):
        (values, operations), kind = entry
        print(
            f"  {kind['draws']:>10}{kind['uneven']:>10}"
            f"{kind['most_finding']:>14}{kind['drawing']:>14}"
            f"  {values}: {operations or 'no constraint'}"
        )

    print_costliest(
        kinds.items(),
        rows,
        lambda entry: entry[1]["most_finding"] + entry[1]["drawing"],
        show,
        lambda count: f"the work of all, {count}",
    )


def owners(stats, rows):
    """What a program's run used: itself, each procedure, each written
    text, each `randomize()`, each scope."""
    if "run" not in stats:
        return
    print()
    print(f"the run itself{usage(**stats['run'])}")
    for what, bytes_held in stats.get("held", {}).items():
        print(f"  {what:<40}{bytes_held:>14}")

    scopes = rows_of(stats["scopes"], "ScopeRow")
    procedures = rows_of(stats["procedures"], "ProcedureRow")
    texts = stats["texts"]

    def show_procedure(procedure):
        text = texts[procedure.text]
        scope = "" if procedure.scope is None else scopes[procedure.scope].scope
        print(
            f"  {scope + ' ' + written_as(text):<48}{place(text):<32}"
            f"{procedure.runs:>10} runs{procedure.woken:>10} woken"
            f"{usage(procedure.busy_ns, procedure.bytes_allocated)}"
        )

    print()
    print("procedures, by time")
    print_costliest(
        procedures, rows, lambda p: p.busy_ns, show_procedure, nanoseconds
    )

    # One construct written once runs in every instance (LRM 9.2), and in one
    # instance may be several procedures, as an assertion is one evaluating it
    # and one acting on it when the run ends, so what the source text costs is
    # their sum. One place may hold two constructs, a procedure and an assertion
    # it reaches.
    print()
    print("written text, by time summed over its instances")

    def show_text(entry):
        text, summed = entry
        print(
            f"  {written_as(texts[text]):<48}{place(texts[text]):<32}"
            f"{summed['instances']:>10} instances{summed['runs']:>10} runs"
            f"{usage(summed['busy_ns'], summed['bytes_allocated'])}"
        )

    print_costliest(
        totals_by(procedures, lambda p: p.text),
        rows,
        lambda entry: entry[1]["busy_ns"],
        show_text,
        nanoseconds,
    )

    runs_for_nothing(stats, procedures, rows)
    visits_for_nothing(texts, procedures, rows)

    def show_construct(entry):
        construct, summed = entry
        print(
            f"  {construct:<48}{summed['procedures']:>10} procedures"
            f"{summed['runs']:>10} runs"
            f"{usage(summed['busy_ns'], summed['bytes_allocated'])}"
        )

    print()
    print("constructs, by time summed over every procedure of each")
    print_costliest(
        totals_by(procedures, lambda p: texts[p.text]["construct"]),
        rows,
        lambda entry: entry[1]["busy_ns"],
        show_construct,
        nanoseconds,
    )

    # What one call took says which shape of constraints it is, and the sum says
    # whether that shape matters to this run.
    calls = stats.get("randomize_calls", [])
    if calls:
        whole = sum(row.busy_ns for row in (*procedures, *scopes)) + sum(
            owner["busy_ns"] for owner in (*calls, stats["run"])
        )
        print()
        print(
            f"randomize() calls, by time: "
            f"{sum(call['busy_ns'] for call in calls) / max(whole, 1):.1%} "
            f"of the run"
        )
        print(
            f"  {'':<32}{'calls':>10}{'failed':>8}{'each took':>13}"
            f"{'of the run':>12}   each: {'bits':>6}{'stated':>8}"
            f"{'diagrams':>10}{'solvers':>9}{'questions':>11}{'finding':>12}"
        )

        def show_call(call):
            made = call["calls"]
            print(
                f"  {place(call):<32}{made:>10}{call['failed']:>8}"
                f"{call['busy_ns'] / made / 1e3:>10.1f} us"
                f"{call['busy_ns'] / max(whole, 1):>12.1%}         "
                f"{call['most_bits_open'] / made:>6.0f}"
                f"{call['statements'] / made:>8.1f}"
                f"{call['diagrams_built'] / made:>10.2f}"
                f"{call['sat_solvers_built'] / made:>9.1f}"
                f"{call['sat_questions'] / made:>11.1f}"
                f"{call['finding'] / made:>12.0f}"
            )

        print_costliest(
            calls, rows, lambda call: call["busy_ns"], show_call, nanoseconds
        )
        kinds_drawn(calls, rows)

    print()
    print("scopes, by memory allocated")
    print_costliest(
        scopes,
        rows,
        lambda row: row.bytes_allocated,
        lambda row: print(
            f"  {row.scope:<48}{usage(row.busy_ns, row.bytes_allocated)}"
        ),
        allocated,
    )


def summary(args):
    stats = load(args.stats)
    trace = load(args.trace) if args.trace else None
    times = stage_times(trace) if trace else {}

    if "width" in stats:
        print(f"width {stats['width']}")
        print()
    cache = stats.get("design_cache")
    if cache is not None:
        if cache.get("hit"):
            print("design cache: hit")
        else:
            reason = cache.get("miss_reason")
            changed = cache.get("changed_input")
            print(
                f"design cache: miss ({reason}"
                + (f", {changed} changed" if changed else "")
                + ")"
            )
        if "stored" in cache:
            if cache["stored"]:
                print("design cache: stored")
            else:
                reason = cache.get("not_stored_reason")
                modified = cache.get("modified_input")
                print(
                    f"design cache: not stored ({reason}"
                    + (f", {modified} changed while read" if modified else "")
                    + ")"
                )
        print()
    if stats.get("stages"):
        print("stages that ran alone")
    for stage in stats.get("stages", []):
        took = times.get(stage["name"])
        peak = stage.get("peak_rss_bytes")
        print(
            f"  {stage['name']:<24}"
            f"{seconds(took) if took is not None else '':>12}"
            f"{mib(peak) if peak is not None else '':>14}"
        )

    if trace:
        summed, slowest = per_unit_times(trace)
        print()
        print("per-unit stages, summed over units")
        for name in PER_UNIT_SPANS:
            if name in summed:
                unit, took = slowest[name]
                print(
                    f"  {name:<24}{seconds(summed[name]):>12}"
                    f"   slowest {unit} {seconds(took)}"
                )

    if stats.get("bodies"):
        print()
        print("bodies")

    def size(body):
        return sum(artifact["bytes"] for artifact in body["artifacts"])

    def show_body(body):
        artifacts = body["artifacts"]
        made = sum(1 for a in artifacts if a["made"])
        print(
            f"  {body.get('definition', body['name']):<24}"
            f"{body['name']:<48}{len(artifacts):>6} files"
            f"{size(body):>12} bytes"
            f"   {made} made"
        )

    print_costliest(
        stats.get("bodies", []),
        args.rows,
        size,
        show_body,
        lambda count: f"{count} bytes",
    )

    if stats.get("work"):
        print()
        print("work")
        for kind, count in stats["work"].items():
            print(f"  {kind:<40}{count:>12}")

    owners(stats, args.rows)

    if stats.get("children"):
        print()
        print("tools the build ran, by time")
        print_costliest(
            stats["children"],
            args.rows,
            lambda child: child["wall_us"],
            lambda child: print(
                f"  {seconds(child['wall_us']):>10} wall"
                f"{seconds(child['cpu_us']):>10} cpu   {child['command'][:80]}"
            ),
            seconds,
        )
    return 0


def grew(base, now, percent, floor):
    return now - base > floor and now > base * (1 + percent / 100)


def by_definition(stats):
    """The bodies of each definition, taken together.

    A body is named by the code it states, so a body whose code changed is a
    body of another name, and no body of one run can be paired with one of
    another; what one run is held against in another is all the bodies of one
    definition. A base written before runs named the definition holds each
    body under its own name.
    """
    held = {}
    for body in stats.get("bodies", []):
        total = held.setdefault(
            body.get("definition", body["name"]),
            {"bodies": 0, "files": 0, "bytes": 0, "counts": {}},
        )
        total["bodies"] += 1
        total["files"] += len(body["artifacts"])
        total["bytes"] += sum(a["bytes"] for a in body["artifacts"])
        for form, counts in body.get("counts", {}).items():
            summed = total["counts"].setdefault(form, {})
            for kind, count in counts.items():
                summed[kind] = summed.get(kind, 0) + count
    return held


def compare(args):
    base = load(args.base)
    now = load(args.stats)
    regressions = []

    base_bodies = len(base.get("bodies", []))
    now_bodies = len(now.get("bodies", []))
    if now_bodies > base_bodies:
        regressions.append(f"bodies: {base_bodies} -> {now_bodies}")
    base_definitions = by_definition(base)
    for name, held in by_definition(now).items():
        before = base_definitions.get(name)
        if before is None:
            continue
        for what in ("bodies", "files"):
            if held[what] > before[what]:
                regressions.append(f"{name}: {what} {before[what]} -> {held[what]}")
        if grew(before["bytes"], held["bytes"], args.percent, args.floor_bytes):
            regressions.append(f"{name}: bytes {before['bytes']} -> {held['bytes']}")
        # A form or a kind only one side reports is nothing to compare, and a
        # base written before runs reported any has none.
        for form, counts in held["counts"].items():
            for kind, count in counts.items():
                held_before = before["counts"].get(form, {}).get(kind)
                if held_before is not None and count > held_before:
                    regressions.append(
                        f"{name}: {form} {kind} {held_before} -> {count}"
                    )

    # A kind of work only one side reports is nothing to compare.
    work_before = base.get("work", {})
    for kind, count in now.get("work", {}).items():
        before = work_before.get(kind)
        if before is not None and count > before:
            regressions.append(f"work {kind}: {before} -> {count}")

    # A stage carries no peak on a platform that offers no reading of one, and
    # a peak only one side has is nothing to compare.
    base_peaks = {
        s["name"]: s["peak_rss_bytes"]
        for s in base.get("stages", [])
        if "peak_rss_bytes" in s
    }
    for stage in now.get("stages", []):
        before = base_peaks.get(stage["name"])
        peak = stage.get("peak_rss_bytes")
        if (
            before is not None
            and peak is not None
            and grew(before, peak, args.percent, args.floor_bytes)
        ):
            regressions.append(
                f"stage {stage['name']}: peak {mib(before)} -> {mib(peak)}"
            )

    for regression in regressions:
        print(regression)
    return len(regressions)


def rows_to_show(text):
    """The number of rows `text` asks for, none where it asks for all."""
    if text == "all":
        return None
    if not text.isdecimal() or int(text) == 0:
        raise argparse.ArgumentTypeError(
            f"'{text}' is neither a number of rows nor 'all'"
        )
    return int(text)


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    commands = parser.add_subparsers(dest="command", required=True)

    summary_parser = commands.add_parser("summary")
    summary_parser.add_argument("--stats", required=True)
    summary_parser.add_argument("--trace")
    summary_parser.add_argument("--rows", type=rows_to_show, default=DEFAULT_ROWS)
    summary_parser.set_defaults(run=summary)

    compare_parser = commands.add_parser("compare")
    compare_parser.add_argument("base")
    compare_parser.add_argument("stats")
    compare_parser.add_argument("--percent", type=float, default=DEFAULT_PERCENT)
    compare_parser.add_argument(
        "--floor-bytes", type=int, default=DEFAULT_FLOOR_BYTES
    )
    compare_parser.set_defaults(run=compare)

    args = parser.parse_args()
    return args.run(args)


if __name__ == "__main__":
    sys.exit(main())
