#!/usr/bin/env python3
"""Tests of `report.py`, run on statistics written here.

Usage:
    python3 tools/trace/report_test.py
"""

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPORT = Path(__file__).with_name("report.py")


def usage(busy_ns):
    return {"busy_ns": busy_ns, "bytes_allocated": busy_ns}


def procedure(line, scope="Top", inputs=(), **stated):
    """One procedure by all a run says of it, in whichever table it says it."""
    return {
        "scope": scope,
        "construct": "continuous assignment",
        "name": "",
        "file": "top.sv",
        "line": line,
        "column": 10,
        "for_assertions": False,
        "inputs": [name for name, _ in inputs],
        "woken_through": [woken for _, woken in inputs],
        "waits_on_every_input": None,
        "runs": 0,
        "told_nothing": 0,
        "woken": 0,
        "reached_while_not_waiting": 0,
        "asked": 0,
        "stopped_waiting": 0,
        "waited_again": [],
        **usage(0),
        **stated,
    }


def read(name, woken, part=False, scopes_out=0):
    return {"name": name, "scopes_out": scopes_out, "part": part}, woken


def drawn(width, drawing):
    return {
        "widths": {str(width): 1},
        "operations": {},
        "draws": 1,
        "uneven": 0,
        "most_finding": 0,
        "drawing": drawing,
    }


def randomize_call(line, kinds):
    return {
        "file": "top.sv",
        "line": line,
        "column": 5,
        "calls": 1,
        "failed": 0,
        "statements": 1,
        "most_bits_open": 1,
        "diagrams_built": 0,
        "sat_solvers_built": 0,
        "sat_questions": 0,
        "finding": 0,
        "drawn": kinds,
        **usage(1),
    }


def summary(stats, *options):
    """What `summary` prints of `stats`, each table's lines by its heading."""
    with tempfile.TemporaryDirectory() as scratch:
        path = Path(scratch) / "stats.json"
        path.write_text(json.dumps(stats))
        ran = subprocess.run(
            [sys.executable, REPORT, "summary", "--stats", path, *options],
            capture_output=True,
            text=True,
            check=False,
        )
    if ran.returncode != 0:
        raise AssertionError(ran.stderr)
    tables = {}
    for block in ran.stdout.split("\n\n"):
        heading, *lines = block.strip("\n").split("\n")
        tables[heading] = lines
    return tables


TEXT = ("construct", "name", "file", "line", "column", "for_assertions")
COUNTED = (
    "runs",
    "told_nothing",
    "woken",
    "reached_while_not_waiting",
    "asked",
    "stopped_waiting",
    "busy_ns",
    "bytes_allocated",
    "woken_through",
    "waited_again",
)
WAITED_AGAIN_BECAUSE = ["a run of it made a change", "it was forced"]


def run_of(procedures=(), calls=(), scopes=()):
    """The statistics of a run of `procedures`, with those of the scopes, a name
    and a cost each, that are not already a procedure's."""
    paths, texts, waits, rows = [], [], [], []

    def position(table, value):
        if value not in table:
            table.append(value)
        return table.index(value)

    for one in procedures:
        wait = {"inputs": one["inputs"]}
        if one["waits_on_every_input"] is not None:
            wait["waits_on_every_input"] = one["waits_on_every_input"]
        rows.append(
            [
                None if one["scope"] is None else position(paths, one["scope"]),
                position(texts, {key: one[key] for key in TEXT}),
                position(waits, wait),
                *(one[key] for key in COUNTED),
            ]
        )
    costs = dict(scopes)
    return {
        "run": usage(0),
        "waited_again_because": WAITED_AGAIN_BECAUSE,
        "scopes": {
            "columns": ["scope", "busy_ns", "bytes_allocated"],
            "rows": [
                [path, costs.get(path, 0), costs.get(path, 0)]
                for path in (*paths, *(path for path in costs if path not in paths))
            ],
        },
        "procedures": {"columns": ["scope", "text", "wait", *COUNTED], "rows": rows},
        "texts": texts,
        "waits": waits,
        "randomize_calls": list(calls),
    }


def table(tables, heading):
    found = [lines for name, lines in tables.items() if name.startswith(heading)]
    if len(found) != 1:
        raise AssertionError(f"{heading}: {len(found)} tables in {list(tables)}")
    return found[0]


class EachTableShowsTheCostliestRows(unittest.TestCase):
    # The first of `count` rows costs the most, and the cost falls by one a row.
    def tables(self, count, *options):
        costs = range(count, 0, -1)
        return summary(
            run_of(
                [
                    procedure(
                        line,
                        scope=f"Top.s{cost}",
                        runs=cost,
                        told_nothing=cost,
                        **usage(cost),
                    )
                    for line, cost in enumerate(costs, 1)
                ],
                [randomize_call(1, [drawn(cost, cost) for cost in costs])],
                [(f"Top.s{cost}", cost) for cost in costs],
            ),
            *options,
        )

    def rows(self, count, *options):
        """The rows of each table whose length follows the design, its own
        heading lines left out."""
        tables = self.tables(count, *options)
        return {
            "procedures, by time": table(tables, "procedures, by time"),
            "written text": table(tables, "written text"),
            "drew": table(tables, "what randomize() drew")[2:],
            "scopes": table(tables, "scopes"),
        }

    def test_all_of_them_where_they_fit(self):
        for count in (1, 20):
            for name, rows in self.rows(count).items():
                with self.subTest(count=count, table=name):
                    self.assertEqual(len(rows), count)

    def test_the_rest_in_one_line(self):
        for count in (21, 400):
            whole = count * (count + 1) // 2
            left = count - 20
            share = left * (left + 1) / 2 / whole
            for name, rows in self.rows(count).items():
                with self.subTest(count=count, table=name):
                    self.assertEqual(len(rows), 21)
                    self.assertIn(f"{left} more", rows[-1])
                    self.assertIn(f"{share:.1%}", rows[-1])

    def test_as_many_as_asked_for(self):
        for rows in self.rows(30, "--rows", "5").values():
            self.assertEqual(len(rows), 6)
            self.assertIn("25 more", rows[-1])
        for rows in self.rows(30, "--rows", "all").values():
            self.assertEqual(len(rows), 30)

    def test_none_of_a_run_that_did_nothing(self):
        for lines in summary(run_of()).values():
            self.assertEqual(lines, [])

    def test_a_count_of_rows_is_refused_where_it_is_none(self):
        for rows in ("0", "-1", "many"):
            with self.subTest(rows=rows), self.assertRaises(AssertionError):
                summary(run_of(), "--rows", rows)


class RunsThatToldNothing(unittest.TestCase):
    HEADING = "runs that told nothing"

    def test_sums_the_instances_of_one_text(self):
        gates = [
            procedure(
                7,
                scope=f"Top.g{instance}",
                runs=100,
                told_nothing=90,
                woken=99,
                inputs=[read("clk", 95), read("Top.en", 3, scopes_out=None)],
                waits_on_every_input="it calls a function",
            )
            for instance in range(2)
        ]
        row, woken, why = table(summary(run_of(gates)), self.HEADING)
        self.assertRegex(row, r"top\.sv:7:10 +180 of +200 runs")
        self.assertEqual(
            woken.strip(), "woken through clk 190, Top.en 6, no input 2"
        )
        self.assertEqual(
            why.strip(), "waits on every input, since it calls a function"
        )

    def woken_through(self, *each_reads):
        readers = [
            procedure(
                3,
                runs=1,
                told_nothing=1,
                woken=sum(woken for _, woken in reads),
                inputs=reads,
            )
            for reads in each_reads
        ]
        _, woken = table(summary(run_of(readers)), self.HEADING)
        return woken.strip()

    def test_counts_an_input_by_its_name_wherever_an_instance_reads_it(self):
        self.assertEqual(
            self.woken_through(
                [read("en", 1), read("clk", 5)],
                [read("clk", 5)],
                [read("", 2, scopes_out=None)],
            ),
            "woken through clk 10, an input with no name 2, en 1",
        )

    def test_names_the_inputs_that_woke_it_most(self):
        names = [read(name, woken) for woken, name in enumerate("abcdef")]
        self.assertEqual(
            self.woken_through(names[:4]), "woken through d 3, c 2, b 1, a 0"
        )
        self.assertEqual(
            self.woken_through(names), "woken through f 5, e 4, d 3, c 2, 2 more 1"
        )

    def test_tells_a_part_from_the_whole(self):
        self.assertEqual(
            self.woken_through(
                [read("bus", 3, part=True), read("bus", 2, part=True)],
                [read("bus", 1)],
            ),
            "woken through part of bus 5, bus 1",
        )

    def test_says_what_asking_came_to(self):
        asked = [
            procedure(
                3,
                runs=9,
                told_nothing=5,
                asked=4,
                stopped_waiting=2,
                waited_again=again,
            )
            for again in ([1, 0], [2, 0], [])
        ]
        *_, why = table(summary(run_of(asked)), self.HEADING)
        self.assertEqual(
            why.strip(),
            "asked 12 times and stopped waiting on some input 6; waited on every "
            "one again since a run of it made a change 3",
        )

    def test_tells_apart_instances_kept_waiting_for_different_reasons(self):
        mixed = [
            procedure(3, runs=1, told_nothing=1, waits_on_every_input="it loops"),
            procedure(3, runs=1, told_nothing=1, asked=1),
        ]
        _, *why = table(summary(run_of(mixed)), self.HEADING)
        self.assertEqual(
            [line.strip() for line in why],
            [
                "waits on every input, since it loops (1 of 2)",
                "asked 1 times and stopped waiting on some input 0",
            ],
        )

    def test_leaves_out_a_text_whose_every_run_told_something(self):
        tables = summary(run_of([procedure(3, runs=5)]))
        self.assertEqual(table(tables, self.HEADING), [])

    def test_counts_what_evaluates_assertions_in_one_line(self):
        gate = procedure(3, runs=10, told_nothing=4)
        checks = [
            procedure(
                5,
                scope=f"Top.g{instance}",
                construct="assert property",
                for_assertions=True,
                runs=100,
                told_nothing=100,
            )
            for instance in range(2)
        ]
        row, left_out = table(summary(run_of([gate, *checks])), self.HEADING)
        self.assertRegex(row, r"top\.sv:3:10 +4 of +10 runs")
        self.assertEqual(
            left_out.strip(),
            "200 of 210 runs evaluated assertions or sampled value histories, "
            "and are not listed",
        )


class WaitsReachedWhileNotWaitedAt(unittest.TestCase):
    HEADING = "waits reached while not waited at"

    def test_sums_the_instances_of_one_text_and_leaves_out_the_rest(self):
        loops = [
            procedure(
                7, scope=f"Top.g{instance}", woken=2, reached_while_not_waiting=15
            )
            for instance in range(3)
        ]
        tables = summary(run_of([*loops, procedure(9, woken=4)]))
        (row,) = table(tables, self.HEADING)
        self.assertRegex(row, r"top\.sv:7:10 +45 times, and woken +6$")


if __name__ == "__main__":
    unittest.main()
