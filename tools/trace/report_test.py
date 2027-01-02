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


def procedure(line, scope="Top", **stated):
    return {
        "scope": scope,
        "construct": "continuous assignment",
        "name": "",
        "file": "top.sv",
        "line": line,
        "column": 10,
        "runs": 0,
        "told_nothing": 0,
        "woken": 0,
        "reached_while_not_waiting": 0,
        "inputs": [],
        "asked": 0,
        "stopped_waiting": 0,
        "waited_again": {},
        **usage(0),
        **stated,
    }


def read(name, woken, part=False):
    return {"name": name, "part": part, "woken": woken}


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


def run_of(procedures=(), calls=(), scopes=()):
    return {
        "run": usage(0),
        "procedures": list(procedures),
        "randomize_calls": list(calls),
        "scopes": list(scopes),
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
                    procedure(line, runs=cost, told_nothing=cost, **usage(cost))
                    for line, cost in enumerate(costs, 1)
                ],
                [randomize_call(1, [drawn(cost, cost) for cost in costs])],
                [{"scope": f"Top.s{cost}", **usage(cost)} for cost in costs],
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
                inputs=[read(f"Top.g{instance}.clk", 95), read("Top.en", 3)],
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
                woken=sum(one["woken"] for one in reads),
                inputs=reads,
            )
            for reads in each_reads
        ]
        _, woken = table(summary(run_of(readers)), self.HEADING)
        return woken.strip()

    def test_counts_an_input_by_its_name_wherever_an_instance_reads_it(self):
        self.assertEqual(
            self.woken_through(
                [read("Top.en", 1), read("Top.clk", 5)],
                [read("Top.clk", 5)],
                [read("", 2)],
            ),
            "woken through clk 10, an input with no name 2, en 1",
        )

    def test_names_the_inputs_that_woke_it_most(self):
        names = [read(f"Top.{name}", woken) for woken, name in enumerate("abcdef")]
        self.assertEqual(
            self.woken_through(names[:4]), "woken through d 3, c 2, b 1, a 0"
        )
        self.assertEqual(
            self.woken_through(names), "woken through f 5, e 4, d 3, c 2, 2 more 1"
        )

    def test_tells_a_part_from_the_whole(self):
        self.assertEqual(
            self.woken_through(
                [read("Top.bus", 3, part=True), read("Top.bus", 2, part=True)],
                [read("Top.bus", 1)],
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
                waited_again={"a run of it made a change": again},
            )
            for again in (1, 2)
        ]
        *_, why = table(summary(run_of(asked)), self.HEADING)
        self.assertEqual(
            why.strip(),
            "asked 8 times and stopped waiting on some input 4; waited on every "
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
