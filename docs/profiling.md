# Profiling

How to measure where a simulation spends its time, and how to read what comes back. Where the
compiler's own time and memory go is the next section, and needs nothing but the compiler and a
script in this repository.

## Where a compile's cost went

The compiler records its own run when asked:

```bash
./bazel-bin/lyra build --top Top --time-trace trace.json --stats-file stats.json design.sv
```

`trace.json` is a Chrome trace: open it in ui.perfetto.dev, where each thread is a lane and each
span names the stage, unit, scope or function it timed. Its `Total` rows sum each span name over the
run, which is the quickest answer to which step took the time. `stats.json` holds what a span
cannot: each stage's peak resident memory and the bytes the C library's heap had handed out as it
began and as it ended, as LLVM's `-track-memory` reads them, every file each body left behind and
whether this run made it, how many of each kind of thing each body holds in each form it passed
through, how many records of each kind the build holds as the design root starts, how many times
each kind of work ran, and how long every tool the build ran took. What such a tool holds in memory
is not in it: the system's figure for a spawned child starts at the compiler's own peak, so measure
a host compile or a link from outside the run. Spans under 500 us are left out of the trace;
`--time-trace-granularity 0` keeps all of them.

```bash
python3 tools/trace/report.py summary --stats stats.json --trace trace.json
python3 tools/trace/report.py compare base.stats.json stats.json
```

`summary` prints one run; `compare` prints what grew against a base run and exits with how many
things did, so a check can be built on it.

## Where a run's cost went

A program built with `--runtime-statistics` counts its own work and charges its time and memory to
each procedure, `randomize()`, scope and itself; run with `+lyra+stats=<file>`, it writes them as it
ends ([scheduling.md](architecture/scheduling.md) says what each count is).

```bash
./bazel-bin/lyra build --top Top --runtime-statistics -o out/program design.sv
out/program +lyra+stats=run.json
python3 tools/trace/report.py summary --stats run.json
```

`summary` lists the procedures that took the most time, each by its instance, what the source writes
it as and where; the same summed over every instance of one piece of text; and the same summed over
every procedure of one construct, which answers how much of a run its gates, its clocking blocks or
what its clocking events evaluate for its assertions took. Each table prints the 20 rows that cost
the most, and then one line with how many more there are and their share of the whole; `--rows <n>`
prints another number of them and `--rows all` every one.

Where the design randomizes, it says what part of the run that was and lists the `randomize()` calls
that took the most time, each by where it is written, with what one call took and what it asked: the
most bits it had open at once, how often it stated its constraints, and the diagrams, SAT solvers
and SAT questions solving it came to. A call that builds a diagram every time asks something new
every time, and a call with many questions is one whose distributions, soft constraints, or arrays
read past the size they hold are what it costs. Its solvers are about one for each group of
variables, tied together by constraints, that is asked of.

A second table adds up what those calls drew by kind of constraint: how many draws, how many could
not give every solution its chance, the most work that finding what to draw from took (`finding`)
and the work of all the draws (`drawing`), beside how many values of which widths were drawn
together and how many of each operation tie them. No file, place, name or constant of the design is
in it, so that table of a private design can be shown to whoever works on the solver. A kind with
neither a draw nor any finding is one whose call ran out of work.

### Why a procedure ran

The table `runs that told nothing` lists, by written text, the procedures whose runs told no change
to anything waiting and scheduled no update or timer, with what woke them and why they waited on it:

```text
runs that told nothing, by written text: none told a change to anything waiting, and none scheduled an update or a timer
  continuous assignment         top.sv:13:10       1987 of       2000 runs
      woken through clk 1996, en 4
      waits on every input, since it calls a function
  continuous assignment         top.sv:17:10       1000 of       1005 runs
      woken through part of bus 1000, en 4
      asked 17 times and stopped waiting on some input 1; waited on every one again since the inputs it still waited on ran it for nothing too often 1
  continuous assignment         top.sv:15:10         15 of         28 runs
      woken through clk 23, en 4
      asked 6 times and stopped waiting on some input 3; waited on every one again since a run of it made a change 2
```

Read it in three steps.

1. **Were the runs for nothing?** A run that only prints, or that changes a variable nothing waits
   on, such as one only a clocked procedure reads, is counted here too, and it may have been needed.
   A gate whose output never moved was not.
2. **Which input woke it?** Each is named as the text reads it, a port by its own name, the one that
   woke it most first, and inputs past the first four are one sum. `part of bus` is a wait on some
   bits or members of `bus` and not on all of it. `no input 3` is three wakes that came through
   none, where a change made while it ran had it run again.
3. **Why did it wait on that input?** `waits on every input, since ...` is a procedure the run never
   asks, and the reason is the first one met, so rewriting that part may show another.
   `assign gated = gate(clk, en)` calls a function, and `assign gated = clk & en` in its place is
   asked. Any other procedure is asked, once it has run for nothing several times in a row, which
   inputs its result rests on, and stops waiting on the rest until something has it wait on every
   one again. One that is asked often and seldom stops waiting was woken by an input its result
   rests on, or by part of a variable, and a wait on a part is never left. Giving that part a
   variable of its own, as `wire low = bus[0];` does, makes it one that can be.

Procedures of one object that rest on the same inputs run as one, and each is still listed by
itself: with its own runs and time, and with the inputs they all wait on and the wakes of them all.
They stop waiting on an input together, so one that is never asked may do so too, and one whose last
answer still stands is not asked again, so it may stop more often than it is asked. The counts of
the run's own work say how many `reactions running several processes` were made, and under
`joined processes run apart` how many times such processes were run each by itself and why, as where
a `force` may reach what one of them writes.

What evaluates assertions is not listed, nor are the statements their outcomes run. Nothing waits on
evaluating one, so a run of it that told nothing is no run the design could have been written
without. An immediate assertion written inside a procedure is part of that procedure's runs, which
are listed. The table ends with how many runs were left out:

```text
  34 of 172 runs evaluated assertions or sampled value histories, and are not listed
```

The histories are those of the sampled value functions, such as `$past`, which a clocking event
records together with what it evaluates of the assertions under it.

The file holds the same for each procedure by itself, as a row under `procedures`, whose `columns`
name its values. `scope`, `text` and `wait` are positions in the tables of those names, `scopes`,
`texts` and `waits`: where the procedure is, what the source writes it as, and the inputs it waits
on, with `waits_on_every_input` where it waited on every one throughout. `woken_through` counts the
wakes through each of those inputs in their order, and `waited_again` the times it waited on every
one again for each reason in `waited_again_because`, empty where it never did. An input's
`scopes_out` says from where it is named: 0 is the procedure's own scope, 1 the scope around that,
as from a generate block to the module holding it, and `null` a name written in full.

### Changes that reached a process not waiting for them

A process that stops inside a loop is reached by a change of what any of those stops waits for,
wherever it is then: stopped at another of them, in a delay, suspended, or woken and not yet run.
The table `waits reached while not waited at` lists, by written text, how many such visits its
procedures had:

```text
waits reached while not waited at, by written text: a change reached a wait of a process that was not stopped there
  initial procedure             top.sv:3:3             15 times, and woken          2
```

The time of a visit is part of the time of whatever made the change, so it shows in no time of the
process listed here. The counts of the run's own work give the total as
`memberships reached while not waiting`, with the visits of what a declaration's initializer
started, which no procedure runs, beside `memberships reached`, which counts every visit. In the
file it is each procedure's `reached_while_not_waiting`.

### How a call is answered

Two options say how a program's calls may be answered. `+lyra+randomize+nodes=<n>` sets how large a
diagram a call may build, 262144 when not given, and past that raises the work it may do in all.
`+lyra+randomize+uniform` stops the run at the first draw that could not give every solution its
chance, where the run would otherwise warn once for the call and go on.

## Ask what you are measuring before you measure

A program Lyra produces has two halves compiled separately: the design's own code, and the runtime
library it links. The runtime ships optimized whatever built the compiler, so without `--lto` it is
never the variable; with it, it is optimized again at the level `-O` names. The design's code is
compiled unoptimized unless `-O` says otherwise, because iterating pays that compile on every edit.

**A profile of the default build is a profile of unoptimized code**, and its cost distribution is
not the optimized one -- inlining collapses whole layers, and the functions that dominate without it
disappear. Profile optimized builds, or the ranking is of something nobody runs; `--lto` adds the
runtime's own code to what the optimizer sees, and a profile says which of the two it measured.

## Tools

Callgrind, from Valgrind. It counts instructions rather than sampling, so two runs of a
deterministic workload produce the same numbers and a single run is enough. `kcachegrind` opens its
output interactively.

```bash
sudo apt install -y valgrind kcachegrind
```

`perf` is the better tool on bare metal, but under WSL2 the kernel is Microsoft's and does not match
Ubuntu's `linux-tools-*` packages, so it is not part of the standard workflow here.

## Producing something worth profiling

```bash
bazel build //:lyra
./bazel-bin/lyra build --top Top -O2 --lto -o out/program design.sv
```

The cases under `tests/benchmark/` are the designs to measure, each isolating one cost family:
`scheduling/` for the pressure a clocked design puts on the engine, `memory/` and `arithmetic/` and
`control-flow/` for narrower generated-code behavior, `randomize/` for what one `randomize()` call
costs by the shape of its constraints, `lookup/` for what foreign code pays to reach an object by
name, and `compile/` for compile-time rather than run-time cost. Keep to one case across a
before/after pair -- changing it invalidates the comparison.

A case that times a simulation takes its amount of work from a plusarg, so one build profiles at any
size:

```bash
out/program +work=2000
```

Pick an amount that finishes in well under a second natively. Callgrind costs 20-50x, so a workload
that runs for a second natively takes a minute under it.

## Running it

```bash
valgrind --tool=callgrind --callgrind-out-file=callgrind.out out/program
```

Profile the program directly rather than `lyra run`. Valgrind follows only the process it launches,
and `run` builds a program and executes it as a child, so profiling `run` measures the compiler.
Passing `--trace-children=yes` captures both, in separate files, if compile cost is what you want.

Callgrind output is a local artifact; it is git-ignored and belongs nowhere but the working tree.

## Reading it

Two views, answering different questions. Look at both.

```bash
callgrind_annotate --inclusive=no  callgrind.out | head -40   # where instructions execute
callgrind_annotate --inclusive=yes callgrind.out | head -40   # which call paths own the work
```

- **Ir** is Callgrind's own count of simulated instructions. It is deterministic and good for
  comparison, but it is not a hardware counter: cache misses and branch mispredictions are invisible
  to it.
- **Self cost** is Ir in a function's own code. High self cost means that body is expensive.
- **Inclusive cost** is self plus callees. High inclusive cost usually means the function owns a hot
  path, not that its body needs work -- trace into the callees before optimizing it.

Start from the top self-cost entries and walk up the caller chain to find which part of the design
or runtime owns that cost. Standard-library internals near the top are rarely a problem with the
library: they point at allocation churn or an abstraction in the path that reaches them.

A function that is cheap per call but appears high is telling you about frequency, not about its
body. That distinction decides the fix: a costly body wants a better implementation, a frequent call
wants a different algorithm.

## Comparing before and after

Reprofile the same case at the same amount of work and compare both the total and the ranking. A
lower total does not mean the bottleneck moved -- it may have shrunk proportionally and still be
first. If the top entries are in the same order, the shape of the cost did not change.

For wall-clock rather than instruction counts, `hyperfine` compares built programs directly and
reports the spread, which matters because a difference smaller than the run-to-run deviation is not
a difference.
