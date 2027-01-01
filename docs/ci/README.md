# CI Design Notes

## Strategy

Build and test by asking for the whole graph -- `bazel build //...`, `bazel test //...` -- rather
than naming targets, so a new target is covered the moment it exists and no list has to be kept in
step with the `BUILD` files.

One split cuts across that, and what it draws is a subject rather than a price: the merge gate asks
what the path Lyra ships does, and whether the C++ path still builds and runs is asked nightly.
`cpp_tests` asks that of the whole corpus, once per case, `cli_cpp_tests` of what a run does on that
path, `emitted_project_tests` of what a project does once built, and `prepared_header_test`,
`runtime_surface_test` and `values_off_the_stack_cpp_tests` of the header a project is compiled
after, the surface its units compile against and the stack its program takes. All of them carry
`nightly`, `.bazelrc` makes the default set their complement, and `host-cxx-nightly.yml` takes
`--config=nightly`. `--config=full` is both sides. So a developer running the tests locally runs
what the gate runs without naming anything, and the expensive ones are asked for rather than
avoided.

Needing a host compiler is a separate question from being too expensive to gate on, and from where a
test can run. Every program either backend builds is linked by the host C++ compiler, so every
target that runs a design needs one, and a compiler spawned from inside a test is not a Bazel
action: it is whatever the executing machine has on its PATH. The remote image has the platform's
own C++ compiler and no clang, and Lyra takes whichever of the two it finds. A test whose answer is
about clang is therefore handed the clang of the release Lyra links, as a declared input, and runs
remotely like any other: `runtime_surface_test` measures the objects that clang and the executing
machine's GCC produce from an emitted unit, `prepared_header_test` asks its questions of the same
two side by side, and `values_off_the_stack_cpp_tests` builds its program with that clang. That
clang is the compiler and its headers and no more, so a question about what a whole clang
installation does -- its default linker reading bitcode, its sanitizer's headers -- is asked of the
clang a machine has installed, by a test carrying `no-remote-exec`: `emitted_project_tests`, whose
link-time cases compile the runtime beside the design. A target kept out of the gate should be kept
out for its own reason, never for a neighbour's.

A test that keeps several compiles going at once says how many, and is given that many cores. Bazel
runs as many tests side by side as it has cores and reserves one for each unless told otherwise, so
a test that builds at a width of its own takes cores the tests beside it were given, and every one
of them then runs slower than its own work until the slowest runs out of time. Such a target is a
`parallel_cc_test` (`tools/bazel/compiles_at_once.bzl`), which reserves the cores with a `cpu:` tag
and states the same count to the test, and the test hands every build it starts that count or one,
never a width of its own and never "every core", since a machine running other tests is not its own.
Rule A034 of `tools/policy/check_architecture.py` holds the tests and the build files to that.

**What the CLI suite cost was once "a fraction of a minute", and by 2026-09-22 it was 117 s of
processor time and the longest target in the gate -- about four times the corpus run beside it.**
Six of its sixteen cases build an emitted project, several more than once, and they were the whole
of it. None of that is repetition that could be shared: what a prepared header holds is bound to the
paths of the headers it was made from, and every emitted project carries its own copy, so no two
projects can share one. The cost is what those cases assert.

So they are not in the gate, and the reason is their subject rather than their price. What they ask
-- that a directory rebuilds standalone through its shipped recipe, that a second toolchain accepts
the headers and still links the runtime the first one compiled, that a build whose prepared header
is refused still produces a program -- is the same question `cpp_tests` asks, so they are answered
on the same schedule, as `emitted_project_tests`. A change that could break any of it already owes
that schedule before it commits.

The same holds of what a run does on each path. A case of the command line that holds of every path
-- what a run reports and where, what it writes and keeps -- is written once, in
`tests/cli_path_test.cpp`, and held on each path by a target of its own: `cli_llvm_tests` in the
gate, and `cli_cpp_tests` nightly, where each build of the case compiles an emitted project. A build
a test starts has the test's scratch directory as its home, so it keeps what it makes where any
user's build would, in a store only the cases of its own shard share, and a case that needs a store
of its own names one. What remains in `cli_tests` is the command line itself, whatever the path,
each case a few builds of a small design on the backend Lyra ships. Each target in the gate is cut
into shards that run remotely, so it costs its slowest shard rather than the sum of its cases.

What draws the line is a host compiler handed what the C++ backend wrote. A target that reads that
text without compiling it -- whether two compiles of a design write one text, what the text grows by
as a design grows, which units an edit makes again -- asks the compiler about itself, in process or
in seconds, and stays in the gate.

The two sides of `nightly` are complements, so every test target is covered once and none twice.
That is the property to preserve: a new target joins whichever side its tag puts it on, and neither
list is maintained by hand.

One target on the gate's side runs what a reader is handed. `examples_tests` runs every directory
under `examples/` the way its README tells a reader to, from that directory, with a command that
names nothing, so it builds on whichever backend a reader's command would. An example whose
`lyra.toml` the compiler refuses, or whose documented command no longer works, goes red at merge
time. It is one build per shipped example, seconds each, which is why it is not on the other side.
An example there has to end in a failure when what it checks is wrong: the test reads how the run
ended and nothing it printed.

## How the corpus divides into targets

The conformance corpus is one set of cases, and a target is the path that runs it. A case carrying
foreign sources needs nothing a path does not already need -- the compiler that links the program
compiles them too -- so the corpus is not divided any further.

| Target       | Runs             | Where  | At merge time |
| ------------ | ---------------- | ------ | ------------- |
| `llvm_tests` | the whole corpus | remote | yes           |
| `cpp_tests`  | the whole corpus | remote | no            |

`llvm_tests` is therefore the gate, and it grows on its own: `tests/paths/llvm.yaml` records what
that path still refuses, only ever shrinks, and is the measure of how much of the corpus the merge
gate actually covers.

Both run remotely, and remote execution scales out, so what a target covers costs the machine that
asked for it nothing however far it grows. What it costs is how long the slowest shard takes, so a
remote target is cut into as many shards as keep that short: another shard is one more slot in the
remote queue, never another core here. A remote shard is given three cores, and a case compiles its
units one after another, so a shard runs three cases at once; `tests/BUILD.bazel` states the count
once.

## When to run what

Each moment answers a different question, and the answers are not interchangeable.

| Moment     | Question                             | Command                                      |
| ---------- | ------------------------------------ | -------------------------------------------- |
| edit loop  | did that edit do what I meant        | one case, or the binary on one file directly |
| pre-commit | will this land green                 | `bazel test //...`                           |
| merge gate | is `main` still correct              | `bazel test //...`                           |
| merge gate | does it still build under GCC        | `bazel build //... --config=gcc`             |
| merge gate | does clang-tidy find anything        | `tools/tidy/tidy.py`                         |
| nightly    | is the C++ path still correct        | `bazel test //... --config=nightly`          |
| nightly    | is any of it reading freed bits      | `bazel test //... --config=asan`             |
| nightly    | does an answer rest on optional work | `bazel test //tests:llvm_unoptimized_tests`  |
| nightly    | how far does a real design get       | `bazel test //tests:external_design_tests`   |
| nightly    | what does each configuration answer  | `bazel run //conformance/runner:conformance` |
| nightly    | what does `randomize()` get wrong    | `search_randomize`, over classes new to it   |
| nightly    | what ends Lyra in an internal error  | `find_internal_errors.py`, over new programs |
| each merge | how much more work does it make      | `instruction-count.yml`, base against head   |

Pre-commit and the merge gate run the same tests, and that is the whole point: a green run before
committing means "this lands green" only while the two sets are identical. Any change that makes the
local command wider or narrower than the gate turns its answer back into a guess. The build under
GCC and clang-tidy's reading are where the gate is wider, and the section on the gating workflows
says why they are there all the same.

Every run reports every case that fails, the ones someone waits on included. What a test binary is
handed is part of its cache key, and the gate and a local run share every passing result only while
both hand it the same arguments, so an argument passed on one side only makes every test the gate
ran run again on the other. Stopping early would buy little anyway: a passing result is the same
either way and a failing one is never kept, so all it shortens is a red binary's own time, while the
run as a whole still waits on its slowest binary. And it costs the list itself, since every case
after the first failure in a binary reports as skipped, which reads as covered.

On top of the default set, what a change touches selects what else to run:

- **What the C++ backend emits** -- `--config=nightly`, the only thing that compiles emitted text.
  Read this one carefully: it is not "did I edit `backend/cpp`". The renderer is a function of MIR
  and LIR node shapes, so changing one of those shapes changes the emit without touching the
  backend, and a green default run says nothing about whether the result compiles. Emitting one case
  and reading the file catches most of that class in seconds.
- **The foreign boundary** -- the cases carrying foreign sources, which `llvm_tests` already runs.
- **What an emitted project is or how it is built** -- the shipped recipe, what the project is given
  of the runtime, how a prepared header is named, what the shipped runtime headers oblige a unit to
  emit -- `--config=nightly`, which carries `emitted_project_tests`, `prepared_header_test` and
  `runtime_surface_test` beside the corpus. This is the same selection as the line above it, seen
  from the build rather than from the text.
- **The command line** -- `cli_tests` and `cli_llvm_tests`, already in the gate, and `cli_cpp_tests`
  under `--config=nightly` where the change reaches what a run does on the C++ path.
- **A shipped example, its declaration, or the command its README gives** -- `examples_tests`,
  already in the gate.
- **What a repeated construct or a wide type leaves behind when compiled** -- `growth_tests`,
  already in the gate.
- **Which units an edit makes again** -- `incremental_tests`, already in the gate.
- **What a `randomize()` call draws, or what it costs** -- `randomize_tests`,
  `randomize_forms_tests` and `randomize_mixtures_tests`, already in the gate; the nightly search
  dispatched on the branch looks further, at classes the gate's set does not hold, and
  `randomize_forms_of_every_size_tests` under `--config=nightly` at every number of elements up to
  the last listed one before a form is first not drawn evenly.
- **How long an expression the compiler follows** -- `compile_stack_tests`, already in the gate.
- **Anything else** -- HIR, MIR, LIR, the execution backend, the runtime value library -- the
  default set is the whole answer.

As the LLVM path fills in, this shortens rather than grows: `cpp_tests` stops being the backend
under test.

## What a design's size may cost

The corpus cannot say what a compile costs: a compiler that writes a file per repetition, or
declares a loop in the square of its count, passes every case and is fast on each. Nor can one
compile, at any size. So `growth_tests` compiles each design under `tests/growth/` at one size N, at
one and a half times it and at twice it, on both backends, each run asked for its statistics, and
holds the largest run to the smallest: what it left behind grown by what the design says its extra
steps add.

**What a compile spent -- a stage's time, its peak memory -- is not held**, though the runs report
both. A test gives one answer for one tree, and those two are read off the machine running it as
much as off the tree, so a busy executor moves them from one run of the same tree to the next. A
stage whose time grows faster than its size is still a defect, and it is found through the work it
counts instead: every walk of an arena or a pool of Lyra's own is counted where it steps, and so is
each read of a scope's members out of the front end, each under the stage doing it, named
`stage.kind` -- `hir.entries walked`, `mir.entries walked` -- so a square in one stage is not buried
under the others' linear work. LLVM counts nothing of its own work here, so what sends its passes
over a body again is counted in the code handed to it: `llvm.backward branches`, which only a loop
adds to. A search through a container of the standard library is counted by nothing, so such a scan
is found by reading the code, never by this test, and a lowering asks for one of many things by its
key, through a map or a keyed pool.

A kind of work a design names without a count is held to its later steps doing no more than its
earlier ones: what each step from 1.5N to 2N added is no more than what each step from N to 1.5N
added. Work that grows with the size passes this however much work every size shares, where a ratio
of two runs lets a large shared part hide a square; work that grows with the square of the size
fails it.

A count the source text writes out -- the members of a structure or a union, the operands of a
chain, the arguments of a call, the ports of an instance -- is no parameter the language can
generate from, so a design may write one as `[[piece|separator]]`: the harness writes the piece N
times, joined by what follows the last `|`, with `{i}` in it each step's index and `{last}` anywhere
the last one's. The designs written that way reach every member and operand they declare, which is
what the emitted code does and what a test reaching only the first and the last would not.

A design states one thing and takes N steps of it, and its own file says what one more step adds.
Most say nothing, because a step of theirs repeats what is written once, and repeating adds nothing.
A design whose steps are unlike one another -- a width that follows the index, a child handed a
different size -- carries a `// @each-adds:` line naming each kind of thing a step is worth, with
how many where the source shows how many: one procedure written is one callable. What a compile left
is read from the statistics as every kind of thing its units hold in each form they pass through,
and what it did as every kind of work it counted, so the check names no kind itself. A kind the
design does not name must not follow N, and one it names must follow N as named; a count is held
exactly, and the difference of the two runs holds nothing that does not depend on the size. So a
kind of thing the compiler begins to make once per step is held from the day it is reported, and a
statement in a design cannot outlive what it speaks of. How deep the text a unit writes nests at the
deepest is read off that text and held as one more such kind, which no design names: every compiler
reading the text bounds its depth, and nothing bounds a count a design chooses.

Bytes are the one size among the counts, and they are held, like every count, by what the larger run
left beyond the smaller, so what both runs leave alike cancels however large it is. A design that
does not name them may leave less than one byte more a step, or less than one bit where its size is
a width, which its file says with `// @counted-in: bits`. The least a step can leave is a byte of
one more thing or a bit of a wider value, and what a file spends carrying the size it was compiled
at is a few bytes whatever the size, which the sizes are chosen to stay above. One that names them
must leave more, and how much more is not held, because what a body is made of follows how much the
source wrote. What holds such a design is the counts, and so a cost that grows faster than its size
in bytes alone is not seen there. The statements of the bodies a unit holds are one of them. A
declaration the compiler describes by data and one it states code for both leave bytes, and only the
statements tell the two apart. A report of a departure gives the numbers behind it, and for bytes
how much a step and in which files, so a record line is read before it goes.

A design may also say how much more its program holds as it runs, and is then run and held to that.
Where what it holds is what bodies keep on their frames, `// @built: optimized` in its file has the
program optimized, since without that no two values share storage, whichever of them is in use.

Where a design departs from its statement today is recorded per path, in
`tests/paths/<path>.growth.yaml`, beside that path's refusal and defect records and by the same
rule. A design is held to exactly what is listed for it: something new departing fails the run, and
so does something listed that has stopped, until it goes. So the file only shrinks, and what is left
in it is what that path still owes.

## What an edit may cost

A build after an edit makes again the bodies that now mean something else, and no others. The corpus
cannot say whether that holds, and neither can one build. So each case under `tests/incremental/` is
one design twice, `before.sv` and `after.sv`, and its first line names, by the definition each is a
body of, the bodies the edit gives another meaning. A body is named by the code it states, so a body
whose code changed is one of another name, and only its definition pairs it with the body it
replaced. `incremental_tests` builds the design as it was and then as it is, on both backends, and
holds the bodies the second build made to that line. On the execution backend the two builds share
one store of kept objects and the second build's own statistics say which bodies it made; the C++
backend keeps no object, so there a body is made again where the text its translation units are
handed differs.

A case states one kind of edit -- text moved down, a comment added, a name changed, a body changed
that nothing else reads -- so what the record names is that kind. An edit that is not about where
text sits keeps every line where it was, because a body that follows its position would otherwise
answer for every case. The record is `tests/paths/<path>.incremental.yaml`, held by the same rule as
the growth record: `made X` is a body of the definition `X` made again that the edit left meaning
what it did, and `kept X` one kept that it did not.

## What `randomize()` may draw

The corpus states what one class's constraints ask, and what goes wrong is a mixture of constraints
nobody wrote down. So `randomize_tests` makes classes from numbers and holds each to all it may
draw: a class is a few variables of a few bits, so every assignment of them is listed, the chance
each has under LRM clause 18 is worked out from that list, and the program's own draws are held to
it, both to what may not be drawn and to how often the rest is. Neither side is another simulator's
answer.

The gate runs a fixed set of numbers, so a class it passes stays passing, and
`tests/paths/llvm.randomize.yaml` names the numbers the path gets wrong, with what is wrong of each.
It is held as every record is: an entry that stops being true fails the run until it goes. A number
is one class for as long as the generator is unchanged, so a change to the generator is a change to
every number, and the record is written again with it.

A class found there or by the nightly search is looked at by itself with the search program, which
leaves out of each one whatever it is still wrong the same way without, and prints those by what
they have in common:

```bash
bazel build //tests:search_randomize
./bazel-bin/tests/search_randomize 439 1 1   # first number, how many, programs at once
```

Classes that small never meet the sizes a testbench asks for, so `randomize_forms_tests` holds each
form of constraint Lyra promises to draw evenly
([verification_constructs.md](../architecture/verification_constructs.md)) to that promise at 2, 8,
13 and 32 elements of 8, 16, 32 and 64 bits. Every value is held to a second statement of what is
legal, in C++, and at the smallest size how often each is drawn is held to the list of legal ones,
or, where a form is drawn by weights, to a sampler written for it.
`tests/paths/llvm.randomize_forms.yaml` names the sizes that fall short, and how: with no answer, or
not drawn evenly, with a sixteenth of the nodes `+lyra+randomize+nodes` allows by default, or taking
more work than is promised, which the run's own statistics count. What a size that is not even draws
is still held to being legal. The nightly `randomize_forms_of_every_size_tests` asks the same of
every number of elements up to the last of those sizes before the first with no even draw, and
compares that one with a sampler written for the form.

`randomize_mixtures_tests` holds every set of up to three ordinary relations to the same promise, at
8 and 32 elements of 8 and 32 bits, taking the run's word that its draws are even.
`tests/paths/llvm.randomize_mixtures.yaml` names the least sets that fall short and the sizes they
do so at; a set that holds one of them is not asked at those sizes. So a line that goes, because
what it named was fixed, may bring others: a larger set now asked that falls short by itself is
recorded in its place. To add a relation, write it once in SystemVerilog and once in C++ in
`tests/framework/random_form.cpp`, met by the values the others are met by, and record what the run
then finds.

## How much more work a change makes

Every test above asks whether something is right, and a change can pass all of them while every
program Lyra builds does a tenth more work. What says so is a count: `instruction-count.yml` builds
the compiler at a change and at the revision before it, and counts under callgrind how many
instructions each of them costs on two kinds of measurement, split the way rustc-perf splits its
benchmarks.

The real designs `tests/benchmark/designs.txt` lists come first, because they are what someone
building a design waits on: cases of Verilator's benchmark suite, each declared as
`external_design_tests` declares it, and counted whole on the execution backend -- the instructions
Lyra executes building it as an edit loop builds, and those its program executes running the case,
built as a long run ships it. Counting runs a program about fifty times slower than running it, so
the list holds the designs whose count of both compilers fits about half an hour, and each is a job
of its own. The corpus cases come second: each is one cost family, counted on both backends, and
what it says is which path a real design's move came from. Two counts at an amount and at twice it
are differenced, so what a run does once, starting and constructing the design, cancels exactly. A
case's hand-written C++ program is counted in each run too, so each run's own report sets Lyra
beside it, and is left out of the comparison, being the same program at both revisions.

A count is the same however loaded the machine is, which is why it can say what a timing cannot: a
change of a few percent stands out on a runner whose wall clock moves by half from one night to the
next. It is not the same on every machine, though -- the C library picks its copy routines by
processor, and the runner image moves its compiler and standard library on its own schedule -- so
the two counts of each measurement are taken in one job, on one machine, and no count is compared
with one taken in another job. What is kept is each merge's two sides together, as a git note on the
merge under `refs/notes/instruction-counts`, and what compares across days is a merge's head over
its base: over a range of merges, the product of those is how far the range moved, whatever runner
each merge was counted on. `tools/bench/count_history.py read A..B` fetches the notes and prints
each merge's change, the product, and every merge in the range it has no counts of, which the
product leaves out. The LLVM compile-time tracker keeps its measurements in a git repository of
their own for the same reading; it runs on one machine and can keep counts alone, which a pool of
runners cannot. A dispatched comparison keeps no note, since what it compares is not a merge.

A design's build is also split by stage -- the front end, declaring units, lowering to HIR, MIR and
LIR, emitting LLVM IR, generating the object, and the rest -- each counted as everything the
function that begins it executes, as the compiler's own trace names the stages. So where a build
moved is read off the same two counts, as rustc-perf reads it off the compiler's self-profile, and a
stage is never marked: work moved from one stage to another is no move of the build. Two builds'
stages are compared only where both were split into the same stages, since a stage one of them lacks
puts its work in that one's rest. Both are split by one table, `run_benchmarks.py`'s, so a stage the
table names and head's profile does not have is a measurement lost: on a merge, a stage's function
was renamed and the table was not. A corpus case that randomizes is split the same way, by what
solving one call took, since a call's cost is of parts that move apart: the diagrams built, the SAT
solver asked, the rest of solving, the answer written back, and the constraints stated.

A measurement is marked where it moved by two percent or more, or where the parent counted it and
the change could not. Two counts of one compiler agree to a few hundredths of a percent of the
count, which is far under two percent of a total. A corpus case reports a difference instead, and
what a build does before any of the design can be nearly all of each count, so the same few
hundredths can be most of the work counted. So each corpus case is counted twice at its lower
amount, and the disagreement, as a share of the work, is the case's resolution. A case whose
resolution is past a third of two percent is not counted, since a number it reports moves by itself
as far as any change would move it.

It is not on the path a change takes to merge, since the question is not one a merge waits for. A
merge to `main` is counted against its parent, so each count belongs to exactly one pull request,
and the table is the run's summary: the real designs whole, and of the corpus the cases marked, with
every case below them, collapsed. Nothing is posted on the pull request, since a comment there
notifies its author of every merge's numbers, and a notification that comes with most merges buries
the ones a person has to answer. A branch expected to move one is counted before it merges by
dispatching the workflow on it, against the commit where it left `main`. A dispatch that names two
commits compares those. What is counted is head's, in the forms head reads -- its corpus, its list
of designs, and each design declared from its pin of the suite in the project file it reads -- since
that is what the compiler is handed, and base is handed the same. Only what counts it,
`tools/bench`, is the commit the workflow runs from, as rustc-perf's collector is kept apart from
the compiler it measures. So two old revisions are counted and split by stage as a merge is today,
and a branch that changes how things are counted is dispatched from itself. A stage whose function
an old head predates is listed as not counted on head, as it would be on a merge, though there it
says only that the compiler is older than the table. A head whose cases or declarations are in a
form the runner no longer reads, or that refuses an option the runner passes, cannot be counted at
all.

The job goes red only where counting itself broke: a job that counted nothing, or a note that could
not be kept. What a count says never fails it. A count that rose is a statement about the change,
and a measurement head could not count is listed under the table, but both are read from the notes
across every merge since they were last read, the way rustc-perf's weekly triage reads a week of
merges at once. A red mark on one commit could not serve that reading. A case that cannot be counted
on either side would have been red on every merge, and such a red says nothing about the change it
marks; most of a month of red runs here were two such cases. A measurement head lost is not marked
where base could not count it either, because nothing about it changed. A duration is never failed
on, because it reports on the machine. Being red holds up nothing, since the job is not one a merge
waits for.

The host compiler a build starts is not counted: tracing it would cost fifty times a compile that is
most of a build, and what Lyra hands it -- how many files, their size and how deep they nest -- is
held by `growth_tests` along the `cpp` path.

## What a real design stops on

The corpus states the standard a clause at a time, and each case is one small unit. What stops a
design someone wants to simulate is a hierarchy, a size, or a way of writing that no case thinks to
write. So `external_design_tests` asks whether a design that works for its authors works when
somebody brings it to Lyra, of the designs of Verilator's benchmark suite and those of the suites
described further down. A design is therefore built from the text its authors give a simulator that
follows the standard, and everything Lyra has to be told beyond that is listed, each with its
reason, because it is what a user would have to find out.

Each case is a configuration of a design built once and a test run on it, so one costs minutes and
gigabytes, and which cases of each design are run is Lyra's own choice, listed in
`tests/external_designs.yaml`. A case is built on the execution backend, run with the suite's
arguments, and judged by everything its authors wrote to judge it. The run has to end well and
report no error: a failed assertion and `$error` leave a run to finish and exit well (IEEE 1800-2023
16.3, 20.10), so the exit alone would pass a design that found itself wrong. Then it is held to the
suite's own check -- the program it names for the output, then the cycles of the main clock it
states the run takes, within one clock either side. `design_run_test`, in the gate, holds the
harness to that judgement on designs of a few lines. The suite's count is what one simulator
reached, and where a run ends can move by a clock with an order of processes the standard leaves
open (IEEE 1800-2023 4.7). A run that ends in a process the counted edge wakes counts that edge or
not, and a counter waiting on a net's falling edge may or may not take the net's first value at time
zero for an edge. A difference of more than a clock is other work, which is what a comparison of
speed has to rule out. A design of the suite that the list names no case of fails the run, since it
would otherwise be left out of every run with nothing saying so, and so does a case the suite does
not have, or a design it does not hold.

Nothing of Lyra's is kept in the suite. `MODULE.bazel` names one commit of it, and the test writes
each design's declaration from the suite's descriptor. That descriptor holds the design as Verilator
is given it, which differs from what its authors give any other simulator, so
`tests/external_designs.yaml` states the difference: the macros the authors' own flow defines and
the descriptor does not, such as one that turns the design's assertions on, and those the descriptor
defines for Verilator alone. The macros Verilator predefines are not defined, except for a design
whose authors write no branch for any other simulator. A design whose own sources turn its
assertions off keeps them off. Two things are said of every design: its files are one compilation
unit, and, where the sources state one time scale and leave other elements without, that time scale
is for all of them.

How fast a design runs beside another simulator is a different question, which needs the same text
on both sides, so it is asked elsewhere and never of these runs.

Anything applied on top of that commit is a patch `MODULE.bazel` names, which opens with what it
changes and why, as LLVM's test suite keeps the changes it makes to the programs it carries. One
kind puts back a file of the design the suite left out because Verilator does not read it, from the
revision the suite took the design from. Where what was left out cannot be put back, a program of
the authors' that a testbench runs being the case met so far, another kind leaves out the step that
needs it, provided no test the suite holds reads what the step makes. The last is a correction. The
suite's testbenches were run on one simulator, which keeps no unknown value and runs the processes
one event wakes in one order, so one can ask for what the standard does not grant, and a design
stopped there is measured on nothing. Such a correction is right for any simulator that follows the
standard: a fix the design's own authors made later, or one argued from the clause with a case of
the corpus holding it. It may be offered to the suite as well, and is dropped once the named commit
contains it.

A text the standard does not settle is not corrected, since its author is not wrong either, and
neither is a forbidden text Lyra runs as an extension when asked
([`language_conformance.md`](../architecture/language_conformance.md) says when that is so), nor a
forbidden text that is its author's where the front end has an option that reads it. The front end
refuses each unless asked, so the design is built with that option, which is how someone who cannot
edit the design builds it, and what stands behind the text is still measured. That holds only where
the text means one thing under every reading the option could give it and the option lets nothing
else in the design through; where the meaning would depend on the reading, the case stops there. The
options each design is built with are listed with it in `tests/external_designs.yaml`, and one a
design no longer needs fails the run until it is taken out. A design written in a dialect of
execution Lyra offers as a build option
([`language_conformance.md`](../architecture/language_conformance.md) consequence 7) is built with
that option, listed there apart from the front end's; whether it is still needed takes a whole build
to answer, so no run asks it.

A step that asks for more memory than the smallest machine these run on holds stops the case there,
as the same design does on every machine. Each build compiles a fixed number of units at once, so
how wide a build ran does not differ from one machine to the next either. Time is not like that. How
far a step gets in a given time turns on the machine running it, and one tree has run a design more
than twice as far in the same time on one night as on the next. So a case has one limit, the time
its test is declared to take, the same in every run of it and well past the slowest case measured,
and what it catches is a case that will not end. A step still going when that is up fails the case
whatever the record says of it, since a duration is no stop a record can hold; LLVM's lit reports a
timeout the same way, as a failure of its own that no expected failure covers. The step is asked to
end before it is killed, and a run says the simulation time it had reached and the procedure running
then, which tells one that hangs from one slower than anything measured. How fast a design runs is a
question for a count and never for a duration, which the instruction count above answers for the
designs it lists; here a design that runs is held only to getting all the way. How long each case
took is printed beside how far it got, and a case that stops keeps the directory it was built in and
names it, while one that gets all the way leaves nothing behind.

A suite that ships sources and no description of its own is described in
`tests/external_design_suites.yaml` instead: the supported libraries every case of it takes, by
version, and each case's own files, runs and check. The harness knows the shape of such a
description and nothing of any one suite. Today it holds the UVM class library, on which most
testbenches are written, because what breaks a testbench is a class library's way of writing --
handles, parameterized classes, a factory, objections -- which neither the corpus nor a design of
the benchmark suite writes. UVM 1.2 ships examples its authors run on every simulator, each with a
Makefile saying what it compiles, which runs it makes and how a run is judged; each of its cases is
read off one of those Makefiles, and judged as it judges, by the report server's summary saying
exactly the expected counts of errors and fatals. uvm-core, the library of IEEE 1800.2-2020, ships
no examples, so its cases are tests of this repository under `tests/uvm`, judged the same way. Each
case takes UVM as a user does, from the port Lyra ships with its C -- a uvm-1.2 case by
`uvm = { version = "1.2" }`, a uvm-core one by `uvm = { version = "2020.3.1" }`. The UVM 1.2
examples and both libraries are fetched at a pinned release, as the benchmark suite is, and of the
libraries only the files their ports add and the patches they state are kept here.

It holds Ibex too, a RISC-V core its authors develop against several simulators, with the system
they ship to run a program on it. That system's top makes its own clock and reset, so nothing of
Lyra's stands around the design. Ibex ships the program as C, so what it compiles to is kept under
`tests/ibex`, and a run is held to the log the core writes being what that C prints.

Where each case stops is recorded in `tests/paths/llvm.external_designs.yaml`, and a case is held to
exactly what is listed for it, so the file is the account of what stands between Lyra and each
design. Two things keep the target out of every run that does not name it. The suite is half a
gigabyte to fetch, and a target that a tag filter leaves out is still analyzed, which is what
fetches; `manual` is the tag that prevents that. And one case is minutes, so the nightly gives each
its own job.

## The corpus runs the program a user builds

A case on the LLVM path is built into a program and that program is run, which is exactly what
`lyra run` does for a user -- so the gate measures the artifact that ships, linked against the same
static runtime library, rather than some other way of executing the same module.

The one thing this leaves out is optimization: the corpus builds at the default level, and `-O`
optimizes. An optimizer is free to do anything at all with a module that contains undefined
behaviour, so an optimized build and an unoptimized one can disagree where the emitted module is
already wrong in a way one of them happens not to expose. That is not a statement about IEEE 1800,
and it belongs in the same place the C++ path is heading: a small set of designs, run for the
artifact rather than for the claim.

The C++ path is on its way out of this table. Its subject is not what IEEE 1800 requires -- the
execution backend answers that -- but whether an emitted project still builds and runs under a host
toolchain, which makes it a tool test rather than a conformance path. When the execution backend
covers enough of the language, it stops running the corpus and becomes a small, explicitly chosen
set of designs -- which is what `emitted_project_tests` already is, so the two become one target
rather than the corpus shrinking into a new one. Nothing in the corpus has to change for that,
because no case names a path.

## Gating workflows

Each runs on pull requests, and all but `exception-policy.yml`, `architecture.yml`,
`runtime-abi.yml` and `tool-tests.yml` on push to `main` as well.

Every job of every workflow names its runner's Ubuntu release, `ubuntu-24.04`, rather than
`ubuntu-latest`. The image moves its compiler, its C++ library and the release apt.llvm.org has to
publish for on its own schedule, and a job whose machine moves under it goes red on a change that
touched nothing of it: when `ubuntu-latest` became 26.04, the formatter could not be installed and
the GCC build found headers its toolchain does not declare. Moving to a newer release is a change of
its own, made to every job at once.

The account runs only so many jobs at once, and a job past that waits, whichever workflow it is of.
The two workflows that start many long jobs, `external-designs-nightly.yml` and
`instruction-count.yml`, therefore each queue their runs and bound how many jobs one run has going,
so what they hold does not grow with how many branches and merges ask. Their answers come later on a
busy day, and a pull request's checks find runners free.

| Workflow               | What it enforces                                                                          |
| ---------------------- | ----------------------------------------------------------------------------------------- |
| `bazel-build.yml`      | `bazel build //...` with warnings fatal, the default set, the graph under GCC, clang-tidy |
| `cpp-style.yml`        | `clang-format` over `src include tests`, plus C++ style policy                            |
| `bazel-lint.yml`       | `buildifier` formatting and lint warnings                                                 |
| `md-format.yml`        | Prettier over every markdown file                                                         |
| `ascii-policy.yml`     | ASCII-only, on the diff against `origin/main`                                             |
| `exception-policy.yml` | The thrown-type policy, on the same diff                                                  |
| `architecture.yml`     | Layer boundaries, what a test reserves of the machine, and a test for every refusal       |
| `docs-policy.yml`      | The doc claims a machine can settle (paths, links, indexes)                               |
| `pinned-sources.yml`   | The front end's pinned commit is on the fork's branch for its release                     |
| `runtime-abi.yml`      | Each runtime entry is declared, defined and published alike                               |
| `tool-tests.yml`       | What `tools/trace/report.py` prints of a run's statistics                                 |

`bazel-build.yml` runs its two commands as steps of one job rather than as two jobs. The separate
durations are worth having, but a second runner would not inherit the first's analysis: Bazel holds
that in its server's memory, no cache moves it between machines, and it is the dominant cost here --
around fifty seconds against a critical path of one, because both commands find every action already
cached remotely. One job keeps the two durations honest, since the first pays for analysis once and
the second then reports what running the tests costs. A compile failure still shows as the build
step going red.

What it builds and tests is optimized with every assertion kept, which `.bazelrc` makes the default.
The tests are mostly the compiler running, so an unoptimized one is what they would wait on, and the
assertions are LLVM's checks of what Lyra hands it. The compiler also reports of an optimized build
what it does not of an unoptimized one, because what it concludes about a value after inlining
exists only there; with warnings fatal, the gate finds such a report rather than a scheduled job
that starts from `-c opt`.

Its third command, `bazel build //... --config=gcc`, is a job of its own. Lyra is built by the
pinned clang and by GCC, each warns of things the other does not, and every warning is fatal, so a
change is clean only when both build it. The job builds under the remote image's GCC, unoptimized,
and runs nothing, since the tests already ran under clang. It executes remotely beside the other
job, so it adds work to the remote queue and no time to the gate, and the same command reproduces it
wherever a key is set. That GCC exists only in the image, so with no key the job builds nothing and
says so.

Its fourth, `tools/tidy/tidy.py`, has clang-tidy read every C++ file the build compiles, with every
check `.clang-tidy` names, and one finding anywhere refuses the change. The whole tree is asked for
because a change to a header can bring a finding to a file the change never touched, and a finding
nothing refuses is one nobody reads. No scheduled job reads the tree besides, since there is nothing
left for one to find.

One of the checks holds a file, header and source alike, to including what it uses. A file that
reaches a name through a header it included for something else builds until that header stops
including it, and then a change that never touched the file breaks it. `tidy.py --add-includes` adds
what is missing.

The build does the reading, as an action for each file (`tools/bazel/tidy.bzl`), remotely and kept
in the shared cache, with the clang-tidy of the release that compiles Lyra. So a change is answered
within the gate's time: only what it reached is read again, one source in under a minute, and the
whole tree, which is what a change to a header everything includes comes to, in about three. What
makes that so is the static analyzer's shallow mode, since at its default depth it took minutes over
one source where every other check together took seconds.

A header is read on its own and again with each source that includes it. On its own it answers for
what it includes itself; what a template in it does is known only where a source uses it. Only
Lyra's own headers are read so, never the C++ library's or a dependency's.

## Nightly workflows

These run on a schedule and on demand rather than per merge, and each gates its own run, on what its
paragraph below says. A job that only reported would be read by nobody. Each carries `-nightly` in
its file name and `(Nightly)` in its title, so a listing of the directory separates them from
everything that runs per change without opening any of them. The suffix states a property rather
than distinguishing a variant, and that is the whole of the convention: there is deliberately no
non-nightly sibling of any of them. One that gained a sibling would be the same subject at two
cadences, which is a reason to reconsider the split rather than to name around it.

`host-cxx-nightly.yml` runs the `nightly` target. It **gates its own run**: a corpus case that stops
passing is a regression, and a red nightly is the thing to act on that day. Its actions run on the
runner, under the clang installed there, and they keep their results in the shared cache where the
key is set, so a night compiles what changed rather than the whole of Lyra and LLVM on four cores.
No scheduled job compiles the corpus's emitted text under GCC; what this job holds of that is that a
unit GCC compiles finds in the library every name it calls, which `runtime_surface_test` reads off
the objects.

`asan-nightly.yml` runs the merge gate's own set under the address sanitizer -- the gate's set and
not the `nightly` complement, because the compiler it is watching is exercised there rather than in
the program the host-compiling group builds. The C++ backend's render is among it, since
`repeatable_emission_test` writes every corpus case's text in process; how the driver builds an
emitted project is not, since every target asking that is on the other side. It **gates its own
run**, for the reason the host C++ one does: a sanitizer report carries a stack trace and names a
defect. What makes it worth a nightly at all is that the class it catches is invisible to every
other job: a read of memory that is gone usually reads what was there, so a green ordinary run is
consistent with the code being wrong. Under the sanitizer such a read is reported on every execution
that makes it; what the job still cannot see is an execution the corpus does not reach. Under it the
corpus builds every program it runs with `--sanitize address`, so the job watches what the compiler
builds as well as the compiler: about half of the lifetime defects so far were in generated code or
in the runtime a program drives. The compiler's own IR pools are not in that class, since they never
move what they hold ([`lowering_organization.md`](../architecture/lowering_organization.md), Pool
Selection). It runs on the Lyra the pinned clang builds, under remote execution where the key is
set; GCC builds Lyra only for its warnings
([the-pinned-clang-builds-the-lyra-that-is-run](../decisions/the-pinned-clang-builds-the-lyra-that-is-run.md)).

Three things about it follow from what is instrumented. A program the corpus builds is checked
because it asks to be, never because the compiler around it is: the runtime library it links is the
one built for the sanitizer it names, and what such a program finds that is not fixed at once is
held in `tests/paths/llvm.address.defects.yaml`, since the same case passes in every other run. And
the targets tagged `cost` are left out of its set: each bounds what the compiler, or a program it
built, costs as it ships -- time, stack, memory -- which is not what a sanitizer build is. And every
size's time limit is doubled, since the instrumentation makes each test about twice as slow and
Bazel's override of the limits is meant for a condition known to be slow.

`unoptimized-nightly.yml` runs `llvm_unoptimized_tests`: the corpus on the LLVM path, built with
every optional rewrite of MIR skipped and no process stating a hint to the run, held to the path's
own records. It leaves out `tests/choices/`, since where the standard leaves an answer to the tool
-- the order of a pass among them -- that work is what made the choice. That work exists only to do
less work, so the gate's run, which always has it, cannot see an answer that rests on it. It **gates
its own run**, since a case answering differently here is a defect in that work. It is `manual`, as
`external_design_tests` is, because it asks nothing of the change in front of it.

`external-designs-nightly.yml` runs `external_design_tests`, one job per case, with the compiler
built optimized. It **gates its own run**: a case that stops somewhere other than where it is
recorded as stopping is either further along, which is an entry to update, or a regression, and one
with a step still going when its time is up is red until it ends. One that newly stops at its check
is read against the standard before it is called either, since the check is the suite's and was
written for another simulator. The jobs are the cases the test itself lists, so a case a suite gains
is run without this file changing.

`conformance-nightly.yml` judges every case of the conformance suite on each configuration a record
is published for: Lyra on its C++ path, Lyra on its LLVM path, and a pinned Verilator release, each
a job of its own that writes the run as a JSON record and keeps it as an artifact. The Verilator job
builds nothing of Lyra, so it also asks that the suite stands alone. It **gates its own run** on the
harness alone: the runner exits non-zero only where it could not hand a case to the tool or write
the run's results, so red means the suite or its harness failed on that configuration, never that a
tool gave a verdict. It is a nightly and not a check on a pull request because how long it takes is
the tools' and the host compiler's over the whole suite, which no merge waits on.

Its last job publishes the night, and runs only where every configuration's job succeeded, so a
night is published whole or not at all and the site keeps the last night that was. The publisher
(`//conformance/publish:publish_records`) refuses a record that is not a run of the whole suite at
the commit the workflow checked out, and refuses the set where two records are of one configuration;
otherwise it writes the night into the site `conformance/site` builds, which is deployed to GitHub
Pages. Pages is set to take its site from a workflow, so this job is the only thing that changes it.
The site shows the latest night only: whether a change made Lyra regress is the merge gate's
question, answered before the change lands, and a record of an earlier night stays an artifact of
its own run.

`randomize-nightly.yml` asks what `randomize_tests` asks of classes no run has had: each night takes
the next few thousand numbers, counted by the workflow's own runs, and the summary names them, so a
night is repeated by dispatching it with its first number. It **gates its own run**: it is red where
any class is drawn otherwise than its constraints ask, and its summary is each kind of thing found,
with the smallest class that shows it. It holds no record, since the numbers are never the same
twice, so it stays red while a kind of defect the gate's record names stands. It is a nightly
because what it finds need not be the doing of the change in front of it.

`mutated-cases-nightly.yml` asks whether any text ends Lyra in an internal error, a signal or no
answer. `tools/mutate/find_internal_errors.py` replaces pieces of a test case's syntax tree with
others of the same kind and lowers the result as far as LLVM IR, and again as far as emitted C++.
Lyra owes every such program a design or a diagnostic, legal or not, so nothing has to say what the
right answer is. It **gates its own run**, and its summary holds the least text that fails in each
distinct way and the seed that repeats the night. It holds no record: a failure found is fixed, with
a test case of its own. It is a nightly for the reason the one above is. A third stage runs each
program too, which finds what only linking or running does and costs several times as much, so it is
asked for by hand:

```bash
pip install pyslang==12.2.0   # the front end's version, which decides what a seed makes
python3 tools/mutate/find_internal_errors.py -o found --stage run --count 5000 --seed 1 -j 4
```

`benchmark-nightly.yml` builds every case under `tests/benchmark/` on each backend and times it
beside Verilator on the same sources where the case has no foreign code, and beside the case's
hand-written C++ program where it has one, giving each tool the amount of work it needs to reach the
same duration. It gates its own run on a narrower claim than a timing: a case that fails to build,
fails to run, or outlives the time limit is red, and so is a hand-written program that prints
something other than Lyra's, while the rates themselves are printed for a reader. Failing a run on a
rate would be reporting on the machine that ran it. Such a case costs only itself: the runner goes
on to the others and exits non-zero only after printing its report, so a red run's summary still
carries every rate that was obtained and names each case that has none, with the step that failed,
how it ended, and the last lines it printed.

The comparison it prints needs no stored history, which is what makes it worth running unattended:
both tools are measured on one machine in one run, so the ratio between them survives a slow runner
and a change of runner in a way an absolute time does not. Whether _one change_ regressed is a
different question, and the instruction count above answers it.

## What is deliberately absent

**A timing per change.** A timing carries a regression only once something compares it to the same
case before the change, and on a shared runner the two differ by more than most regressions do, so
the comparison would need repeated runs and a statistical threshold before it said anything. The
instruction count needs neither, because it does not move with the machine's load; that is why the
per-change job counts and the nightly times.

**A standing diagnosis job.** One lived here, comparing a cached compiler's artifacts against a
freshly built one to chase a specific incident: a build that selected AVX-512 and produced a binary
that died on a machine without it. Every fact it rested on -- an environment variable, a marker
string, a library name, the emitted binary's name -- had since stopped being true, and it had been
disabled long enough that nobody noticed. A diagnosis job is written against the failure in front of
you, and keeping a disabled one costs more than writing the next one, because a stale one has to be
disbelieved before it can be replaced.

## Remote execution

Every flow that can run remotely takes its flags from the `BUILDBUDDY_API_KEY` repository secret.
With the secret unset -- a fork, or a dispatch without secret access -- the same commands run
locally. Nothing requires an account.

A flow running one bazel command builds them inline:

```bash
RBE_FLAGS=""
if [[ -n "$BUILDBUDDY_API_KEY" ]]; then
  RBE_FLAGS="--config=rbe --remote_header=x-buildbuddy-api-key=$BUILDBUDDY_API_KEY"
fi
bazel build -c opt //:lyra $RBE_FLAGS
```

The job of `bazel-build.yml` that builds and tests runs two, and `instruction-count.yml` builds at
two revisions, so each appends them to `.bazelrc.user` instead -- the untracked layer the build
configuration already reserves for one checkout's own key. Two command lines can drift apart; one rc
file cannot, and flags that differ between the two invocations would throw away the analysis that
keeping them in one job exists to share.

The pinned clang builds Lyra remotely and locally alike, and so do the C library and the C++ library
it compiles against, which the build makes from source at the versions the target platform names. So
a remote build and a local one compile the same thing, whatever either machine has installed
(`docs/decisions/a-build-compiles-for-the-oldest-platform-it-supports.md`).

Every runner that runs Bazel holds that compiler's files, even when no action runs there, because
each action's key hashes its inputs on the machine running Bazel. So it is a fixed cost of every job
that builds with clang; the module that provides it publishes a minimal archive of the files its
toolchain reads, rather than the official release, which unpacks to 11 GB. Moving the pin is the
LLVM release in `MODULE.bazel`, which names that archive too.

A build action that runs remotely may run only so long, a bound set well above the longest compile
on the platform remote actions run on (`tools/bazel/BUILD.bazel`). A test carries its own time limit
and is not reached by it, and nothing that runs locally is. An action that reaches the bound is on a
machine that stopped making progress, not a slow compile. The job then fails with the action marked
`(Timeout)` and its execution platform `failed due to timeout`, and is run again; there is nothing
in the change to fix. A build action that nears the bound in an ordinary run is the reason to raise
it.

## LLVM toolchain

A job that needs a specific LLVM gets it from the `setup-clang` composite action, naming only the
extra tools it wants:

```yaml
- name: Setup Clang
  uses: ./.github/actions/setup-clang
  with:
    tools: llvm
```

The action also points the unsuffixed names at that release, and every call site uses them: a job
runs `clang` or `run-clang-tidy`, never a version-suffixed binary. So the release is written once,
inside the action, and a bump is one edit with nothing else to keep in step.

Pointing a name at a release and that name resolving there are different facts, and the action
verifies the second one before any job proceeds. It has to: `update-alternatives` governs `/usr/bin`
alone, so anything earlier on PATH still wins, and it declines a path that is already a plain file
rather than a symlink. Both failures are silent, and a job that installs a toolchain and then
compiles with the runner's own would go green while testing something nobody asked for. The check
prints each tool's full `--version` output and fails the step on a major-version mismatch, so the
wrong toolchain surfaces at setup rather than as a puzzling result much later.

It checks only the names the job installed a release binary for. The runner image ships older LLVM
tools at unsuffixed paths -- a `clang-tidy` several majors behind is there whether or not anything
asked for it -- and failing a job over a tool it never invokes would be a false alarm rather than
the hazard. A job that wants a tool covered asks for it in `tools`.

None of this is the compiler that builds Lyra, which is a toolchain the build fetches itself, pinned
in `MODULE.bazel`; the action installs what a job runs outside Bazel -- a formatter, clang-tidy, the
host compiler a test or a benchmark hands an emitted program to.
