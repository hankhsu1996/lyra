# CLAUDE.md

Layer contracts live under `docs/architecture/`, each subject stated once as it holds now, and the
few choices of direction behind them under `docs/decisions/`. `docs/README.md` indexes them, and
`docs/style.md` governs writing them. Gaps against those contracts are GitHub issues, written and
linked as `CONTRIBUTING.md` says.

## Commands

```bash
npm ci
bazel build //...
bazel test //...                         # the set a remote executor can take
bazel test //... --config=full           # that set plus the host-compile group
clang-format -i <files>
npm run format
buildifier -r .
```

## Build configuration

Three layers, and a setting belongs to exactly one:

| File            | Holds                                                      | Tracked |
| --------------- | ---------------------------------------------------------- | ------- |
| `.bazelrc`      | build facts, and the definition of each `--config`         | yes     |
| `.bazelrc.user` | this checkout: its default config, and keys only it uses   | no      |
| `~/.bazelrc`    | this machine: resource limits, cache location, shared keys | no      |

`git clone` then `bazel build //...` works with no account and no local setup. `--config=ci`,
`--config=rbe`, `--config=dev` and `--config=gcc` are opt-in and each needs a BuildBuddy key from
one of the two untracked layers; nobody is required to have one. `.bazelrc.user.example` lists what
may go there.

`ci` shares a cache while actions stay local; `rbe` runs the actions remotely for a gate that reads
none of what it produces; `dev` is `rbe` for the edit loop, where top-level outputs come back so the
binary just built can be run. Under either remote-execution config the concurrency of several
sessions at once needs no local setting, because the remote scheduler is one queue across every
invocation -- the coordination that separate Bazel servers on one machine cannot have.

**Which compiler builds Lyra is a setting of its own, apart from where the actions run.** It is the
static clang of the LLVM release `MODULE.bazel` pins, fetched by the build, wherever they run. It
compiles for the oldest Linux Lyra supports, whose C library and C++ library the build makes from
source, so nothing the machine has installed is read, and every program the build links carries its
libstdc++ inside it (`docs/decisions/a-build-compiles-for-the-oldest-platform-it-supports.md`).
`--config=gcc` names the remote image's GCC instead, with that image's own library, and runs the
actions there because that is the only place it exists. Every warning is fatal and each compiler
warns of things the other does not, so the merge gate builds under both; that build is checked only
for its warnings and is not a Lyra anyone runs, so what it writes is not held to match the pinned
clang's (`docs/decisions/the-pinned-clang-builds-the-lyra-that-is-run.md`). A test that drives the
host C++ compiler finds whichever one the machine executing it has on its PATH, and the remote image
has GCC and no clang; so a test whose answer is about clang is handed the clang of the release Lyra
links as a declared input, and runs remotely like any other. That clang is the compiler and its
headers alone, so a test asking what a whole installation does -- its linker reading bitcode, its
sanitizer's headers -- runs on a machine with clang installed.

**The runtime library a program links is compiled by the clang of the LLVM release Lyra links,
whichever compiler builds Lyra**, and one number in `MODULE.bazel` names both; by default that clang
builds Lyra too. A build asked for `--lto` optimizes a design together with that library's bitcode,
which only that release reads reliably, so moving Lyra's LLVM moves this clang with it
(`docs/decisions/the-design-is-optimized-with-the-runtime-at-the-link.md`).

## Lyra CLI

```bash
lyra check [files...]                 # Elaborate and report diagnostics; no lowering
lyra dump ast [files...]              # Dump slang's elaborated AST as JSON
lyra dump hir|mir|lir|llvm [files...] # Dump the named intermediate form
lyra emit cpp -o <dir> [files...]     # Write a self-contained C++ project
lyra build [-o <file>] [files...]     # Build the program; ./<library name or top> by default
lyra run [files...]                   # Build the program and execute it; writes nothing here
lyra cache clear                      # Empty the store of kept build results
lyra update [libraries...]            # Move the lock to each named library's latest port, or all
```

A design is named by `--top` and the files on the command line, or by a `lyra.toml` found by walking
up from the working directory. Everything after the command words is that command's own line, which
holds only what it acts on and, for a command reading a design, is the slang driver's; a standalone
`--` ends it, and what follows is the simulation's own argv, where LRM 21.6 plusargs go.
`--backend cpp|llvm` picks the backend (llvm when not given), `-O0` to `-O3` trade build time for
simulation speed as a C++ compiler's do, `-g` states the SystemVerilog file and line of the
program's code for a debugger, a profiler and a sanitizer's report, `--lto` optimizes the design
together with the runtime, `--sanitize address` builds a program that stops at its first read of
storage that has ended (`docs/architecture/building_a_program.md`), and `--time-trace` and
`--stats-file` read where a build's cost went off the build itself, as a program built with
`--runtime-statistics` and run with `+lyra+stats=<file>` after `--` reads where a simulation's work,
time and memory went off the simulation (`docs/architecture/scheduling.md`). A build is kept in the
user's cache directory by what it read, so `--rebuild` is how to build as though nothing were kept,
and `--verify-kept` builds the same way and stops where a step makes other than what was kept. `-j`
says how many units are lowered and compiled at once, one by default
(`docs/architecture/compiling_a_design.md`), and every text Lyra reads finds `__lyra__` defined as 1
beside the front end's `__slang__` (`docs/architecture/project_model.md`). `lyra --help` is the
authoritative option list; how each behaves, and why, is in `docs/architecture/`, and
`docs/decisions/` holds only the choices of direction behind it.

## SystemVerilog version

Lyra targets **IEEE 1800-2023**, defaulting the front end to `--std 1800-2023` and to its own
reading of the standard. Language analysis is the front end's alone. Lyra takes the text it accepts
at the severity it gives, except where the standard leaves the choice to the tool, and except a text
the standard forbids or does not settle that no rule of it gives a meaning, which is refused in the
front end Lyra pins, or, for an unsettled text no single check of the front end's reaches, where
Lyra reads the front end's representation. Lowering never judges legality again, and an analysis
error is corrected in the front end, never in Lyra's settings. A caller may select a tolerant
reading by name (`--compat all`). `docs/architecture/language_conformance.md` holds the rule and
every disputed text ruled on so far. Testing a 2023 feature against slang directly needs
`--std 1800-2023`.

## Architecture

```
SV ---> slang AST ---> HIR ---> MIR ---> backend::cpp ---> C++ source + runtime
```

The pipeline is HIR -> MIR -> LIR -> LLVM IR; `docs/architecture/compiler_overview.md` holds the
binding contract.

**Lyra's MIR is not rustc's MIR.** Lyra's MIR sits where clang's AST and rustc's THIR sit; Lyra's
LIR is what corresponds to rustc's MIR. Survey another compiler against the layer that plays the
same role, never the one with the same name -- the table in `compiler_overview.md` maps every layer.

- Semantic modeling lives in HIR and MIR; execution modeling lives in LIR and below.
- A compilation unit is the top-level semantic boundary (module, package, interface).
- Compile time produces class-level artifacts; runtime constructs objects and installs relations.

Headers in `include/lyra/`, implementations in `src/lyra/`.

**Before writing or changing anything that consumes MIR -- a backend render, the MIR-to-LIR lowering
-- read `docs/architecture/backend_contract.md`.** It holds the test that separates a spelling a
backend may choose from an operation only MIR may state, and the difference is not visible from the
code you are editing.

## Testing

Nearly every test is a conformance case under `conformance/cases/`: a self-checking SystemVerilog
program stating what IEEE 1800 requires of it. The outer directory is the LRM clause, the inner one
is the subject, and `main.sv` is the entry. `conformance/README.md` is the contract every case
answers to, and `conformance/docs/decisions/` records why it has that shape;
`docs/architecture/testing_strategy.md` says what Lyra records of its answers.

A case names no path. What a path currently refuses is recorded once for the path in
`tests/paths/<path>.yaml`, and a case that starts passing fails until its entry is dropped, so the
file only shrinks and is therefore the coverage report.

To iterate on one case, filter by its path under the corpus with `/` written as `.`; the target
already names the path that runs it:

```bash
bazel test //tests:llvm_tests --test_filter='12_statements.case_default_item'
```

`bazel test //...` is the merge gate's own set, so a green run before committing is what says "this
lands green". Do not widen or narrow it: the answer holds only while the two are the same command.
The gate asks two things more: that the whole graph still builds optimized, which
`bazel build -c opt //...` answers here, and that it builds under GCC, which
`bazel build //... --config=gcc` answers.

A test asserts only what one tree answers the same on every run -- a count, a value, a text -- and
never a duration or a peak memory, which say as much about the machine running it as about the tree.

The targets out of it are one subject: whether the C++ path still builds and runs. `cpp_tests` asks
that over the whole corpus, once per case, `cli_cpp_tests` of what a run does on that path, and
`emitted_project_tests` and the few beside it of what such a project does once built. Each carries
`nightly` and is reached by `--config=nightly`; `--config=full` is both sets. A case of what a run
does on every path is written once in `tests/cli_path_test.cpp`, which `cli_llvm_tests` holds in the
gate. Run the nightly set whenever the change touches what the C++ backend emits or how an emitted
project is built -- which is not the same as editing `backend/cpp`, since the renderer is a function
of MIR and LIR node shapes. A filtered run names only the tests it ran, so reach for `--config=full`
whenever a result has to stand as evidence. `docs/ci/README.md` holds the whole strategy: which
moment answers which question, and what a change selects.

One more target is in neither set and is run only by naming it: `external_design_tests` builds and
runs code written elsewhere for other simulators -- the designs of RTLMeter, Verilator's benchmark
suite, and the suites `tests/external_design_suites.yaml` describes, today the UVM class library --
and holds each to what `tests/paths/llvm.external_designs.yaml` records of how far it gets. A case
is minutes and the suite is half a gigabyte to fetch, so it is `manual`, and one case is the usual
thing to ask for:

```bash
bazel test //tests:external_design_tests --test_arg=--gtest_filter='*VeeR_EL2*' --test_output=streamed
```

Every run, local or scheduled, reports every case that fails rather than stopping at the first, and
nothing passes a test binary an argument the gate does not: what a test is handed is part of its
cache key, so a passing result is shared between a local run and the gate only while both hand it
the same. To stop the external design suite at its first failure, ask for it on that command line,
`--test_arg=--gtest_fail_fast`.

## Code style

C++23, Google style, clang-tidy warning-free. `CamelCase` classes and functions, `lower_case_`
members, `kCamelCase` enums. Use IEEE 1800 LRM terminology for SystemVerilog concepts, and prefer
the modern idiom -- `std::format`, `std::span` / `std::string_view`, `std::array`, `std::optional` /
`std::expected`, structured bindings. Comments follow `docs/code-comments.md`, and a text a user
reads follows `docs/messages.md`.

- **A semantic id, index, or offset is a strong wrapper type**, never a raw integer outside a C ABI
  boundary -- including as a return value a caller then uses as an id.
- **A closed set of alternatives is a `std::variant` of per-kind structs**, not a tag enum beside
  always-present spare fields, so an invalid combination cannot be spelled. No arm is added without
  a complete lowering path in the same change.
- **Whatever shape it takes, that set is consumed by a `switch` or a `std::visit`, never by `==`**,
  so gaining an alternative breaks the build until every consumer says what it means. That last
  clause is what a catch-all switches off, so `tools/policy/check_architecture.py` takes three
  rules: A013 that some `switch` names an enumeration's alternatives at all, A020 against a
  `default:` arm, and A021 against a visit arm that names no alternative. Nothing checks for an `==`
  consumer; that part is the reader's to catch.
- **One namespace per directory**; a sub-namespace with no corresponding folder is not one.
- **ASCII only in source and docs**, enforced by `tools/policy/check_ascii.py`. In markdown,
  backtick underscored SV keywords (`always_comb` and friends) or Prettier mangles them and the
  format job fails.
- **No `/*param=*/value` at call sites**, and no inline comment on a struct field or variable
  declaration -- put it on the line above, where the formatter cannot wrap it badly.
- **`TODO(<owner>)`** carries whose it is.
- The zero-warning rule governs Lyra's own source. Emitted C++ is not built under it.

## Error handling

| Error type        | When                                                |
| ----------------- | --------------------------------------------------- |
| `diag::Result<T>` | Recoverable lowering / backend failures, with codes |
| `InternalError`   | Compiler bugs (invariant violations)                |
| `SimulationError` | Failures of the simulated design at run time        |

These three are the only exception types anyone may throw; `std::` exception types are banned
outside their own definitions. The dividing question is whether the condition depends on a value the
simulated program computes: a negative `new[N]` size, a tagged-union access inconsistent with its
tag, or a malformed run-time format string is the design's failure and gets `SimulationError`, while
a width, plane, or arena invariant the compiler itself established gets `InternalError` and tells
the reader to report a bug. An operation a legal program requests that Lyra does not yet carry out
is also `SimulationError` -- the reader's next step is to ask for support, not to file a bug -- and
is raised as `SimulationError::LimitOfTheTool`, as is any bound of the tool's own, because the run
it stops reaches no end the language defines and runs no `final` procedure.

Avoid `assert()` and `<cassert>`; `catch(...)` is allowed only in the command's own top frame, where
an escaped throw becomes an exit status instead of an abort (`src/lyra/cli/`). A control effect --
leaving a disabled scope (LRM 9.6.2) -- is not an error and is thrown by the runtime that defines
it, and the allocation functions a program built to count its run links fail by `std::bad_alloc`, as
the language defines a throwing allocation function to; nothing else may add a thrown type.

## Approach to changes

Adding a feature: derive its shape from what it requires and from what each existing part was built
to answer, as though the code were new, and only then compare with how the neighbours do it. A
neighbour is an earlier answer to a narrower question, so copying its shape carries its defects
forward; where the derived shape and an existing abstraction agree, extend that abstraction rather
than building a parallel one.

Fixing a bug: after finding the immediate cause, ask what allowed it. Fix that, not the symptom -- a
control branch that hides the condition leaves the codebase weaker than before.
