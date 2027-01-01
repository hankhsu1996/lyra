# Incremental Build

The compiler realizes this contract from HIR down, and for a build as a whole above it. Taking a
body from its HIR to what a backend compiles -- the object of its code on the execution backend, its
C++ files on the C++ backend -- is one action, named by the fingerprint of the HIR the body is
lowered from -- its code, and every declaration of another unit that HIR holds as its unit read it
-- and of every setting that work reads, so a build after an edit lowers again only the bodies whose
HIR or settings changed, as rustc reuses a codegen unit only where every query it read answers as
before. What tells the specializations sharing a body apart is data the design root states
([`specialization_model.md`](specialization_model.md) invariant 13), so one more specialization
whose code comes out alike lowers the design root again and no body it shares. Each step after that
-- compiling a body's LIR or an emitted file to an object, linking the program a run starts -- is an
action kept under the digest of everything it reads, so a body lowered again to the same LIR, or to
the same C++ text, is not compiled again. The front end and the lowering to HIR run whole whenever
they run, with no query memoized and no key finer than a body; a build named as an earlier build was
-- its command line and the ports its lock records -- and to which the world outside gives every
answer it gave that build, takes what that build made of reading the design and runs neither, as
BuildXL takes a pip's result where its weak fingerprint and every input it observed match. The rules
here constrain every layer regardless, because they are what keeps a query-based implementation of
the rest possible -- a design that assumes whole-design lowering forecloses it.

## Purpose

Define how incremental compilation works at the architectural level: what is cached, how identity is
defined across sessions, how reuse is determined, what shape the work takes so that units compile in
parallel, and how a compiled result is kept so that a run whose inputs did not change pays for none
of the compile.

## Owns

- The query model: compilation expressed as a graph of memoized queries.
- The definition of stable keys that identify what each query computes.
- The definition of fingerprints that detect semantic change.
- The granularity at which incremental reuse is tracked.
- The rule that invalidation is bounded by ownership.
- The staging that makes units independent of each other: every unit's signature is derived before
  any unit's bodies are lowered, and a unit's later work consumes only what other units publish.
- The rule that work waits for what other units produced at two points only, that staging barrier
  and the final link.
- The store every kept result lives in, what names an entry, and what may change one.

## Does Not Own

- Specific query implementations or on-disk storage formats.
- Build-tool integration (how the scheduler dispatches queries, what executable drives them) and how
  many run at once (see [`compiling_a_design.md`](compiling_a_design.md)).
- Runtime behavior or simulation outcomes.
- The shape of compilation units or IR layers (covered by other architecture docs).
- What a signature contains (see [`compilation_unit_model.md`](compilation_unit_model.md)).

## Core Invariants

1. **Incremental compilation is query-based.** Compilation is expressed as a directed acyclic graph
   of queries. Every query depends only on its explicitly declared inputs; implicit data flow is
   forbidden. Query results are memoized under their stable keys.
2. **Stable keys are ownership-based.** A query key is derived from ownership (compilation unit,
   callable, type, etc.). Keys do not depend on traversal order or insertion position.
3. **Fingerprints capture what a compiled program can tell, not syntax spelling.** What is compiled
   excludes every name and every source position the program never reads: renaming a local variable,
   or moving text no report prints a position of, leaves the body's name and its object as they
   were. A step whose output spells such a name -- the C++ backend writes a local under the
   identifier it was declared with -- reads it all the same, so that step is keyed by it and runs
   again, and what is compiled from its output is what decides whether anything is compiled again. A
   name or a place the program does read is part of what it means and is included -- in
   SystemVerilog `%m` prints scope names (LRM 21.2.1.3), `%p` prints member names, and a report
   prints its file and line (LRM 20.10) -- as is a name another unit links against. A place is a
   static datum of the body, defined apart from the body's code, so text that only moves changes
   that datum and never the code. A program built for a debugger (`-g`) reads the place of every
   statement it runs, so there moved text changes the code's line table too, as it changes an object
   clang compiled with `-g`.
4. **Identity has two roles: matching and semantic equivalence.** A key answers "what is being
   computed" and matches a current entity to its previous self. A fingerprint answers "has the
   meaning changed" and decides whether the cached result can be reused. The two are distinct values
   and must not collapse into one.
5. **Incremental reuse is bounded by ownership.** A change affects only the owning scope and its
   transitive dependents declared in the query graph. Unrelated callables and compilation units are
   not invalidated.
6. **No global identity coupling.** No design-global id space participates in incremental keys or
   fingerprints.
7. **Tracked granularity is coarse, not per-expression.** Reuse is tracked at, at minimum,
   compilation-unit, body, and callable or process level. Expression-level incrementality is not
   required.
8. **Deriving a unit's signature reads nothing outside that unit.** A signature is a function of its
   own unit's declarations. Nothing about another unit is required to produce one, so every unit's
   signature is computable at once, in any order, with no dependency graph among them and therefore
   no cycle to detect. _This is the property the rest of the staging rests on; if it ever fails, the
   whole design collapses back into ordered compilation._
9. **Signatures for the whole design are derived before any unit's bodies are lowered.** That
   ordering is the only wait for what other units produced that a unit has before the link. It
   exists because the design admits mutual reference between units, exactly as a compilation unit
   admits it between its own declarations: a body cannot reference what has not been declared,
   whatever scope "declared" is measured in.
10. **After that point a unit's remaining work names no other unit's work.** Each stage's inputs are
    the unit's own prior stage plus what the units it references publish -- their signatures and the
    values of the lowerings it reaches -- so the stages of different units interleave freely: one
    unit may be emitting while another is still lowering bodies. A stage that needs no signature
    receives an empty set, which is the same shape as receiving many.
11. **What a lowering reads of what another unit publishes is its dependency on it, recorded as it
    is read.** What the design's units publish is reached through one reader, which records each
    answer as an input of the lowering it serves, as rustc records an edge where a query reads, so
    the query graph's cross-unit edges are enumerable rather than discovered and no read can be left
    out of them. That is wider than what the lowering's output names: a read decides what a
    construct means, and the output may name nothing of the unit read -- a hook call that finds no
    class declaring the hook runs the library's (LRM 18.6.2). The reads belong to the lowering and
    not to the body it came out as, since two lowerings that come out as one body may have read
    different units. A fact reaching a unit by any other path is a dependency the graph does not
    have, and it is invisible until a cached result is reused, at which point it is a stale result
    rather than an error.
12. **Every kept result is an action's output, kept by content.** An action is a step and every
    input it reads; the store maps the digest of an action to the digest of its one output, and a
    digest to the bytes it is the digest of, as Bazel's remote execution API and LLVM's CAS do. A
    body's lowering, an emitted file's object, a prepared header and the program a run starts are
    each one action's output, and an output that comes out the same however it was reached leaves
    every action reading it found again. The program `lyra build` makes is no entry: whoever asked
    for it holds it, so the store would only keep a second copy, where a run leaves its user none.
    Go's build cache draws the line there too, keeping what `go run` links and not what `go build`
    does, because an executable is large and seldom asked for again. So a build whose inputs did not
    change links again, which is quick beside compiling again what its program would have pushed
    out, except where a host compiler optimizes the whole program at the link and keeps nothing of
    that work. An action with several outputs keeps one record of them all, naming any output kept
    on its own by its digest, so a later build finds every one or none, as Bazel keeps an action's
    output files under one result. A record is written by the same walk over the value's structure
    that names a lowering, and read back by its mirror, as rustc derives the encoding of a work
    product, so a field added to what an action makes is kept without anyone listing it; a record
    that does not read back whole, or names an output the store no longer keeps, is a miss. An
    identity a record holds is written as its number, which the reading build takes to mean what it
    did for the writing one only because the record's key names the executable that wrote it and
    everything the step read. A step's cached result holds no diagnostic, so a step that reported
    anything is not cached, and a build that hits one has nothing of the step's to print. Reading
    the design is cached with everything the run showed of it, the front end's warnings and Lyra's
    alike, which a build that hits it shows again and counts, as Bazel and rustc keep what a step
    printed beside its result: a design that warns would otherwise never hit, or would warn once and
    then fall silent. What was shown is the text at the levels the reader set, and every option and
    file that sets one is among what the action read, so another level is another action. An action
    is performed at most once in a build however many ask for it.
13. **An entry is named by what its step reads, never by the SystemVerilog sources.** A body's
    lowering is named by its HIR whole, which states every fact of the design the lowering reads --
    each declaration of another unit included, as the lowering to HIR read it -- the settings the
    lowering reads, and this compiler; a compile by what its backend hands the compiler that runs --
    a body's LIR whole on the execution backend, the C++ text and every file it includes, a prepared
    header it is offered among them, on the C++ backend -- with that compiler and every setting it
    runs under, and under `-g` where each piece of the body's source lies; a link by the bytes of
    what it links, the runtime library, the foreign code and the driver it runs under. The name of a
    compile or a link is complete by construction, where one built from the sources and the options
    would have to list every file the front end opened and every define in effect, and the first one
    missed is a stale program that runs without a word. The name of a lowering, and of a compile of
    LIR, reads every field through one walk over the structure of the IR that the compiler checks
    reaches each field, so a field added to HIR or LIR is in the name without anyone listing it, as
    rustc derives the stable hash of a query's input rather than writing it by hand. A compile of
    LIR is found kept before an LLVM module is made of it, as rustc settles whether a codegen unit
    is reused before it makes one. An IR is fingerprinted only where a step costing much more than
    the fingerprint starts from it, so MIR has none: it lies within the lowering, what is made from
    it is LIR, and LIR is named right after, at less cost and with less in it -- MIR holds the
    identifier of every local, which the C++ backend writes and LIR does not. rustc draws the line
    at the same place, computing no fingerprint of THIR, which is the level of Lyra's MIR, since
    measuring showed that hashing it did not pay. How many compiles ran at once is in no name, since
    the objects are the same however many there were. A body's own name is another value, from its
    code alone -- each type by what it is, each declaration of another unit by the key every unit
    names it under, and no local variable by its identifier -- so an edit to another unit renames no
    body and lowers again only those whose copy of what it changed differs (invariant 4). Reading
    the design is named in two steps, because what it reads is known only once it has read it: first
    by this compiler, the working directory, whether messages are shown in color, the words of its
    command line -- all but `--rebuild` and `--verify-cache`, which ask that what is cached under
    that name be replaced, or held against what this build makes -- and the port of each supported
    library the project's lock records once the build has resolved them; and then by every question
    reading the design asked of what lies outside it -- the bytes of a file, where a path resolves,
    what a pattern matches, an environment variable, which program a name finds -- with the answer
    each got, as BuildXL names a pip by its weak fingerprint and then by the inputs it observed, and
    ccache's direct mode by the arguments and then by every file the compile included. Each question
    is recorded where it is asked, from before the command line is read, since a command file it
    names is read there, and the set is closed once the design is read, so what the link reads names
    the link and not the reading; what the build writes is no input, so a question about it is left
    out. The lock is one such output, as Cargo's is the output of resolving a workspace: a build
    that writes it changes nothing the next build reads, a lock written differently that records the
    same ports is the same build, and one moved to other ports names another, which Bazel's and
    rustc's change pruning would also conclude from the resolution's result. The front end reports
    every question it asks, and Lyra asks its own through the same recorder wherever what reading
    the design makes depends on the answer; a question asked around it -- what kind of file a
    handed-over object is, where the runtime library lies -- is asked again by every build, hit or
    miss, and nothing cached rests on its answer.
14. **An entry never changes, and the store is shared.** One store per user serves every checkout
    and every configuration of every design, so two that agree share an entry and two that differ
    get different ones, and nothing one does can change what another reads. An entry is written
    under a temporary name and renamed into place, an entry gone when a build looks for it is a
    miss, and a command hands back a private copy of a program rather than a link into the store --
    so clearing or trimming the store breaks no program already handed out.
15. **The store takes a bounded amount of the disk.** What builds keep is bounded in size and not in
    age, since how much they write in a day has no bound -- each small design run once leaves a
    whole linked program behind -- and an old entry within the bound costs nobody anything. What
    goes first is what was used least recently. What was used recently stays even where that leaves
    the store over its size, because a running build links from the store what it found or stored
    there earlier, and the link fails where that is gone. A cache a host tool lays out and prunes
    itself is outside the bound.

## Boundary to Adjacent Layers

- [`identity_and_ownership.md`](identity_and_ownership.md) establishes that identity follows
  ownership, not traversal order. This doc builds on that rule as the foundation of stable keys; it
  does not restate it.
- [`compilation_unit_model.md`](compilation_unit_model.md) defines the compilation-unit ownership
  boundary and what a unit's signature contains. This doc uses that boundary as the coarsest
  granularity of incremental reuse, and the signature as the unit of cross-unit dependency; it does
  not define what is on one.
- [`specialization_model.md`](specialization_model.md) defines unit and body names. Those names feed
  the cache this doc describes; this doc does not redefine them.
- [`lowering_boundaries.md`](lowering_boundaries.md) owns what a single lowering may do. This doc
  owns the order the units' lowerings run in relative to each other, which is a separate axis.
- Each IR layer defines its own identity kinds. This doc uses those identities as key sources; it
  does not redefine them.
- [`emission_model.md`](emission_model.md) owns what each artifact an action compiles contains.

## Forbidden Shapes

Each shape below fails an invariant above, and through it [`north_star.md`](north_star.md)
invariant 4.

- Using raw pointer identity as part of a key. It fails invariant 2: an address is a fact of one
  run, so no later build matches it.
- Using global sequential ids as stable keys. It fails invariants 2 and 6: an insertion anywhere
  shifts every key after it.
- Fingerprints derived from raw source text rather than from semantic content. It fails invariant 3:
  a rename or a moved line would invalidate what it did not change.
- Dependencies between queries that are not captured in the query graph. It fails invariant 1, and
  surfaces only as a stale result once one is reused.
- Recomputing entire compilation units in response to a local edit inside one callable. It fails
  invariants 5 and 7.
- A key scheme that shifts when unrelated entities are inserted, removed, or reordered. It fails
  invariant 2.
- Collapsing the key and the fingerprint into a single value, such that semantic equivalence cannot
  be detected independently of structural identity. It fails invariant 4.
- Signature derivation that consults another unit. It fails invariant 8: it would put a dependency
  graph, an order, and a cycle diagnostic in front of the one stage that has none of those, and
  every later stage would inherit the ordering.
- A compilation order computed over the units. It fails invariant 10: after the signature stage
  there is nothing to order, and a scheduler that sequences units is serializing work that has no
  edge between it.
- A stage that reaches a fact about another unit around its signature -- through a whole-design
  view, a global table, or a shared frontend graph. It fails invariant 11: the fact is then outside
  the query graph, so no fingerprint covers it.
- A unit waiting, between the signature stage and the link, for what another unit produced. It fails
  invariant 9: any barrier there stalls units that have no dependency on each other. Taking turns at
  the front end is not one, since the unit waits for the reader before it and takes nothing from it
  ([`compiling_a_design.md`](compiling_a_design.md)).
- A kept program or object named by a list of the sources and options that produced it, written by
  hand rather than recorded as they are read. It fails invariant 13: a stale program has no fallback
  the way a stale prepared header does, which is refused and compiled again; it is simply executed.
- An entry changed in place, or a program handed out as a link into the store. It fails invariant
  14: another checkout reading the entry, or a program already handed out, would change under it.
- A store kept per project directory. It fails invariant 14: every checkout recompiles every
  configuration, and a design named only on a command line has no project directory at all.

## Notes / Examples

### The shape of the work

```mermaid
flowchart TB
  E["frontend elaboration<br/>(whole design, one graph)"]

  E --> DA["declare: unit A"]
  E --> DB["declare: unit B"]
  E --> DC["declare: unit C"]

  DA --> S{{"every unit's signature"}}
  DB --> S
  DC --> S

  S --> PA["unit A: bodies, MIR, LIR, emit"]
  S --> PB["unit B: bodies, MIR, LIR, emit"]
  S --> PC["unit C: bodies, MIR, LIR, emit"]

  PA --> L["link"]
  PB --> L
  PC --> L
```

One sequential head, one barrier, one join. Between the barrier and the join every unit is a
pipeline of its own with no edge to any other, which is why a unit may reach emit while its
neighbour is still lowering bodies. A body's object is compiled inside its unit's pipeline and kept
under what that body's lowering read, so the link is the only join after the barrier.

The barrier is not a cost being tolerated. It is what removes every other ordering: because no
signature needs another, the stage before it is unordered, and because every signature exists after
it, the stages following it are unordered too.

### Why the barrier sits where it does

A body may reference a declaration; a declaration never references a body. That asymmetry is what
puts all declarations before all bodies, and it holds at whatever scope mutual reference is admitted
in. Within one compilation unit it puts that unit's declarations before that unit's bodies. Across
the design -- where one unit's body reaches into another unit -- it puts every unit's declarations
before every unit's bodies. The same asymmetry, read at two scopes.

### Rename example

An automatic variable is renamed inside one callable of one compilation unit:

- The callable's key is unchanged, because ownership is unchanged, and so is the name of the body
  holding it, because the code reads the variable by its place and nothing outside the body reaches
  it by name.
- The body's lowering past HIR runs again, because the C++ it writes spells the new identifier.
- On the execution backend the object it compiles to is the one kept, since no program compiled from
  it reads the name; on the C++ backend the file spelling it is compiled again.
- Every other callable in the unit and every other compilation unit are unaffected.

If the rename caused cascading recomputation, the key or fingerprint scheme depends on non-semantic
details and violates this contract.

### What a change reaches

| The change                          | What re-runs                                                                                                                |
| ----------------------------------- | --------------------------------------------------------------------------------------------------------------------------- |
| Nothing reading the design read     | the link alone; nothing for a run whose foreign code did not change either, which finds its program kept                    |
| A body of unit U                    | U's lowering to HIR, and past HIR only the bodies whose HIR changed                                                         |
| A declaration U publishes           | U's stages, and the post-barrier stages of every consumer of U's signature                                                  |
| A declaration U does not publish    | U's stages only; no consumer can read it, so none depends on it                                                             |
| A value one instance of U is handed | the code of the parent handing it; above `-O0`, also U's bodies where it moves which values every instance of U holds alike |
| Text moved, above or within U       | the static data of each body of U, never U's lowering past HIR; under `-g`, also that of U's bodies written after the move  |

The first and third rows are what the signature buys, and the first is the common edit. The fourth
is what an optimized build pays for compiling a value every object of a unit holds alike as that
value ([`compiling_a_design.md`](compiling_a_design.md)); at `-O0` such an edit reaches no body of
U. The last pays under `-g` for the line table a debugger reads. A design element publishes every
declaration a hierarchical name may reach, so what it keeps to itself is mostly what no name reaches
-- an automatic variable, a declaration in an unnamed block -- while its bodies change far more
often than any declaration.

### What the front end consumed before any unit lowers

The front end elaborates the whole design before the first unit lowers, and in doing so it reads
across units on the reader's behalf: it folds a constant the language requires inside the reader's
own declarations (`logic [pkg::W-1:0] x`), binds every name, answers `$typename` of the reader's own
operand, and expands every sequence, property or `let` instance with the declaration's text. Each is
part of what the reader's lowering takes as its own input, and each depends on another unit. The
reader's record of what a lowering reads does not see these, so a query-based build either tracks
them where the front end runs or runs the front end again. Everything a lowering itself takes of
another unit -- a declared type's definition, a package's parameter value, a member, a callable, a
clocking event -- comes from that unit's published statement, through the reader that records it;
what it takes of another instance's elaboration -- where a name leaving the instance landed, what a
parameter there settled to -- comes in its environment, and, above `-O0`, which of its parameters
every instance of its unit holds alike is worked out from the elaboration of each before any body
lowers. The front end works the environment out from its tree of the whole design, and what that
consulted is no recorded read: an upward name lands where it does because of every scope its search
passed. A record of the lookups would not close this, since each kind of consultation -- a search, a
constant folded through another unit's function, a `bind`, a `defparam`, a configuration -- is a
channel of its own, which Swift's dependency analysis says such a record handles case by case; only
a front end built of queries makes every one a recorded read. So the lowering to HIR runs again
whenever the design is read, as rustc lowers its AST to HIR again in every session, and where
nothing the reading read has changed, the reading is taken whole. What it decided, and every
declaration of another unit it read, is written into the HIR it makes, and the work past HIR reads
nothing of the design but that HIR, which is why that work can be named by it and reused. The
fingerprint of each body's HIR is therefore where reuse starts, as rustc reuses from the hash of
each owner's HIR, and computing it is the cost every body pays on every build that reads the design.
That cost is lowered by making the reading itself cheaper, since one unit reads the front end at a
time ([`compiling_a_design.md`](compiling_a_design.md)).

### The store

_Current implementation:_ the store is the directory `--cache-dir` names, or else `lyra` under
`$XDG_CACHE_HOME` where that is an absolute path, or else under `.cache` in the user's home, the
rule Go's build cache follows. The home is `$HOME` where that is an absolute path and otherwise the
one the password database records for the user, which is how LLVM, ccache and Rust's standard
library find it, so a build started with no `HOME`, as a service or a container starts one, still
finds the user's store. Finding it creates nothing, so a command that keeps nothing leaves no trace.
A command that builds opens the store before it reads the design, and refuses where none is found or
the one found cannot be made or written in, as Go's build cache, ccache and rustc's incremental
directory refuse: a build that kept nothing would compile everything again on every run, with
nothing it printed to say why. A build trims the store before it performs an action, so one that
filled the disk makes room again, and at most once every 20 minutes: it removes the least recently
used entries until the store is within its limit, as Bazel collects its disk cache, and nothing from
a store within it, however long unused, as ccache and sccache do. The limit is 10 GiB, sccache's
default, until `lyra cache limit <size>` sets another, which the store holds itself, as ccache's
does, since every project of the user shares the store: a limit each project stated would leave it
at the smallest. `lyra cache show` says how much of what the limit bounds the store holds. An entry
used within the last hour stays, so the store is over its limit by what the last hour used and what
is written before the next trim. A build marks what it was handed as used again while it performs
actions, at most every 20 minutes, as Go's build cache refreshes the files a long command is using,
so a build of any length keeps what it has yet to link; one step longer than an hour marks nothing
while it runs. A build running while `lyra cache clear` empties the store can still lose an object.
GCC's link-time cache is GCC's to prune, so it is neither trimmed nor counted.

An output is taken only where its bytes still have the digest it is kept under, as Go's build cache
and ccache check what they read: a disk that filled or lost power leaves a file of the right name
holding other bytes. Such an output is a miss, and what the action makes then replaces it. An output
is marked used before its bytes are read, since reading a large one takes long enough for a trim to
remove it. The modules Lyra's own link-time optimization compiled are outputs of actions like any
other, each named by this compiler and the key LLVM derives from the module, what it imports and how
it is compiled. A host compiler's link, on the C++ path, keeps its modules in a directory the host
linker reads and writes itself, so nothing here can check them, and they count as used when they
were written, since that linker marks a use only in the access time; `--rebuild` links without them
and `lyra cache clear` removes them. The inputs each build observed are kept under the build's first
name, several sets to a name, and tried most recently used first, so going back to an earlier state
of the sources hits what was cached for it; they are trimmed with the other entries, and a name with
none left under it goes with them. A run's `--stats-file` says under `design_cache` whether the
build hit, and where it missed, why, in the reasons Bazel's action cache counts a miss by: nothing
was cached under its first name, a question of the most recently used set cached there answers
otherwise now (which one is named), what was cached does not read back whole, or the build was told
not to use the cache. A build that missed also says whether it stored what it read, and where it did
not, why, as ccache counts a result it did not store: the build failed, an input changed while it
was read (which one is named), or the store would not take it. A result is stored only once the
store holds both its bytes and the entry naming them, so the inputs a build observed never name a
read the next build cannot find, and a set of inputs is filed under the digest of its own text, so
one that no longer reads back is written again by the next build that observes it. `--rebuild`
builds as though the store were empty and writes what it built over what was cached for the same
build, which replaces an entry suspected of being stale; `lyra cache clear` empties the store and
leaves its limit. `--verify-cache` builds as though the store were empty too, and stops at the first
step whose output is other than what was cached for it, as Go's build cache does under
`GODEBUG=gocacheverify=1` and rustc under `-Z incremental-verify-ich`: a step that reads something
its action does not name, or makes other bytes from the same inputs, then fails the build that meets
it rather than handing a stale program to a later one, and the tests of what a build caches run it
after each build that hits. A step whose tool writes other bytes each time, as GCC does preparing a
header, says so, and such a build takes its kept output instead, as rustc compares no result of a
query it calls `no_hash`; what is made from that output is still compared. A host compile whose
object is kept makes the same object whichever build runs it: it runs in the directory the build
keeps its files in, under a name that directory has in every build, as Bazel runs one, with one date
and with one seed for the names the compiler invents. A read of a file, a directory or the
environment around the recorder is refused by `tools/policy/check_architecture.py` unless it is
listed there with why nothing cached depends on it, as rustc lints a query that reads untracked
state. The host compiler's own system -- its standard library, its C runtime, and the assembler and
linker it finds -- is stood in for by the compiler's identity, the file its path resolves to with
its modification time and size, which is the trade ccache makes by default, and the build id its
linker wrote into it, which tells apart two versions a package gave one date; Lyra's own build is
named the same way, and is part of the name of an object Lyra's code generator compiled. An action
running a host tool also names each variable of the environment that a host compiler or the linker
it drives reads and that can change what it makes, such as `CPATH` or `LIBRARY_PATH`, as ccache
names them. A variable that changes only messages, where temporary files go or whether a link
succeeds is not named, so setting one compiles nothing again.
