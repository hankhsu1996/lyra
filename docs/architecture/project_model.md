# Project Model

A design of any size is a long command line: its sources in dependency order, the include
directories its headers live under, its defines, its top, the compilation-unit model it was written
for, and the libraries it uses. `lyra.toml` declares that once, as an object with an identity made
of parts, which the compiler compiles and the command line selects within. A design is the closure
of units with explicitly declared dependencies (`north_star.md` invariants 2 and 5), and a library
is that same relation one scale up, which is what a body of SystemVerilog somebody else depends on
-- a methodology library, a company's shared IP -- has to be. Fetching a library from a registry is
not done: a dependency is a library already on the machine or a release Lyra ships, and everything
below holds whichever way that later changes.

This doc owns what a project declares, how a library is read as a dependency, how a supported
library is taken as a port, and how the command line combines with the declaration. What a build of
the declared design does is [building_a_program.md](building_a_program.md)'s, and how a kept result
is found again is [incremental_build.md](incremental_build.md)'s; a resolved manifest is a declared
input of the compilation like any source file.

## A file declares a library, and the design run of it apart

A library is "a named collection of cells" (LRM 33.2.1), and the `design` statement of a
configuration names which cells are the roots (LRM 33.4.1.1). The file takes both words as they are:
`[library]` is the named collection, which is what a dependent receives, and `[design]` is the roots
and what a build of them needs -- their testbenches, the include directories only they read, the
foreign code only they link, the macros every library of that build is read under -- which a
dependent never receives.

**The declared library is the build's default library, under its own name.** Every cell compiled
where the file is, the library's and the design's alike, belongs to it, so roots, checking and
selection behave as for any source; a library a build depends on is a named library beside it, as
Cargo checks the root package whole and treats only its dependencies as libraries. **A name is what
something else calls the library by.** The front end is told it as the name of the library the cells
are in, a configuration in the source may name it (`design soc.soc_tb; default liblist soc;`), and a
dependent's declaration names the library by it, as a program carrying the library's notices heads
them with it. So a library something depends on gives one, an identifier, as does one naming its
`license_files`, and a declaration reached as a dependency with none is refused where the dependent
names it. A design nothing depends on needs none, as Bazel lets only the root module leave its name
out: its cells are then in the library the standard names `work`, where a cell no library claims is
compiled (LRM 33.3.1), and the program built of it is named after its top, as one a command line
names is. Such a design need not write `[library]` either, which is only what a dependent receives.
**What `[design]` holds is added to what `[library]` holds** in the build made here, and a macro it
defines or undefines is every library's in that build, as a `-D` or a `-U` is. `[design]` is
optional; without it the roots are the standard's, every cell nothing instantiates (LRM 23.3.1).

**A command line naming sources compiles an anonymous design**, which stays the ordinary case. There
is one way to run the compiler, and a manifest that is absent is no declaration, never a mode and
never a failure: `lyra check` with no arguments and no manifest answers "no input files".

## What a library of a build is

A named body of SystemVerilog is used by another through its name, and what its cells are is decided
by its own declaration and the build of it -- the command line, and the macros the root's `[design]`
gives -- never by a library that uses it or whatever is used beside it; a library whose cells change
with the library using them can be neither published nor compiled once for two users. A build reads
each library once, so its macros give one reading; two builds giving a macro two values are two
programs, and a kept result is named by what its step read, so one read under the other value is
never taken for it. The standard's configuration language cannot extend a library list per library
(LRM 33.4.1.4, 33.4.1.5), and with no configuration every instance searches the libraries in one
order for the whole build (LRM 33.6.1), so the search order per library is the tool's to supply,
which LRM 33.8.1 expects of a tool. A library of a build, the one being built and one it depends on
alike, is:

```text
its cells           in a library of its own name
its text            read in compilation units of its own (LRM 3.12.1): one for all its files where the
                    command line's --single-unit, or where it gives none the library's single_unit,
                    says so, else one per file
read under          the macro naming the tool, the build's macros, the command line's include
                    directories, then its own
never under         another library's `[library]` defines or incdir, or a macro another unit defined
a cell it names     searched for in its own library, then in each library it declared, in the order
                    it wrote them, and nowhere else
a cell no file of   searched for by name in its own searchdir, read as its other text is, and in its
its lists holds     library
its dpi files       compiled where a source, under its dpi_defines and dpi_incdir alone, and
                    linked into the program
```

**A library's text is the files it lists, whatever another library of the build lists.** Each
library is compiled into a library of its own (LRM 33.5.3), so a file two libraries list is read
into each, under each one's macros, and each holds the cells it declares; a cell a library finds by
its own search is read into it too, though another library reads the same file. A file one library
lists more than once, in its tables or in the command files they name, is one file of it, read where
it is first listed, as the front end reads a command file given with `-F`. A file is the one the
front end opens, its links followed, so two spellings of one path are one file. Only a package
differs, as below, since the package name space is the whole design's (LRM 3.13).

Two things differ by where a library stands. The one being built is also read under its `[design]`,
and a dependency's `[design]` is not read at all, since roots, their parameters and their sources
are for where a library is developed. A cell held only by a library the naming one did not declare
is not found, wherever in its text the name is written, so a library cannot come to rely on what a
dependency happens to depend on. One thing does cross: an include a library does not find in its own
directories is searched for in every exported directory of the build, which can supply a header a
library is missing and never replace one it has, so a library that builds alone is read the same
here. The command line stays the invocation's and reaches every library, as it does in every
SystemVerilog tool.

**A configuration the root writes stands over every library's own order.** The library list it
selects for an instance is what that instance searches, and is inherited by everything beneath it
(LRM 33.4.1.5), in place of the order a library declares, as a configuration stands over the tool's
order (LRM 33.8). A virtual interface type written under it searches the same list, applying none of
the configuration's cell or instance clauses, so it names the interface an instance beside it binds
to and that instance can be assigned to it (LRM 25.9). A package and the text of a compilation unit
belong to no instance, so no configuration reaches a cell they name, and it is searched for in their
library's own order; a package has one meaning in a build, whichever instance uses it. The
configuration is the root's because only the root sees the whole build, as only the root manifest's
`[patch]` is read in Cargo.

**A build's macros are every library's.** A text macro is named by its name alone (LRM 3.13), and a
header one library exports is read by each library that includes it, so a value the build gives a
macro has to be the value every library reads, or one header means two things in one program. The
build gives one on the command line, by `-D` and `-U`, and in the root's `[design]`, by its defines,
its undefines and what its command files list, so a configuration a library reads -- UVM's register
width, say -- is stated once in the file and not retyped at every invocation. The command line's
stands over the root's and the root's over a library's own, as Cargo reads profile settings from the
root manifest alone and CMake hands a directory's definitions to every directory beneath it. The
root's include directories do not reach a dependency: a file name is each library's to resolve, so a
design's directory searched ahead of a dependency's would replace a header it has, and a header a
library lacks is what an exported directory supplies.

**What crosses to a dependent is cells and exported include directories.** Every cell is public,
because the language has no private one. `incdir` is searched by the library's own text alone and
`export_incdir` by the library and everything that reaches it, after what each was given for itself,
since a library's macros are part of what it offers and its private headers are not, as Bender draws
the same line. No define crosses, and no setting of `[compile]`.

**One build is read under one reading of the standard.** Text is written against a reading: a
language version, a default time scale, a form the standard forbids that its authors take as a
warning, a tolerance of a form the front end refuses by default. Each is a fact of the text, as its
language is, and the declaration states it once instead of every build retyping it. The front end
reads one value of each such option, and one level of each warning, over the whole build. Each is
the command line's where it gives one, else the root's; a list option holds the command line's
values and then the root's, and a warning's level is the root's `[compile.warnings]` with the
command line's `-W` standing over it where it names that warning. A broader `-W` -- a group holding
it, or `-Werror` -- does not, because the front end, as clang reads `-Wno-error=X -Werror`, lets the
option naming a diagnostic most narrowly decide it, so a form the root takes as a warning stays one
under a build that turns every other warning into an error. A dependency declaring one of them is
read as it declares only where the front end reads every setting the statement decides alike under
its statements and the build's reading, as clang compares a module's language options and diagnostic
levels with the compilation's after both are processed. A setting is what a part of the front end is
handed and reads -- a flag, a list, the version, the time scale, a diagnostic's severity -- defaults
and what a compatibility mode gives already applied, so a list is the set the front end keeps and
two spellings of one version or one time scale are one. A statement decides its option's own
setting, and every setting a front end given that option alone reads differently under each value it
can take, where those are few, a flag's two and a compatibility mode's modes. A compatibility mode
has no setting of its own, since no part reads it once options are processed, only what it sets, so
`default` stated against a build read under `vcs` is refused at a flag the two read differently. A
warning's level decides the severity of each diagnostic its name stands for. A dependency the front
end reads otherwise is refused rather than read as a different library from the one its own build
makes, and one leaving any of them undeclared is read under the build's. A library that needs its
own time unit states it in its text with `timeunit` or `` `timescale ``, since a design element
stating none takes the tool's default (LRM 3.14.2.3, 22.7); one that needs its own keyword version
states it with `` `begin_keywords `` (LRM 22.14). `single_unit` and `coalesce_comb_updates` are each
library's own, the first deciding the units its text is read in and the second the dialect each of
its units is lowered in ([scheduling.md](scheduling.md)); where the command line gives either, its
answer is every library's. `assertions` is the root's, since it turns checking off for the whole
run, as `$assertoff` naming no scope does (LRM 20.11).

**A warning is set by its name, whichever part of the build finds it.** Some of what the standard
asks a tool to warn of is known only once a design is lowered, and its reader cannot tell that
warning from one found as the text was read, nor should they have to. So each warning Lyra finds has
a name beside the front end's, and everything that sets a level reaches both alike: `-W<name>`,
`-Wno-<name>`, `-Werror`, `[compile.warnings]`, a diagnostic pragma in the text, a waiver file, and
the rule that no warning is told of a published release. The front end decides for both, because it
alone holds the options, the pragmas and the waivers, so there is one answer and no second reading
of an option that could differ, as clang's one diagnostic engine answers for its parser and its code
generator. A warning made an error fails the build like any error and counts against
`--error-limit`. A waiver matching no message is listed where `--print-unused-waivers` asks, once
the command has looked at the whole design without an error, since a run that stopped early never
came to what the waiver may match. `lyra check` lowers nothing, so a waiver of a warning only
lowering finds is listed there as unused. The list is the front end's, about the waivers and not the
design, so no level reaches it and the closing count leaves it out. `--diag-json` is refused, since
the front end writes that file as it closes its own account, which Lyra closes in its place.

A cell is named `cell` in the build's default library and `library.cell` in any other, so a
library's cell has one name where the library is built and another where it is depended on, and the
two builds are not expected to share a kept unit. Two libraries declaring a package of one name
cannot be used together, whether they list one file or two: the standard has one package name space
and forbids a configuration to rebind a package (LRM 3.13, 33.4), and the front end reports the
duplicate under `duplicate-definition`, a warning that is an error by default.

## A dependency names a path or a version

```toml
[dependencies]
prim = { path = "../prim" }    # a directory whose lyra.toml declares library prim
uvm  = { version = "1.2" }     # a release of a library Lyra supports
```

The key is the library's name, because that name is written in source and is the library's own to
choose; a declaration found under another name is refused. A dependency naming both a path and a
version, or neither, says nothing a build could follow and is refused. A version is an upstream
release's own spelling, matched exactly, with no range, because a methodology library's releases are
few and a project moving between them reviews the move. A build holds one library of a name, each
read once however many libraries depend on it, and a library that reaches itself is refused.

**A supported library is a port Lyra ships.** A testbench is written against libraries its author
does not edit, published once and used as published, and a release written before Lyra existed may
need preparing before Lyra can build it -- its foreign code compiled with the right macros, a back
end the standard does not require replaced by one that it does. That preparation is the toolchain's,
never the user's, and once a project has built against one preparation it keeps getting that one. A
port is an upstream release as Lyra prepares it, identified by the library's name, the release, and
a port version counting Lyra's preparations of that release from 1, as vcpkg's `port-version` and
the Bazel Central Registry's `.bcr.<n>` do. Its content is an ordinary library declaration beside
the release's files, with the files Lyra adds and Lyra's patches applied, so a port is read as a
library of the project's own is, and differs only in what the build tells of its text. Its
dependencies each name a version, never a path: a release is used as it was published, so whatever
it reaches is published too, as crates.io refuses a package with a dependency that names only a
path.

**A build tells its user of no warning in a published release's text, and stops on an error in it.**
A warning is for whoever can change the text, and a project takes a release as it was published. So
the build reads every file of a port's tree, its declaration included, as a C++ compiler reads a
system header and Cargo reads a package taken from a registry. A file is the port's by being in its
tree, wherever a link there leads, so a store whose files are links to files elsewhere, as the one
Lyra ships is, publishes the same text. Of what is found in that text, the build shows only what is
an error by its own nature. No warning there is shown, the front end's or Lyra's, whatever the
command line turns on or makes an error, `-Weverything -Werror` included, and neither is one the
front end's reading of the standard makes an error, as clang hides a warning that defaults to an
error in a system header and Cargo caps a lint that denies by default. The release is fixed by its
digest while the front end moves, and a later front end warning of a published text must break no
build of it. A warning in the body of a macro the release defines is the release's too, wherever the
user expands the macro, while one about an argument the user hands the macro is the user's, since
that text is theirs. A library taken by its path is the project's own text, as a path dependency is
in Cargo, and is told of in full. The text Lyra supplies itself -- its definitions of `std`'s
classes and its coverage library -- is published in the same sense, as a C++ compiler's own headers
are system headers.

**A published port version is never changed.** Its content's digest is committed beside its recipe
and stated in the metadata the shipped tree carries, and a test of the merge gate reads every
shipped port back against that digest, so a changed recipe can only ever be a new port version, as
crates.io and the Bazel Central Registry never change a published version. The digest is SHA-256
over the tree's files in the order of their paths relative to the tree, written with `/`, each path
and each file's bytes preceded by its length, links followed, and no absolute path or time entering
it: it is published and kept, so any other tool can recompute it. A store finds a port at
`<name>/<version>/<port_version>`, and a tree whose metadata names another port is refused, so a
directory renamed or copied under another name is never taken as the port that name says.

**A project's lock records the port it took, and only the root's lock counts.** `lyra.lock`, beside
the root's `lyra.toml`, records for each supported library the build took its name, release, port
version and digest; Lyra writes it and the user commits it, as Cargo writes `Cargo.lock`. A release
the lock records is taken at the port version it names, and one it does not record is taken at the
latest port version shipped and recorded. The lock is written only after the whole graph resolves,
whole and by replacing the file, so a failure leaves the lock that was there, and an entry for a
library no longer declared is dropped. A dependency's own lock is not read, since the build has one
answer per name. A port is verified against the digest it was published with before the lock's, so a
modified installation is refused even where nothing is locked yet and is never written into a lock.
The lock states its format, because a later Lyra may change what an existing key means. A run told
`--locked` refuses where the lock would have to change, and writes nothing.

**A project moves to a newer port only when its user asks, and no build says one exists.**
`lyra update` resolves the project as a build does, with the lock's records of the libraries it
names set aside, or every record where it names none, so each of them is taken at the latest port of
its release; it writes the lock, prints each port that moved, and builds nothing, as `cargo update`
does. A name the project takes no port of is refused. A build stays silent about a newer port, as
Cargo, npm and Go stay silent about a newer release, since what a project builds against is its
lock's to say; telling a project that a version it took is unfit to use is the publisher's mark on
that version, which Cargo and the Bazel Central Registry call yanking.

**The store a port is taken from is a property of the run.** By default the ports are those shipped
beside the Lyra binary ([runtime_distribution.md](runtime_distribution.md)). `--ports <dir>`
replaces that store for one run -- an organization's own prepared ports, or a test's -- and is not a
search path: a locked port missing from it is an error, never a reason to look elsewhere. The lock
does not record the store, because the digest already says whether the content is the one recorded.

## The manifest holds what is true of the design for everyone who builds it

A manifest is committed and shared, so a value that differs per developer poisons it, and one that
differs per run makes it a record of somebody's last experiment. The line is drawn by one question:
**does the option change what program is elaborated and lowered, or how this run produces, executes
or reports on it?** Sources, include directories, defines, library search, the top, the
compilation-unit model, every option and warning level saying how the text is read (the language
version among them) and the assertion and covergroup policies change the program. `-o`, `--backend`,
`-O`, `--lto`, `--sanitize`, `--rebuild`, `--verify-cache`, `--no-pch`, `--format`, `--color`,
`--jobs`, `--cxx`, `--cache-dir`, `--ports`, `--locked`, `--time-trace` and `--stats-file` change
only how this run produces it -- `--backend` cannot change the program at all (`north_star.md`
invariant 3) -- and each is refused in the file by name, with the rule. The front end's tool limits
are refused the same way: raising a limit changes only whether the tool gives up before saying what
the design computes, so a manifest carrying one would record one machine's patience as a fact of the
design. How the front end shows its diagnostics and how many threads it uses have no key at all, and
the file refuses one as it refuses any key it does not know. A warning's level is different: a form
reported as an error is a program that does not build, so the level the library's text is written
for is a fact of the design, as Cargo's `[lints]` table is of a package. Every established manifest
format draws the same line as a file boundary: Cargo splits `Cargo.toml` from `.cargo/config.toml`,
npm `package.json` from `.npmrc`.

**An unknown key is an error, and the top-level table namespace is closed.** A key this version does
not know is reserved for free, and an older Lyra meeting a newer manifest fails loudly instead of
building a subtly different design, which is also why there is no schema-version field.

**A construct family may be given a policy only where the standard gives the design a control that
turns the family off, and the policy is that control held off from before time zero to the end of
the run.** What the design computes is then what the standard says it computes with the control off,
and the build carries nothing the off state never runs. Leaving a family out instead is not the same
program: an immediate assertion's expression may call a function that changes state (LRM 16.3), and
an action may declare static variables the design reads (LRM 6.21). `assertions = "check" | "skip"`
is `$assertoff` held so ([assertions.md](assertions.md)). `covergroups = "sample" | "skip"` is
`stop()` held so on every covergroup from its construction (LRM 19.8,
[verification_constructs.md](verification_constructs.md)): nothing the run does covers a bin, so a
query counts only what a database read back holds, an illegal bin is never reported, and a testbench
running until its coverage reaches a goal does not end. Each family gets its own field and its own
values, never a shared on-off switch. `coalesce_comb_updates` is no policy in this sense but a
dialect: a different schedule of the standard's, asked for as the one the design is written in
([scheduling.md](scheduling.md)).

**One table per question the design answers, not per consumer.** `[compile]` holds what the front
end reads (`std`, `timescale`, `single_unit`, `compat`, the tolerances, the ways text is read before
it is parsed, and the warnings under `[compile.warnings]`) beside what Lyra's lowering reads
(`assertions`, `covergroups`, `coalesce_comb_updates`), because from the design's side "compiled as
SV-2023, as a single unit, with its assertions skipped" is one statement, and which component acts
on each part is not the writer's to know. A key for one of the front end's options is the option's
name in `snake_case` and takes what the option takes, so a reader of slang's documentation knows
every one.

## The command line selects within the declaration

**Material accumulates; selection is replaced.** What the design is made of, and where to look for
more of it, accumulates: the manifest's values and the command line's are both in effect, and where
the two give one name a value -- a macro, a parameter -- the command line's stands, being what this
invocation said over what the file says every time. Which of several declared things to do this time
is replaced outright. A top is selection, though the standard permits several (LRM 3.11): a
developer typing `--top alu` under a manifest naming the testbench wants one module elaborated, and
under accumulation the option would have no visible effect, so `--top` replaces the manifest's list,
as `cargo run --bin x` selects among the binaries a manifest declares.

| Field                                      | Kind      | `lyra.toml` says | command line says               | result      |
| ------------------------------------------ | --------- | ---------------- | ------------------------------- | ----------- |
| `defines`, `incdir`, `searchdir`           | material  | `TRACE`          | `-D DEBUG`                      | both        |
| `files`, `command_files`, `dpi`            | material  | the source list  | (none: naming one skips it)     | the file's  |
| `dpi_defines`, `dpi_incdir`                | material  | `MODEL_TRACE`    | (none)                          | the file's  |
| `top`                                      | selection | `soc_tb`         | `--top alu`                     | `alu` alone |
| `std`, `single_unit`, `assertions`         | selection | `check`          | `--assertions skip`             | `skip`      |
| `covergroups`                              | selection | `sample`         | `--covergroups skip`            | `skip`      |
| `coalesce_comb_updates`                    | selection | `true`           | `--coalesce-comb-updates=false` | `false`     |
| `compat`, a tolerance                      | selection | `all`            | `--compat=vcs`                  | `vcs`       |
| `translate_off_format`, `ignore_directive` | material  | `pragma`         | `--ignore-directive=protect`    | both        |
| `[compile.warnings]`                       | selection | `"warn"`         | `-Werror=<name>`                | `error`     |

The text itself stands over both. A `` `begin_keywords `` region is read under the version it names
(LRM 22.14), and a diagnostic pragma sets a warning's level from its own line onward, whatever the
command line or the file said, because the line of text nearest a form is the most specific
statement of how it is to be read.

**A field is admitted only if the command line can express both of its values, or flipping it per
invocation is not a real operation.** A flag that only sets true cannot unset what a manifest set,
so `--assertions` and `--covergroups` take a named value, and `--coalesce-comb-updates` and
`--single-unit` take `=false`.

**A command's command line holds what the command acts on, and nothing else.** A command reading a
design is read on the front end's command line, which holds the front end's options and takes the
design's source files, beside the options of Lyra's that command acts on. `update` and the `cache`
commands read no design, so each has a line of its own holding only Lyra's options it acts on and,
for `update`, the libraries it names, or for `cache limit`, the size, anywhere on the line. Any
other option or word is refused by the parser, as one no part of the tool defines is, so a path it
names is never read, and what is refused depends on the command alone, as Cargo's subcommands each
declare their own arguments. `lyra <command> --help` lists what that command's line holds, and
`lyra --help` every option.

The merge of Lyra's own fields is per field, over parsed values. A command reading a design reads
Lyra's options on the front end's command line, where a single-valued option keeps the first value
it is given, so splicing a value of the manifest's in front of the invocation's would make the
manifest win every selection, and splicing one after would land its material after the caller's
where order is significant. An option that is the front end's alone is the exception, and is handed
to the front end's own parser as a command file is, after the invocation's words. The front end then
keeps the invocation's value of a single-valued option, a mode such as `compat` included, as it
keeps the command line's over a command file's, and adds the file's values to a list, where order
does not matter. A warning's level is handed as the `-W` options spelling it, ahead of the
invocation's, since of two naming one warning the front end keeps the later. A value a library's
file gives an option of the front end's that the front end does not take is refused where the file
wrote it, in every library and whatever the invocation gives, since which values an option takes is
the front end's to say.

## Where the file is, and what a path in it means

**The manifest is found by walking up from the working directory to the first `lyra.toml`**,
stopping at a directory holding `.git` or at the filesystem root. The first one found is the whole
answer, and two manifests are never merged, so the effective declaration is always readable from one
file. `--config <path>` names one directly and skips the walk; when none is found, the diagnostic
says where the walk began and where it stopped. **Naming a source input on the command line skips
discovery entirely** -- positional files and the front end's command-file options are source inputs,
a search path is not -- because that command line is already a complete design, and merging a
declaration found above it would make a third nobody asked for. So `lyra run --top Test test.sv`
means the same in every directory, and no flag to turn discovery off is needed. A command line
naming a source input and `--config` both names two designs and is refused, as
`cargo build --manifest-path` takes no source files: a file belongs in the declaration, where it is
read as part of its library.

**Every relative path resolves against the directory of the manifest that declares it, never against
the process's working directory.** A declaration is committed and read from every subdirectory
beneath it, so it may never mean different things depending on where it was invoked from; this is
the difference between the front end's `-F` and `-f`. Every path read out of a manifest is made
absolute against its directory before it reaches the front end, which would otherwise canonicalize
it against the working directory, and a path Lyra reports is shown resolved. `files` is an ordered
explicit list, and no path may be a pattern: a pattern makes the library a function of the directory
rather than of its declaration, and leaves source order to the filesystem where source order is
significant. Finding a cell by name is what `searchdir` and `searchext` are for, the search every
Verilog tool spells `-y` and `+libext+`.

**A source set may name the command files a build flow already writes, so the flow's list of sources
is the library's list and is not written twice.** Each is read as the front end reads one given with
`-F`, which is what its maintainer reads it as: its comments, quoting and environment variables are
the front end's, a relative path in it is spelled from the directory the command file lies in,
reached as the operating system reaches it, which is what the front end's changing into that
directory gives, and a nested `-f` keeps that directory and a nested `-F` moves it to the nested
file's, as LLVM resolves a nested response file from within a configuration file. **What a command
file lists stands beneath what its table lists itself**, as the library's material stands beneath
the design's: its sources come first, and of a macro both define, the table's definition is the one
read, since the statement naming a command file is the more specific one, as the front end's own
command line stands over a command file's. A command file is read only where its set is read into a
build, so a dependency's `[design]` names files nothing opens. A source set is one library's
material, so a command file may list only what a set holds -- sources, include directories, defines
and undefines, search directories and extensions -- as the front end's own listing of one
compilation unit (`-C`) admits only the options that unit's text is read under, and anything else is
the front end's own refusal where the file writes it, as it is in such a listing. A library file, a
library map or a listing of a unit of its own is refused as not yet supported, since a source set
does not yet carry one. A pattern is refused there as in `files`, though the front end would expand
it, for the reason above. A kept build is found by what each of its steps reads
([incremental_build.md](incremental_build.md)), and what a command file changes, a source or a
define, is something a step reads, so the file needs no place of its own in that.

**A path the front end reads that names nothing means what the same path means on the front end's
command line, and is reported where the declaration writes it**, whether in the manifest's own keys
or in a command file it lists. An include directory that names no directory is warned of under the
front end's own `command-line` warning, and reading goes on, as the front end and clang both treat
one; a search directory, a source file or a command file that names nothing stops the build. The
units the front end reads a declared set into look in a directory only when an include or a cell is
searched for, so what each path names is asked as the set is read into a build, and a dependency's
`[design]`, never read, is never asked. The paths of the foreign code and of a library's notices are
read by the foreign compiler and by the build, each of which reports them by path alone.

**The manifest supplies compiler inputs and nothing else.** It never changes the simulation's
environment: the program runs in the user's working directory, with the argv given after `--`,
identically whether or not a manifest was used. Every text of a build -- the library being built, a
library it depends on, a file named on the command line -- is read with `__lyra__` defined as 1,
beside the front end's own `__slang__`, so a source selects on the tool that will run it by the
first and on the parser reading it by the second; an invocation's `-U` takes either away and its
`-D` gives neither another value, and no macro states a version.

**What a build makes names a source by its path from the directory of the manifest declaring the
design**, and a source outside that directory by its absolute path; a design the command line names
is named from the directory the command was given in. That is every name a build writes into what it
makes: where a report says it was made, what `__FILE__` expands to (LRM 22.13 leaves the form to the
tool) and the `__FILE__` of foreign code Lyra compiles. As Cargo hands rustc a workspace's files by
their path from the workspace's root, a build is then the same build from a subdirectory or from
beside it, where a name from the working directory would make every unit new. A message Lyra prints
while it builds keeps the path from the working directory, since that is what an editor opens, and a
file is named as the front end opens it, its links followed.

## The schema

```toml
# Every relative path below resolves against this file's own directory.

[library]
name      = "soc"                                    # identity, an identifier; required of a dependency
command_files = ["flow/soc.f"]                       # material, ordered, beneath the keys below
files     = ["rtl/alu.sv", "rtl/regfile.sv", "..."]  # material, ordered
incdir    = ["rtl/include"]                          # material, this library's alone
export_incdir = ["include"]                          # material, a dependent's too
defines   = ["WIDTH=8"]                              # material
undefines = ["VENDOR_HACK"]                          # material
searchdir = ["vendor/prim"]                          # material
searchext = [".v"]                                   # material
dpi       = ["rtl/model.c"]                          # material, the foreign half
dpi_defines = ["MODEL_TRACE"]                        # material, the foreign half's macros
dpi_incdir  = ["rtl/c_include"]                      # material, the foreign half's headers
license_files = ["LICENSE"]                          # not material: the files its notices are in

[design]
top       = ["soc_tb"]                               # selection
params    = ["DEPTH=16"]                             # material
files     = ["tb/soc_tb.sv"]                         # material, read after the library's
defines   = ["TRACE"]                                # material, every library's in this build
dpi       = ["tb/dpi_stubs.c"]                       # material

[dependencies]
prim      = { path = "../prim" }                     # material: another library, by name
uvm       = { version = "1.2" }                      # material: a supported library, by release

[compile]
std         = "1800-2023"                            # selection
timescale   = "1ns/1ps"                              # selection
single_unit = true                                   # selection
assertions  = "check"                                # selection: "check" or "skip"
covergroups = "sample"                               # selection: "sample" or "skip"
coalesce_comb_updates = false                        # selection: the dialect the library is written in
compat      = "all"                                  # selection: a tolerant reading the front end names
allow_hierarchical_const = true                      # selection: any of the front end's tolerances
translate_off_format = ["pragma,translate_off,translate_on"]  # material

[compile.warnings]
bad-procedural-force = "warn"                        # selection: "ignore", "warn" or "error"
```

The keys from `command_files` to `dpi_incdir` are one thing, a source set: source text and what
reading it needs, the SystemVerilog and the foreign code its imports call alike. `[library]` holds
one beside its name and `[design]` one beside its roots, the same keys meaning the same in both but
for the macros `[design]` states, which are the whole build's, and `params` is the design's alone,
because a parameter override is applied to a root. The foreign half's macros and include directories
are its own, since its preprocessor is another program with another name space of macros, and they
are the part of a C build true for everyone who builds it, as Bazel's `defines` and `includes` stand
beside `copts`; there is no key for a compiler flag. A `config` block (LRM 33.4) chooses which
definition an instance binds to and is SystemVerilog source the front end reads; the manifest says
which library is built and what it is made of, and never grows a field for a configuration's work.

`license_files` names the files a library's notices are in -- its license, and the attributions it
asks a copy to keep -- as Cargo's `license-file` does for one. It is the library's alone and no
source: it changes nothing the design computes, and the notices a program built from the library and
a project holding it carry are read from it ([runtime_distribution.md](runtime_distribution.md)). A
port names its release's.

## Forbidden shapes

- **An invocation or machine property in the manifest** -- an output path, a compiler, an
  optimization level, a tool limit. It fails the requirement that a committed manifest is true for
  everyone who builds the design.
- **A path in a manifest resolved against the working directory.** It fails a declaration meaning
  the same wherever it was invoked from, which discovery from a subdirectory depends on.
- **A pattern in a source list.** It fails a library decided by its own declaration, and source
  order where order is significant.
- **Sources on the command line added to a discovered manifest's.** It fails the requirement that a
  command line naming sources is a complete design: it builds a third design assembled from a file
  the user may not have known was above them.
- **Manifests merged up the tree, or discovered per source file.** The first fails a declaration
  readable from one file; the second lets two sources in different directories disagree about the
  root.
- **A mode the manifest switches on, with a flag to escape it.** It fails one way to run the
  compiler: every invocation would carry the flag.
- **A dependency's `[design]`, defines or `[compile]` settings reaching its dependent, or a cell
  found in a library the naming one did not declare.** It fails the requirement that a library's
  cells are decided by its own declaration, never by another library's.
- **A version range, or a resolver choosing among releases.** It fails a project keeping the port it
  built against: a range resolves differently as releases appear.
- **A supported library patched in the project, or the user asked to patch it.** It fails using a
  library as published; preparing it is the toolchain's.
- **A published port version changed in place, or a port tree taken on its directory's name alone.**
  Each fails the requirement that what a lock records is the content a later build gets.
