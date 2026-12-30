#!/usr/bin/env python3
"""Central architecture / boundary policy enforcement.

Single entry point. Each rule is independent; rules are renumbered when
removed so the IDs stay contiguous.

Rules:

  A001  HIR sources may not reference MIR/runtime terms.
        Scope: src/lyra/hir/**, include/lyra/hir/**.
        Forbidden tokens: Runtime, Engine.

  A002  HIR may not include MIR headers.
        Scope: src/lyra/hir/**, include/lyra/hir/**.
        Forbidden include: #include "lyra/mir/...".

  A003  HIR and MIR may not include driver or backend headers.
        Scope: src/lyra/{hir,mir}/**, include/lyra/{hir,mir}/**.

  A004  Project APIs must use diag::Result<T>, not raw
        std::expected<..., diag::Diagnostic>.
        Scope: every .cpp/.hpp under src/lyra and include/lyra except
               include/lyra/diag/diagnostic.hpp.

  A005  No state class may hold a facts pointer/member. Facts are read-only
        inputs and must be passed alongside state, not embedded in it.
        Scope: every .hpp under src/lyra/lowering/**.

  A006  No `support::Unsupported(...)` helper. Unsupported features go
        through diag::Fail(...).

  A007  std::unexpected(...) is allowed only for direct propagation. New
        diagnostics must be built via diag::Fail (or diag::Make for the
        report-and-continue path).

  A008  A function whose name starts with `Lower` and returns an ID
        (`...Id`) must include Append|Add|Intern|Declare|Insert in its
        name. Pure translators must return data, not IDs.

  A009  A function whose name starts with `Lower` and returns
        `diag::Result<void>` must include Into|Append|Populate in its
        name (the destination must be visible from the name).

  A010  Function name matching `Lower*Data` must return data, not an Id,
        and must not take a mutable `*State&` parameter. Pure translators
        do not own the arena.

  A011  No `Lowered*` staging structs in the lowering layer. Semantic
        lowering must return the real IR object (`mir::Stmt`,
        `mir::Expr`, `hir::Stmt`, ...). Inventing a parallel `Lowered*`
        struct just to ship pre-append data is a fake IR.

  A012  Append* function bodies in the lowering layer must be thin
        storage. They may not call `Lower*(`, inspect `.kind`, downcast
        `.as<`, emit `diag::Fail`/`diag::Make`, or throw
        `InternalError`. Pure semantic lowering happens before
        Append; Append only stores already-lowered objects.
        Scope: src/lyra/lowering/**, include/lyra/lowering/**.
        Matches inline (`auto AppendXxx(...) -> Type {` /
        `void AppendXxx(...) {`) and out-of-line
        (`auto Class::AppendXxx(...) -> Type {` /
        `void Class::AppendXxx(...) {`) definition shapes.

  A013  A closed set of alternatives -- an `enum class` with three or more
        enumerators declared under include/lyra -- must be consumed by at
        least one `switch`. A switch is checked by -Werror=switch, so gaining
        an alternative breaks the build until every consumer says what it
        means. Reading the set with `==` alone is not consumption: the new
        alternative silently takes whichever side of the comparison did not
        name it, which is how a fact the front end resolved gets dropped
        without a trace. Where several places ask the same question of one
        set, give the question a name and define that name by one switch.
        A dump writer's switch does not count -- it renders every alternative
        by construction and decides nothing.
        A set nothing dispatches on -- metadata the compiler only prints, an
        encoding it only emits, an ordered scale consumers compare by
        position -- is exempt by saying "not a dispatch set" in the comment
        above it.
        Scope: every .cpp/.hpp under src/lyra and include/lyra, dump writers
               excepted.

  A017  A MIR node kind may not be split into a read form and a write form.
        An `XRefExpr` alternative standing beside an `XExpr` alternative says
        that reaching a thing to read it and reaching it to write it are
        different programs; they are not. Whether an access is read or
        written is its position in the enclosing expression -- its value
        category -- which is why every language MIR names as a peer has one
        node for both, and why a split one leaves each consumer to decide
        which half it is looking at.
        Scope: the ExprData and StmtData alternative lists.

  A014  Every `DiagCode` enumerator has an entry in the diagnostic registry.
        The registry is a table rather than a switch because it is read whole,
        to define every message of Lyra's in the front end's engine, as well
        as by code, so no `-Werror=switch` holds it complete. A code with no
        entry compiles, and the lookup then throws while reporting some other
        diagnostic, in front of a user.
        Scope: include/lyra/diag/diag_code.hpp, src/lyra/diag/diag_code.cpp.

  A015  Only type mapping names a runtime library type. A backend renders a
        type through the one dispatch that owns its spelling; a value-emission
        entry that writes `lyra::value::T::entry` itself is holding a
        target-language spelling, and the type's name then lives in two
        places. A free function of the runtime has no type to map through and
        is not this rule.
        Scope: src/lyra/backend/**, the type-mapping entry excepted.

  A016  Every MIR expression and statement alternative is read by both of
        MIR's consumers -- the C++ backend and the MIR-to-LIR lowering. A
        node kind only one of them names is one of two defects, and the
        suite catches neither: it carries one target's spelling, so the
        other consumer has no arm for it; or the other consumer lowers
        around it and silently drops what it meant. Both stay green,
        because the backend that does read it produces exactly the right
        answer. The dumper is not a consumer -- it renders every
        alternative by construction and decides nothing.
        Scope: include/lyra/mir/{expr,stmt}.hpp against
               src/lyra/backend/cpp/** and src/lyra/lowering/mir_to_lir/**.

  A018  How a reference reaches its target is decided once, by the route
        translation, and the compilation unit's declaration registry is that
        translation's input. A construct that consults the registry itself
        is deciding for its own case what the route decides for every case,
        and the two answers differ: the registry holds only the declarations
        of the unit being lowered, so a construct reading it refuses every
        target in another instance while the route reaches them all. No test
        run sees this. Each axis -- which construct states a target's value,
        and how the target is named -- is covered on its own, and only the
        combination is wrong, so both suites stay green.
        Scope: src/**, include/** outside the site that owns it -- the
               route translation, which reads the registry to build a leaf.

  A019  LIR names no MIR identity. A layer that holds the identity of the
        layer above it has two identity systems for one entity, and the
        second one drifts: a `mir::TypeId` or a class / member / method
        index arriving live means LIR is resolving against a pool it does
        not own. The boundary above this one is already checked, and the
        one rule covering only one of two boundaries is how the shape
        survives at the other.
        Scope: src/lyra/lir/**, include/lyra/lir/**.

  A020  A switch over a closed set of alternatives carries no `default:`.
        A013 makes such a set be consumed by a switch; this is the other
        half, and without it the first buys nothing -- `default:` is exactly
        what stops `-Werror=switch` reporting the alternative nobody
        handled, so a set gains a member and every switch keeps compiling
        while one of them silently answers wrongly. The set being the front
        end's rather than ours changes nothing: a release that adds a kind
        is the same event.
        Where the reachable alternatives are genuinely fewer than the
        enum's -- a narrowed parameter type, a set bounded by a caller --
        the arms that cannot arrive are still written out, because "cannot
        arrive" is a claim the next reader has to be able to check.
        Scope: every .cpp/.hpp under src/lyra and include/lyra.

  A021  A `std::visit` arm names the alternative it answers for. The
        `Overloaded` helper's guarantee, stated in its own header, is that a
        variant gaining an alternative leaves overload resolution nothing to
        select, so the call site fails to compile until someone says what the
        new one means. An arm declared `auto` accepts it instead. That is
        A020's `default:` in a visit's clothes and it costs the same thing:
        the set grows, every visit keeps compiling, and the alternative
        nobody considered is answered plausibly -- or throws at run time,
        where the build could have failed instead.
        Two generic lambdas are not this, and both stand in the tree. One
        bound to a name and called from a typed arm is shared code: the arm
        list above it still names every alternative, so it is the remedy
        rather than the defect. And a visit whose whole visitor is one
        generic lambda dispatches on nothing -- it applies one operation to
        every alternative and decides nothing, which is why the defect is a
        generic arm standing *beside* typed ones, silently taking whatever
        they did not name. So what this rule reads is the parameter of each
        arm of an `Overloaded` list, never the file.
        `auto` is one spelling of that arm and a bare template parameter is
        the other: an arm taking `T` itself accepts every alternative just as
        `auto` does, while one taking a family over it -- `Var<T>` -- names
        what it answers for and is an ordinary typed arm. Both spellings are
        read, because a rule that reads one of them is switched off by
        writing the other, which is how the last one here stood unseen.
        The rule carries no record of standing exceptions: the arm lists
        that held one when it was written now name every alternative they
        answer for, so any generic arm a visit gains from here is new. Most
        of them asked a question of a forty-odd-alternative type set and
        answered for a handful, and what emptied them was not transcription
        -- where four sites asked one question, the question moved onto the
        type beside `KindName`, the way `ContainerElementType` states its
        own, and each site now dispatches on the five alternatives that
        answer it.
        Scope: every .cpp/.hpp under src/lyra and include/lyra.

  A022  Nothing holds a sequence of compilation units. A unit is compiled
        alone and released as it is handed on, so a parameter, member or
        local whose type is a sequence of them, or of a record the same
        file declares holding one whole, is a step able to read every
        unit's contents at once -- which is the one thing a unit boundary
        exists to forbid, and which costs a peak proportional to the design
        rather than to its largest unit. Whatever such a step actually reads
        about each unit is a record the unit publishes, and the record is
        what crosses.
        An admitted entry carries its reason. A linker holds every artifact
        by right, and an in-process execution session is a linker; nothing
        else has one. An entry whose file no longer matches fails until it
        goes, so the record only shrinks.
        Scope: every .cpp/.hpp under src/lyra and include/lyra.

  A023  In the AST-to-HIR lowering, an expression a body states is lowered,
        never read for the value the elaboration settled. The front end folds
        every expression it can, so the opportunity is always there and taking
        it is always a choice: an elaboration-time answer becomes part of what
        is built where it could have been supplied to what is built, and two
        elaborations of one source then differ over something neither the
        language nor the artifact required them to differ over. What that costs
        is one compiled artifact per elaboration, which is the cost this
        compiler exists to avoid. A clause requiring a constant expression is
        not a reason to read one: it says the value is known, not that the
        artifact has to hold it. What a unit publishes about its ports and
        what a type is are exempt: both are part of what tells one class of
        a unit from another, so a value deciding either is already one
        artifact per value; so is a type spelled by what it holds, a member's
        default among it. So are the positions a longest static prefix
        names, which the standard fixes following elaboration (LRM 11.5.3):
        one that differs between objects is supplied to each construction,
        so the body stays one artifact for every value. A
        port's default is not among them -- it is evaluated for each instance
        that leaves the port unconnected (LRM 23.2.2.4). Asking whether an
        expression is a constant expression at all (LRM 11.2.1) -- evaluating
        it and keeping only whether that failed -- reads no value: the answer
        follows from the text and the types, and the types already tell one
        artifact from another.
        Scope: every .cpp/.hpp under src/lyra/lowering/ast_to_hir and
        include/lyra/lowering/ast_to_hir.

  A024  The text a backend produces is written into the artifact it will be
        read from, never composed as a value first. A node handing its text
        back makes that text somebody else's input, so a byte near the bottom
        of an expression is copied once per level above it and the cost of the
        stage is the text times its depth. `std::format` composes a value, so
        where a node's text is written it may not appear at all -- and it
        cannot, because its arguments would have to be the children's text.
        A name and a type spelling are written the same way: each is decided
        in one place and answers with what decides it, and the one reader
        that needs the characters as a value -- a file path -- writes them
        into a value of its own.
        Scope: every .cpp/.hpp under src/lyra/backend/cpp and
        include/lyra/backend/cpp.

  A025  HIR equality is derived and exact. The lowerings of one unit are one
        body where their HIR is equal, compared whole, so the comparison is
        what decides which instances run one body's code. A hand-written
        `operator==` can leave a field out, and a floating-point member
        compares as a number, which calls 0.0 and -0.0 one value and two
        identical NaNs two; either way two different programs compare equal,
        or one program compares unequal to itself. So every `operator==` a
        HIR node declares is `= default`, and a real value is held as the
        bits that represent it.
        Scope: include/lyra/hir/**.

  A026  Nothing reads what the front end folded where the language did not
        ask for a constant. A fold it made on its own -- a conditional
        operator whose condition happened to be constant, a sequence it found
        can never match -- holds a value some parameter decided, so a body
        lowered from the fold states that value where it could have been
        supplied, and two instances handed different values are two bodies
        where lowering the expression would have made one. Read the
        expression instead.
        Scope: every .cpp/.hpp under src/lyra/lowering/ast_to_hir and
        include/lyra/lowering/ast_to_hir.

  A027  An expression's type is interned through the one function that
        decides what it is: the type a declaration or the expression's own
        text states, or, for what an operation yields, the width, signedness
        and element count the standard fixes, numbered from zero. The front
        end hands an operation a range it took from an operand or settled from
        a select's base, which two instances given one name do not share, so a
        lowering that interns it holds a value its unit was never told apart
        by. Interning `*e.type` directly takes that range whichever kind of
        expression `e` is. What a unit publishes about its ports is exempt,
        as in A023: the front end records what settled it.
        Scope: every .cpp/.hpp under src/lyra/lowering/ast_to_hir and
        include/lyra/lowering/ast_to_hir.

  A028  The conformance suite is no part of Lyra. A simulator is held to the
        corpus by building the suite's runner alone, so nothing in the suite
        includes a Lyra header or Lyra's test framework, and no build file of
        it names a target outside it.
        Scope: conformance/.

  A029  A text a HIR declaration carries is spelling, or it is listed. HIR
        is where a frontend name becomes the compiler's identity, so after
        AST-to-HIR a name is text a user reads, a symbol a target spells, or
        the key a unit's boundary turns into an id once; nothing below finds a
        declaration by it, though a name from outside the design -- from
        foreign code or the run's command line -- is matched against the
        spelling at run time. Every text field of a HIR header -- a string, a
        qualified name, a path -- is classed in HIR_TEXT_FIELDS: as spelling,
        or as one a reader below AST-to-HIR still finds a declaration by,
        which names what finds it. What the compiler finds by name only
        shrinks: a field stops being found by name and leaves it. The run
        time finds by a name what the language itself names across a unit's
        boundary -- a defparam's target, the parameter a named or ordered
        assignment overrides -- with the resolution it gives a name foreign
        code hands it, since only the unit declaring that object holds its
        row. A new field is classed when it is written.
        Scope: include/lyra/hir/*.hpp.

  A030  Below AST-to-HIR nothing finds a declaration by name through HIR's
        lookups -- a helper, or a keyed pool's `IdOf` -- or through
        HIR-to-MIR's helpers that find one by its key's text or its path: a
        call of one is in HIR_LOOKUPS_BELOW, listed with what still finds
        that way, which only shrinks. The lists of helpers are the ones known;
        a new kind of lookup joins them where it is found.
        Scope: HIR-to-MIR, MIR, MIR-to-LIR, LIR and the backends, sources
        and headers.

  A031  Neither backend decides which operations a type has, or what one
        takes. Both read the implementation of the library's traits MIR
        states for a type, and the operations their code names; a backend
        asking for a type's whole interface is choosing among its operations,
        which then has to be chosen again, differently, by the other backend.
        A backend also asks no operation's declaration, which it is handed with
        the operation's body; only the lowering to LIR declares a function for
        an operation before its body is built, as code generation asks an
        item's signature.
        Scope: src/lyra/backend/, include/lyra/backend/,
        src/lyra/lowering/mir_to_lir/, include/lyra/lowering/mir_to_lir/.

  A032  The library is parametric in the types a design composes: code it
        has for every type never chooses what to do by a type's kind. A case
        on a value type's kind, a comparison with one, a question its kind
        answers -- called, or named as a concept -- the kind a facility
        declares for such a question, and an ask of a kind's own description
        each belong in a body MIR states for the type, or in an item of a
        trait it implements. A place that still chooses is in
        LIBRARY_TYPE_READS, listed with what it does, which only shrinks. The
        values the library defines itself, the integral among them, are no
        composed type, and a facility reaching one element of the kind it is
        for chooses nothing.
        Scope: src/lyra/runtime/, include/lyra/runtime/, src/lyra/value/,
        include/lyra/value/.

  A033  The summary of what a body accesses, for a wait, an implicit list or
        the run's order (LRM 9.4.2, 9.2.2.2.1, 4.7), is built in one place,
        from one statement of what the body's code reads, writes, declares and
        calls. A summary put together elsewhere states some of that and
        silently drops the rest -- a list that follows none of a default's calls, or
        excludes no function's own variables -- so nothing outside that place
        builds one with braces, names its `declared_statics` field where one
        is built (the compiler refuses a designated build that omits a field,
        so every build names it), or adds to what a summary held as `summary`
        reads, writes, declares or calls. An empty one, for a body nothing
        asks, is the default value and is not built. The record a body
        carries of that summary for the run is a translation of it, made whole
        in one place of its own, and is held to the same rule there.
        Scope: src/lyra/, include/lyra/, except
        src/lyra/lowering/ast_to_hir/accesses.cpp and
        src/lyra/lowering/hir_to_mir/access_summary.cpp.

  A034  A test keeps no more compiles going at once than its target reserves
        cores for. Bazel runs tests side by side on as many cores as it has,
        reserving one for each test unless told otherwise, so a test that
        hands a build a width of its own takes cores the tests beside it were
        given, and every one of them runs slower than its own work until the
        slowest runs out of time. A width given as a number after `-j`,
        `--jobs` or `--workers`, in a test's source or a build file's
        arguments, is therefore one, which every test reserves; a wider one
        is `CompilesAtOnce()`, which a `parallel_cc_test` target both
        reserves cores for and states. Only that macro writes a `cpu:` tag or
        the count it states, so the reservation and the count are one number.
        A width read from a constant of the test's own is not seen.
        Scope: tests/; every BUILD file and .bzl file, except
        tools/bazel/compiles_at_once.bzl.

  A035  Lowering to HIR reads a front-end scope's members only through
        `MembersOf` or `MembersOfType`, which count each member read. What a
        unit's lowering reads has to follow what the unit holds, and a
        question about one member answered by reading its siblings is work
        growing with the square of the scope; the count is how a growth test
        sees that, and a read made around the counted entry is a read no test
        can see. The front end's own `members()`, `membersOfType<T>()` and
        sibling chain are therefore read in one place.
        Scope: src/lyra/lowering/ast_to_hir/, include/lyra/lowering/ast_to_hir/,
        except include/lyra/lowering/ast_to_hir/scope_members.hpp.

  A036  Lowering reads what the front end's tree means, never the text the
        tree was built from. Whether a call is a task or a function, where a
        node was written, which kind of text gave a parameter its value: the
        front end decides each one from the text and states it on the bound
        node. A lowering that reads the syntax again decides it a second
        time, in a second place, and the two can disagree. So the lowering
        includes no syntax or token header, names no syntax node or token
        kind, and reaches no node's syntax.
        Scope: src/lyra/lowering/, include/lyra/lowering/.

  A037  The C++ backend writes a declaration's specifiers -- `static`,
        `extern`, `inline`, `constexpr`, `thread_local`, a weak definition's
        attribute, the symbol C code spells -- in one place, each derived
        from what the declaration states: what it is a member of, how it is
        linked, where its text is written, and for a function how it is handed
        its object and whether C code spells it. A specifier spelled as a
        string elsewhere is chosen by which function reached the
        declaration, which no rule on a branch sees, and every new kind of
        declaration then chooses it again.
        Scope: src/lyra/backend/cpp/, include/lyra/backend/cpp/, except
        include/lyra/backend/cpp/formatting.hpp.

  A038  An identity is a `base::Id`. A body's name reads an identity by its
        number only where its kind says the number holds still within the
        body, and the name does not compile over an identity whose kind says
        nothing. A struct written by hand to hold one number is not an
        identity to that walk but a plain number, so a kind declared that way
        would be read by its position without anyone having said its position
        is what it means, and no build would notice. So no struct named as an
        identity holds one number of its own.
        Scope: the compiler's layers -- src/lyra and include/lyra under hir,
        mir, lir, source and support.

  A039  What reading the design makes is kept under every question it asked
        of the world outside -- a file's bytes, where a path resolves, what a
        directory holds, an environment variable -- with the answer each got,
        and those questions are known only because each is asked through the
        recorder. One asked around it is an input no kept build's name holds:
        a build whose answer changed takes a stale result and runs it without
        a word, as an undeclared input leaves Bazel's build without a sandbox
        wrong and as rustc lints a query that reads untracked state. So the
        compiler opens, lists or asks the status of a file, the working
        directory or the environment only through the recorder. A place that
        reads around it for a reason of its own -- the store itself, what the
        build writes, an input of the action that names it, a question every
        build asks again -- is in READS_AROUND_THE_RECORDER with that reason,
        and an entry no longer read there fails, so a new one is a decision
        someone wrote down.
        Scope: src/lyra/, include/lyra/, except runtime/ and value/, where a
        simulation does its own I/O, and observed/, the recorder.

When a rule fires, the printed message includes a fixed reminder that the
fix is to change the ownership boundary, NOT to rename the function.

Usage:
  python3 tools/policy/check_architecture.py
"""

import re
import subprocess
import sys
from pathlib import Path


# Rule A001
HIR_FORBIDDEN_TERMS = ["Runtime", "Engine"]
HIR_FORBIDDEN_TERM_PATTERN = re.compile(
    r"\b(" + "|".join(HIR_FORBIDDEN_TERMS) + r")\b"
)

# Rule A002
HIR_FORBIDDEN_INCLUDE_PATTERN = re.compile(r'#\s*include\s*"lyra/mir/')

# Rule A003
IR_FORBIDDEN_INCLUDE_PATTERN = re.compile(
    r'#\s*include\s*"lyra/(driver|backend)/'
)

# Rule A004
RAW_EXPECTED_DIAGNOSTIC_PATTERN = re.compile(
    r"std::expected\s*<\s*[^<>]*?,\s*diag::Diagnostic\s*>",
    re.DOTALL,
)
RAW_EXPECTED_ALLOWED = frozenset({
    "include/lyra/diag/diagnostic.hpp",
})

# Rule A005
STATE_HOLDS_FACTS_PATTERN = re.compile(
    r"\b(?:const\s+)?[A-Za-z_][A-Za-z0-9_]*Facts\s*[*&]?\s*[A-Za-z_][A-Za-z0-9_]*_;"
)

# Rule A006
SUPPORT_UNSUPPORTED_PATTERN = re.compile(r"\bsupport::Unsupported\b")

# Rule A007
RAW_UNEXPECTED_PATTERN = re.compile(
    r"std::unexpected\s*\(\s*(?:lyra::)?diag::Diagnostic\b"
)

# Rule A011
LOWERED_STAGING_STRUCT_PATTERN = re.compile(
    r"\b(?:struct|class)\s+(Lowered[A-Z]\w*)\b"
)

# Rule A012
# Matches Append* function definition shapes used in this repo, both
# inline and out-of-line:
#   auto AppendXxx(...) -> Type {
#   void AppendXxx(...) {
#   auto Class::AppendXxx(...) -> Type {
#   void Class::AppendXxx(...) {
APPEND_FN_DEF_PATTERN = re.compile(
    r"\b(?:auto|void)\s+(?:\w+::)?(Append\w+)\s*\(([^;{]*?)\)"
    r"\s*(?:->[^;{]*?)?\{",
    re.DOTALL,
)
FORBIDDEN_IN_APPEND = (
    (re.compile(r"\bLower\w+\s*\("),
     "calls Lower*; lower before Append"),
    (re.compile(r"\.kind\b"),
     "inspects .kind; AST/HIR inspection belongs in Lower*"),
    (re.compile(r"\.as<"),
     "downcasts via .as<>; Append must store already-lowered objects"),
    (re.compile(r"\bdiag::(?:Fail|Make)\b"),
     "emits diag::Fail|Make; Append must not error"),
    (re.compile(r"\bthrow\s+(?:lyra::)?InternalError\b"),
     "throws InternalError; Append must not enforce semantic "
     "invariants -- check those at the lowering boundary"),
)

# Rules A008 / A009 / A010
LOWER_FN_PATTERN = re.compile(
    r"\bauto\s+(Lower\w*)\s*\(([^;{]*?)\)\s*->\s*([^;{]+?)\s*[;{]",
    re.DOTALL,
)
APPENDER_VERBS = frozenset({"Append", "Add", "Intern", "Declare", "Insert"})
INTO_VERBS = frozenset({"Into", "Append", "Populate"})
CAMEL_WORD_RE = re.compile(r"[A-Z][a-z0-9]*")


def _camel_words(name: str) -> list[str]:
    return CAMEL_WORD_RE.findall(name)


def _has_appender_verb(name: str) -> bool:
    return any(w in APPENDER_VERBS for w in _camel_words(name))


def _has_into_verb(name: str) -> bool:
    return any(w in INTO_VERBS for w in _camel_words(name))


RETURN_HAS_ID_RE = re.compile(r"\b\w+Id\b")
RESULT_VOID_RE = re.compile(r"\bdiag::Result\s*<\s*void\s*>")
LOWER_DATA_RE = re.compile(r"^Lower\w*Data$")
MUTABLE_STATE_PARAM_RE = re.compile(
    r"\b[A-Za-z_][A-Za-z0-9_]*State\s*&\s*\w+"
)

SKIP_PREFIXES = ("external/", "bazel-")
EXTENSIONS = frozenset({".cpp", ".hpp", ".cc", ".cxx", ".h", ".hh"})


# Architecture-violation hint printed under every rule. It tells the helper
# the fix is at the ownership boundary, not at the function name or IR shape.
VIOLATION_HINT = """
ARCHITECTURE POLICY VIOLATION

Do not fix this by renaming, carve-outs, or IR shape changes.
Fix the ownership boundary.

This usually means:
- semantic lowering must return data / full objects (no IDs, no
  arena mutation);
- append/add/insert functions must only store already-lowered objects
  and return IDs;
- raw std::expected must be wrapped as diag::Result;
- diagnostics must be built with diag::Fail (or diag::Make), not
  std::unexpected of a raw Diagnostic;
- arena allocation belongs at the owner boundary, not inside semantic
  lowering;
- a closed set of alternatives must be consumed by a switch, so the
  compiler holds every consumer to the whole set -- give the question
  each comparison asks a name, and define that name by one switch.

Stop and ask the user for architecture direction if the fix is not
obvious.
"""


def strip_comment(line: str) -> str:
    idx = line.find("//")
    return line[:idx] if idx != -1 else line


def iter_files(repo_root: Path, *roots: str, hpp_only: bool = False):
    for root in roots:
        base = repo_root / root
        if not base.exists():
            continue
        exts = ("*.hpp",) if hpp_only else ("*.cpp", "*.hpp")
        for ext in exts:
            for path in base.rglob(ext):
                rel = path.relative_to(repo_root).as_posix()
                if any(rel.startswith(p) for p in SKIP_PREFIXES):
                    continue
                yield path, rel


def iter_layer_files(repo_root: Path, layer: str):
    yield from iter_files(repo_root, f"src/lyra/{layer}", f"include/lyra/{layer}")


def iter_lyra_files(repo_root: Path):
    yield from iter_files(repo_root, "src/lyra", "include/lyra")


# Checks
def check_a001(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_layer_files(repo_root, "hir"):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            code = strip_comment(line)
            m = HIR_FORBIDDEN_TERM_PATTERN.search(code)
            if m:
                errors.append(
                    f"  {rel}:{lineno}: A001 forbidden term '{m.group(0)}'"
                )
    return errors


def check_a002(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_layer_files(repo_root, "hir"):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if HIR_FORBIDDEN_INCLUDE_PATTERN.search(line):
                errors.append(f"  {rel}:{lineno}: A002 {line.strip()}")
    return errors


def check_a003(repo_root: Path) -> list[str]:
    errors = []
    for layer in ("hir", "mir"):
        for path, rel in iter_layer_files(repo_root, layer):
            for lineno, line in enumerate(path.read_text().splitlines(), 1):
                if IR_FORBIDDEN_INCLUDE_PATTERN.search(line):
                    errors.append(f"  {rel}:{lineno}: A003 {line.strip()}")
    return errors


def check_a004(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_lyra_files(repo_root):
        if rel in RAW_EXPECTED_ALLOWED:
            continue
        text = path.read_text()
        for m in RAW_EXPECTED_DIAGNOSTIC_PATTERN.finditer(text):
            lineno = text.count("\n", 0, m.start()) + 1
            snippet = m.group(0).replace("\n", " ").strip()
            errors.append(f"  {rel}:{lineno}: A004 {snippet}")
    return errors


def check_a005(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(
            repo_root, "src/lyra/lowering", "include/lyra/lowering",
            hpp_only=True):
        text = path.read_text()
        for m in re.finditer(
                r"class\s+([A-Za-z_][A-Za-z0-9_]*State)\s*[^;{]*\{(.*?)\};",
                text, re.DOTALL):
            class_name = m.group(1)
            body = m.group(2)
            for f in STATE_HOLDS_FACTS_PATTERN.finditer(body):
                lineno = text.count(
                    "\n", 0, m.start() + m.group(0).find(f.group(0))) + 1
                errors.append(
                    f"  {rel}:{lineno}: A005 state '{class_name}' holds "
                    f"facts member: '{f.group(0)}'"
                )
    return errors


def check_a006(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_lyra_files(repo_root):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            code = strip_comment(line)
            if SUPPORT_UNSUPPORTED_PATTERN.search(code):
                errors.append(
                    f"  {rel}:{lineno}: A006 use diag::Fail(...) instead"
                )
    return errors


def check_a007(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_lyra_files(repo_root):
        if rel in RAW_EXPECTED_ALLOWED:
            continue
        text = path.read_text()
        for m in RAW_UNEXPECTED_PATTERN.finditer(text):
            lineno = text.count("\n", 0, m.start()) + 1
            tail = text[m.start():m.start() + 80].split("\n", 1)[0]
            errors.append(f"  {rel}:{lineno}: A007 {tail.strip()}")
    return errors


def _iter_lower_fns(repo_root: Path):
    seen: set[tuple[str, str]] = set()
    for path, rel in iter_lyra_files(repo_root):
        text = path.read_text()
        for m in LOWER_FN_PATTERN.finditer(text):
            name = m.group(1)
            args = m.group(2)
            ret = m.group(3).strip()
            key = (name, args)
            if key in seen:
                continue
            seen.add(key)
            lineno = text.count("\n", 0, m.start()) + 1
            yield rel, lineno, name, args, ret


def check_a008(repo_root: Path) -> list[str]:
    errors = []
    for rel, lineno, name, _, ret in _iter_lower_fns(repo_root):
        if RETURN_HAS_ID_RE.search(ret) and not _has_appender_verb(name):
            errors.append(
                f"  {rel}:{lineno}: A008 '{name}' returns Id ({ret}); "
                "fix the lowering/storage boundary -- pure translators must "
                "return data, not IDs"
            )
    return errors


def check_a009(repo_root: Path) -> list[str]:
    errors = []
    for rel, lineno, name, _, ret in _iter_lower_fns(repo_root):
        if RESULT_VOID_RE.search(ret) and not _has_into_verb(name):
            errors.append(
                f"  {rel}:{lineno}: A009 '{name}' returns Result<void>; "
                "either rename with Into/Append/Populate to make the "
                "destination visible, or change the boundary so the function "
                "returns the produced object"
            )
    return errors


def check_a011(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(
            repo_root, "src/lyra/lowering", "include/lyra/lowering"):
        text = path.read_text()
        for m in LOWERED_STAGING_STRUCT_PATTERN.finditer(text):
            lineno = text.count("\n", 0, m.start()) + 1
            errors.append(
                f"  {rel}:{lineno}: A011 staging struct '{m.group(1)}'; "
                "return the real IR object (mir::Stmt / mir::Expr / "
                "hir::Stmt / ...) and do append at the owner boundary"
            )
    return errors


def _balanced_close(text: str, open_idx: int) -> int:
    depth = 1
    i = open_idx + 1
    while i < len(text) and depth > 0:
        c = text[i]
        if c == "{":
            depth += 1
        elif c == "}":
            depth -= 1
        i += 1
    return i


def check_a012(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(
            repo_root, "src/lyra/lowering", "include/lyra/lowering"):
        text = path.read_text()
        for m in APPEND_FN_DEF_PATTERN.finditer(text):
            name = m.group(1)
            brace_idx = m.end() - 1
            body_end = _balanced_close(text, brace_idx)
            body = text[brace_idx + 1:body_end - 1]
            for pat, msg in FORBIDDEN_IN_APPEND:
                bm = pat.search(body)
                if bm:
                    abs_offset = brace_idx + 1 + bm.start()
                    lineno = text.count("\n", 0, abs_offset) + 1
                    errors.append(
                        f"  {rel}:{lineno}: A012 '{name}' {msg}"
                    )
    return errors


def check_a010(repo_root: Path) -> list[str]:
    errors = []
    for rel, lineno, name, args, ret in _iter_lower_fns(repo_root):
        if not LOWER_DATA_RE.match(name):
            continue
        if RETURN_HAS_ID_RE.search(ret):
            errors.append(
                f"  {rel}:{lineno}: A010 '{name}' is a *Data translator but "
                f"returns an Id ({ret}); pure translators return data"
            )
        for sm in MUTABLE_STATE_PARAM_RE.finditer(args):
            start = sm.start()
            preceding = args[max(0, start - 8):start]
            if "const " in preceding:
                continue
            errors.append(
                f"  {rel}:{lineno}: A010 '{name}' takes mutable State& "
                f"({sm.group(0).strip()}); pure translators do not own arenas"
            )
    return errors


# Rule A013
MIN_ALTERNATIVES = 3
ENUM_DECL_PATTERN = re.compile(r"enum class (\w+)[^{;]*\{(.*?)\}", re.S)
ENUM_BODY_COMMENT_PATTERN = re.compile(r"//[^\n]*|/\*.*?\*/", re.S)
ENUMERATOR_PATTERN = re.compile(r"(?:^|,)\s*(k\w+)")
NOT_A_DISPATCH_SET_MARKER = "not a dispatch set"


def enumerators(body: str) -> list[str]:
    """The names an enum body declares.

    A comment inside the body can hold a word that reads like an enumerator
    (`kill` in prose about `kKilled`), so comments come out before counting.
    """
    return ENUMERATOR_PATTERN.findall(ENUM_BODY_COMMENT_PATTERN.sub("", body))


def leading_comment(text: str, start: int) -> str:
    """The contiguous `//` block immediately above the declaration."""
    # Whole lines only: what indents the declaration is no line above it.
    lines = text[:text.rfind("\n", 0, start) + 1].splitlines()
    block = []
    for line in reversed(lines):
        stripped = line.strip()
        if not stripped.startswith("//"):
            break
        block.append(stripped)
    return "\n".join(reversed(block))


def switches_on(blob: str, name: str) -> bool:
    """Whether anything switches on our enum of this name.

    A qualification naming slang is slang's own enum, which may share the
    name and says nothing about how ours is consumed.
    """
    for m in re.finditer(rf"case\s*((?:\w+::)*){re.escape(name)}::", blob):
        if "slang" not in m.group(1):
            return True
    return False


def check_a013(repo_root: Path) -> list[str]:
    declarations = []
    for path, rel in iter_lyra_files(repo_root):
        if Path(rel).stem == "dump":
            continue
        text = path.read_text()
        for m in ENUM_DECL_PATTERN.finditer(text):
            values = enumerators(m.group(2))
            if len(values) < MIN_ALTERNATIVES:
                continue
            if NOT_A_DISPATCH_SET_MARKER in leading_comment(text, m.start()):
                continue
            lineno = text.count("\n", 0, m.start()) + 1
            declarations.append((m.group(1), rel, lineno, len(values)))

    consumers = []
    for path, rel in iter_lyra_files(repo_root):
        if Path(rel).stem == "dump":
            continue
        consumers.append(path.read_text())
    blob = "\n".join(consumers)

    errors = []
    for name, rel, lineno, count in declarations:
        if switches_on(blob, name):
            continue
        errors.append(
            f"  {rel}:{lineno}: A013 '{name}' has {count} alternatives and "
            f"nothing switches on it; a comparison lets a new one pass "
            f"unnoticed"
        )
    return errors


# Rule A014
DIAG_CODE_HEADER = "include/lyra/diag/diag_code.hpp"
DIAG_CODE_SOURCE = "src/lyra/diag/diag_code.cpp"
DIAG_CODE_ENUM_PATTERN = re.compile(r"enum class DiagCode[^{]*\{(.*?)\n\};", re.S)
DIAG_CODE_ENTRY_PATTERN = re.compile(r"DiagCode::(\w+)\s*[,)]")


def check_a014(repo_root: Path) -> list[str]:
    header = repo_root / DIAG_CODE_HEADER
    source = repo_root / DIAG_CODE_SOURCE
    if not header.exists() or not source.exists():
        return []
    declared = DIAG_CODE_ENUM_PATTERN.search(header.read_text())
    if not declared:
        return [f"  {DIAG_CODE_HEADER}: A014 DiagCode declaration not found"]
    registered = set(DIAG_CODE_ENTRY_PATTERN.findall(source.read_text()))
    return [
        f"  {DIAG_CODE_HEADER}: A014 '{name}' has no registry entry in "
        f"{DIAG_CODE_SOURCE}"
        for name in enumerators(declared.group(1))
        if name not in registered
    ]


# Rule A015
# A runtime library type reached into always spells the type and then a member
# of it, which is what separates naming a type from naming a free function of
# the same namespace.
RUNTIME_TYPE_LITERAL_PATTERN = re.compile(
    r'"[^"]*\blyra::(?:value|runtime)::[A-Za-z_]\w*::'
)
RUNTIME_TYPE_LITERAL_ALLOWED = frozenset({
    "src/lyra/backend/cpp/render_type.cpp",
})


def check_a015(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(repo_root, "src/lyra/backend"):
        if rel in RUNTIME_TYPE_LITERAL_ALLOWED:
            continue
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if RUNTIME_TYPE_LITERAL_PATTERN.search(line):
                errors.append(
                    f"  {rel}:{lineno}: A015 names a runtime library type; "
                    f"render it through type mapping"
                )
    return errors


# Rule A016
REF_NODE_PATTERN = re.compile(r"RefExpr$")

MIR_EXPR_HEADER = "include/lyra/mir/expr.hpp"
MIR_STMT_HEADER = "include/lyra/mir/stmt.hpp"
MIR_CONSUMERS = (
    ("the C++ backend", ("src/lyra/backend/cpp", "include/lyra/backend/cpp")),
    (
        "MIR-to-LIR",
        ("src/lyra/lowering/mir_to_lir",
         "include/lyra/lowering/mir_to_lir"),
    ),
)


def variant_alternatives(text: str, alias: str) -> list[str]:
    m = re.search(rf"using {alias} = std::variant<(.*?)>;", text, re.S)
    if not m:
        return []
    return [
        part.strip()
        for part in m.group(1).replace("\n", " ").split(",")
        if part.strip()
    ]


def consumer_text(repo_root: Path, roots: tuple[str, ...]) -> str:
    parts = []
    for root in roots:
        for path, _ in iter_files(repo_root, root):
            parts.append(path.read_text())
    return "\n".join(parts)


def check_a017(repo_root: Path) -> list[str]:
    errors = []
    for header, alias in (
        (MIR_EXPR_HEADER, "ExprData"),
        (MIR_STMT_HEADER, "StmtData"),
    ):
        text = (repo_root / header).read_text()
        names = set(variant_alternatives(text, alias))
        for name in sorted(names):
            plain = REF_NODE_PATTERN.sub("Expr", name)
            if plain == name or plain not in names:
                continue
            errors.append(
                f"  {header}: A017 '{name}' stands beside '{plain}'; whether "
                f"an access is read or written is its position, not its node "
                f"kind, so the two are one node and the target language has "
                f"one node for them too"
            )
    return errors


def check_a016(repo_root: Path) -> list[str]:
    texts = {
        label: consumer_text(repo_root, roots) for label, roots in MIR_CONSUMERS
    }
    errors = []
    for header, alias in (
        (MIR_EXPR_HEADER, "ExprData"),
        (MIR_STMT_HEADER, "StmtData"),
    ):
        text = (repo_root / header).read_text()
        for name in variant_alternatives(text, alias):
            pattern = re.compile(rf"\bmir::{re.escape(name)}\b")
            missing = [
                label
                for label, blob in texts.items()
                if not pattern.search(blob)
            ]
            if not missing:
                continue
            errors.append(
                f"  {header}: A016 '{name}' is not read by "
                f"{' and '.join(missing)}; a node kind one consumer never "
                f"names carries that consumer's spelling, or the other one "
                f"drops what it means"
            )
    return errors


# Rule A018
DECLARATION_REGISTRY_PATTERN = re.compile(r"\bLookupStructuralDataObjectBinding\b")
DECLARATION_REGISTRY_OWNERS = frozenset(
    {
        # Declares and defines the registry.
        "include/lyra/lowering/ast_to_hir/unit_lowerer.hpp",
        "src/lyra/lowering/ast_to_hir/unit_lowerer.cpp",
        # Builds a route's leaf from what this unit declares.
        "src/lyra/lowering/ast_to_hir/reference_route.cpp",
    }
)


def check_a018(repo_root: Path) -> list[str]:
    errors = []
    for root in ("src/lyra", "include/lyra"):
        for path, rel in iter_files(repo_root, root):
            if rel in DECLARATION_REGISTRY_OWNERS:
                continue
            for lineno, line in enumerate(path.read_text().splitlines(), 1):
                if DECLARATION_REGISTRY_PATTERN.search(line):
                    errors.append(
                        f"  {rel}:{lineno}: A018 consults the declaration "
                        f"registry; what a name reaches is the route's "
                        f"answer, and a construct that asks for itself "
                        f"refuses every target outside this unit"
                    )
    return errors


# Rule A019
LIR_NAMES_MIR_PATTERN = re.compile(
    r'#\s*include\s*"lyra/mir/|\bmir::'
)


def check_a019(repo_root: Path) -> list[str]:
    errors = []
    for root in ("src/lyra/lir", "include/lyra/lir"):
        for path, rel in iter_files(repo_root, root):
            for lineno, line in enumerate(path.read_text().splitlines(), 1):
                if LIR_NAMES_MIR_PATTERN.search(line):
                    errors.append(
                        f"  {rel}:{lineno}: A019 names a MIR identity; the "
                        f"layer above owns it, and holding it here is a "
                        f"second identity system for one entity"
                    )
    return errors


# Rule A020
#
# The switches that carried `default:` when this rule was written, keyed by the
# file and the set they dispatch on so an entry survives the code moving. A
# switch not listed here fails, so nothing new joins; an entry whose switch has
# been written out fails until the entry goes, so the record only ever shrinks
# and is therefore what is left to do. Do not add to it.
#
# Where one file switches over one set more than once, those switches share a
# key, so the entry stays satisfied until the last of them is written out. That
# is coarser than one entry per switch, and it hides nothing new: a key is here
# only because a switch under it already carried a `default:`.
A020_STANDING = frozenset({
    ("src/lyra/lowering/ast_to_hir/declared_design.cpp",
     "slang::ast::SymbolKind"),
    ("src/lyra/lowering/ast_to_hir/expression/query.cpp", "KnownSystemName"),
    ("src/lyra/lowering/ast_to_hir/expression/query.cpp", "QueryKind"),
    ("src/lyra/lowering/ast_to_hir/expression/slang_atoms.cpp",
     "slang::ast::UnaryOperator"),
    ("src/lyra/lowering/ast_to_hir/expression/slang_atoms.cpp",
     "KnownSystemName"),
    ("src/lyra/lowering/ast_to_hir/type.cpp", "slang::ast::SymbolKind"),
    ("src/lyra/lowering/ast_to_hir/unit_identity.cpp", "SymbolKind"),
    ("src/lyra/lowering/hir_to_mir/expression/system/file_io.cpp",
     "support::BuiltinFn"),
})

SWITCH_KEYWORD_PATTERN = re.compile(r"\bswitch\s*\(")
SCOPED_CASE_PATTERN = re.compile(r"\bcase\s+\w+(?:::\w+)+\s*:")
DEFAULT_LABEL_PATTERN = re.compile(r"\bdefault\s*:")


def switch_bodies(text: str) -> list[tuple[int, str]]:
    """Each switch body in `text`, as (offset of the body, its source).

    The body is brace-matched from the `{` that opens it, so a switch nested
    inside another is returned on its own and its labels are not read as the
    outer one's.
    """
    bodies = []
    for m in SWITCH_KEYWORD_PATTERN.finditer(text):
        open_brace = text.find("{", m.end())
        if open_brace < 0:
            continue
        depth = 0
        for i in range(open_brace, len(text)):
            if text[i] == "{":
                depth += 1
            elif text[i] == "}":
                depth -= 1
                if depth == 0:
                    bodies.append((open_brace, text[open_brace + 1:i]))
                    break
    return bodies


def labels_at_top_level(body: str, pattern: re.Pattern[str]) -> bool:
    """Whether `pattern` matches a label belonging to this switch itself.

    A match inside a nested block is that block's, so only depth zero counts.
    """
    depth = 0
    index = 0
    while index < len(body):
        char = body[index]
        if char == "{":
            depth += 1
        elif char == "}":
            depth -= 1
        elif depth == 0:
            m = pattern.match(body, index)
            if m is not None:
                return True
        index += 1
    return False


def switched_set(body: str) -> str:
    """The set a switch dispatches on, read off its first scoped case label.

    This is what an entry is keyed by rather than a line number, so the
    record survives the code moving and still names one switch.
    """
    m = SCOPED_CASE_PATTERN.search(body)
    if m is None:
        return ""
    label = m.group(0)
    return label[label.index("case") + 4:label.rindex("::")].strip()


def check_a020(repo_root: Path) -> list[str]:
    errors = []
    seen = set()
    for path, rel in iter_lyra_files(repo_root):
        text = path.read_text()
        for offset, body in switch_bodies(text):
            if not labels_at_top_level(body, SCOPED_CASE_PATTERN):
                continue
            if not labels_at_top_level(body, DEFAULT_LABEL_PATTERN):
                continue
            entry = (rel, switched_set(body))
            seen.add(entry)
            if entry in A020_STANDING:
                continue
            lineno = text.count("\n", 0, offset) + 1
            errors.append(
                f"  {rel}:{lineno}: A020 a switch over {entry[1]} carries "
                f"`default:`, which is what stops the compiler reporting the "
                f"alternative nobody handled"
            )
    for entry in sorted(A020_STANDING - seen):
        errors.append(
            f"  {entry[0]}: A020 the record still lists a switch over "
            f"{entry[1]} that no longer carries `default:`; drop the entry, "
            f"so the record only ever shrinks"
        )
    return errors


# Rule A021
#
# An arm of an `Overloaded` list is a lambda whose parameter names the
# alternative it answers for, so the arm is found by its parameter. `[` and
# `]` do not count toward depth: at arm level the only brackets are a
# lambda's capture list, and a subscript can only stand inside an arm's own
# parentheses or braces, which do count.
OVERLOADED_PATTERN = re.compile(r"\bOverloaded\s*\{")
GENERIC_ARM_PATTERN = re.compile(
    r"\]\s*\(\s*(?:const\s+)?auto\s*(?:&&|&|\*)?\s*(?:[A-Za-z_]\w*)?\s*\)"
)
# `auto` is one spelling of the same arm and a bare template parameter is the
# other: an arm taking `T` itself accepts every alternative, while one taking a
# family over it -- `Var<T>`, `SampledHistory<T>` -- names what it answers for
# and is an ordinary typed arm. Only the first is matched, which is why the
# parameter type is held to the template parameter by name.
TEMPLATE_ARM_PATTERN = re.compile(
    r"\]\s*<\s*typename\s+(?P<parameter>[A-Za-z_]\w*)\s*>\s*"
    r"\(\s*(?:const\s+)?(?P=parameter)\s*(?:&&|&|\*)?\s*(?:[A-Za-z_]\w*)?\s*\)"
)


# Rule A022
# A compiled unit is one layer's compilation unit, and the rule is about
# holding a sequence of whole units, so each layer's spelling is matched, and
# so is a sequence of a record a file declares holding one whole unit. Every
# `CompilationUnit` is one of the three layers', so the name written inside
# its own namespace is matched too.
A022_UNIT = r"(?:(?:lyra::)?(?:hir|mir|lir)::)?CompilationUnit\b"
A022_SEQUENCE = r"\b(?:std::)?(?:span\s*<\s*const\s+|vector\s*<\s*)"
A022_PATTERN = re.compile(A022_SEQUENCE + A022_UNIT + r"\s*>")
A022_RECORD_OPENING = re.compile(r"\b(?:struct|class)\s+(\w+)\b[^;{()]*\{")
A022_MEMBER = re.compile(
    r"^\s*" + A022_UNIT + r"\s+\w+\s*(?:;|\{|=)", re.MULTILINE)


def a022_records(text: str) -> list[str]:
    """Each record `text` declares with a whole compilation unit as a member,
    read off the record's own braces, so a member's initializer or an inline
    function before it does not end the record early."""
    names = []
    for opening in A022_RECORD_OPENING.finditer(text):
        depth = 1
        own = []
        for char in text[opening.end():]:
            if char == "{":
                depth += 1
            elif char == "}":
                depth -= 1
                if depth == 0:
                    break
            elif depth == 1:
                own.append(char)
        if A022_MEMBER.search("".join(own)):
            names.append(opening.group(1))
    return names

A022_ADMITTED: dict[str, str] = {}

# Rule A023
# The two ways to reach the answer the front end already has for an expression:
# take the value it cached on the expression, or evaluate the expression again.
A023_PATTERN = re.compile(r"(?:->|\.)\s*(?:getConstant|eval)\s*\(")

# An evaluation kept only for whether it failed, which says whether the
# expression is a constant expression and drops the value.
A023_CONSTNESS_PATTERN = re.compile(
    r"(?:->|\.)\s*eval\s*\([^()]*\)\s*\.\s*bad\s*\(\s*\)")

# Where reading one is not the lowering of a body. What a unit publishes about
# its ports and what a type is are part of what the unit's class is compared
# by: a value that decides either already tells one class from another, so the
# artifact is already one per value and reading the value costs no second one.
# The same holds where a type is spelled by what it holds, a member's default
# among it.
# The positions a longest static prefix names are the standard's own values
# known following elaboration (LRM 11.5.3). An index every object built from
# the text reads alike is the text's own, read where the prefix is settled; one
# that differs is lowered, and each object derives its position from it as it
# is constructed, so the body is still one artifact for every value.
# Everything else is the case the rule is for, a port's default included -- it
# is written in the header, but it is evaluated for each instance that leaves
# the port unconnected (LRM 23.2.2.4), and so is a body's expression like any
# other.
A023_EXEMPT = (
    "src/lyra/lowering/ast_to_hir/part_positions.cpp",
    "src/lyra/lowering/ast_to_hir/port_expression.cpp",
    "src/lyra/lowering/ast_to_hir/type.cpp",
)


def check_a023(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(
            repo_root,
            "src/lyra/lowering/ast_to_hir",
            "include/lyra/lowering/ast_to_hir"):
        if rel in A023_EXEMPT:
            continue
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            code = A023_CONSTNESS_PATTERN.sub("", strip_comment(line))
            if A023_PATTERN.search(code):
                errors.append(
                    f"  {rel}:{lineno}: A023 takes an expression for the value "
                    f"the elaboration settled instead of lowering it; lower "
                    f"it, or -- if the standard fixes that position before the "
                    f"program runs -- say so where the positions the standard "
                    f"fixes are named, with the clause"
                )
    return errors


# Rule A024
# `std::format` composes a value out of its arguments. `std::format_to` writes
# into a destination, which is the shape a backend's text takes, so the two are
# told apart by what follows the name.
COMPOSED_TEXT_PATTERN = re.compile(r"\bstd::format\s*\(")


def check_a024(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(
            repo_root, "src/lyra/backend/cpp", "include/lyra/backend/cpp"):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if COMPOSED_TEXT_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A024 composes text as a value; write "
                    f"the pieces into the artifact instead, and where a reader "
                    f"needs the characters as a value, write them into one"
                )
    return errors


def check_a022(repo_root: Path) -> list[str]:
    errors = []
    seen: set[str] = set()
    for path, rel in iter_lyra_files(repo_root):
        text = path.read_text()
        held = [
            re.compile(A022_SEQUENCE + re.escape(name) + r"\s*>")
            for name in a022_records(text)
        ]
        for lineno, line in enumerate(text.splitlines(), start=1):
            code = strip_comment(line)
            if not A022_PATTERN.search(code) and not any(
                    pattern.search(code) for pattern in held):
                continue
            seen.add(rel)
            if rel in A022_ADMITTED:
                continue
            errors.append(
                f"  {rel}:{lineno}: A022 holds a sequence of compilation "
                f"units; what a step reads about each one is a record that "
                f"unit publishes, and only the record crosses"
            )
    for rel in sorted(set(A022_ADMITTED) - seen):
        errors.append(
            f"  {rel}: A022 the record still admits this file, which holds no "
            f"such sequence now; drop the entry, so the record only ever "
            f"shrinks"
        )
    return errors


def overloaded_bodies(text: str) -> list[tuple[int, str]]:
    """Each `Overloaded{...}` arm list in `text`, as (offset of `{`, source)."""
    bodies = []
    for m in OVERLOADED_PATTERN.finditer(text):
        open_brace = m.end() - 1
        end = _balanced_close(text, open_brace)
        bodies.append((open_brace, text[open_brace + 1:end - 1]))
    return bodies


def generic_arms(body: str) -> list[int]:
    """Offsets in `body` of the arms this list declares `auto`.

    A match inside an arm's own body belongs to that arm -- a generic lambda
    handed to an algorithm, say -- so only depth zero counts.
    """
    depth = 0
    found = []
    for index, char in enumerate(body):
        if char in "{(":
            depth += 1
        elif char in "})":
            depth -= 1
        elif depth == 0 and (
            GENERIC_ARM_PATTERN.match(body, index)
            or TEMPLATE_ARM_PATTERN.match(body, index)
        ):
            found.append(index)
    return found


def check_a021(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_lyra_files(repo_root):
        text = path.read_text()
        for offset, body in overloaded_bodies(text):
            for at in generic_arms(body):
                lineno = text.count("\n", 0, offset + 1 + at) + 1
                errors.append(
                    f"  {rel}:{lineno}: A021 a visit arm whose parameter names "
                    f"no alternative -- `auto`, or the template parameter "
                    f"itself -- answers for every one of them, the alternative "
                    f"nobody has written yet included"
                )
    return errors


# Rule A025
# An equality or inequality declaration up to where it ends: a `;` for one
# declared here, a `{` for one written out.
EQUALITY_DECL_PATTERN = re.compile(r"\boperator\s*[!=]=\s*\([^;{]*[;{]", re.DOTALL)
DERIVED_EQUALITY_PATTERN = re.compile(r"=\s*default\s*;$")
FLOATING_TYPE_PATTERN = re.compile(r"\b(?:double|float)\b")
BLOCK_COMMENT_PATTERN = re.compile(r"/\*.*?\*/", re.DOTALL)
# Where a function's body opens: its parameter list's close, then qualifiers or
# a trailing return type, then the brace. An innermost parenthesized group, and
# a trailing return type up to where its declaration goes on.
FUNCTION_BODY_OPEN_PATTERN = re.compile(r"\)[^;{}()=]*\{")
PAREN_GROUP_PATTERN = re.compile(r"\([^()]*\)")
TRAILING_RETURN_PATTERN = re.compile(r"->[^;{=]*")


def blank_keeping_lines(match: re.Match) -> str:
    """The match's text reduced to its line breaks, so a line number still
    points at the source."""
    return "\n" * match.group(0).count("\n")


def blank_function_bodies(code: str) -> str:
    """`code` with every function body reduced to its line breaks."""
    at = 0
    while m := FUNCTION_BODY_OPEN_PATTERN.search(code, at):
        start = m.end() - 1
        depth = 0
        for end in range(start, len(code)):
            depth += {"{": 1, "}": -1}.get(code[end], 0)
            if depth == 0:
                break
        body = code[start:end + 1]
        code = code[:start] + "\n" * body.count("\n") + code[end + 1:]
        at = start
    return code


def a025_violations(text: str) -> list[tuple[int, str]]:
    """Each (line, reason) in `text` where HIR equality is not derived exactly."""
    found = []
    text = BLOCK_COMMENT_PATTERN.sub(blank_keeping_lines, text)
    code = "\n".join(strip_comment(line) for line in text.splitlines())
    for m in EQUALITY_DECL_PATTERN.finditer(code):
        if not DERIVED_EQUALITY_PATTERN.search(m.group(0)):
            found.append((
                code.count("\n", 0, m.start()) + 1,
                "declares an equality that is not derived"))
    # A floating-point type named outside every function's body, parameter list
    # and return type: a member, an alternative a member may hold, or an
    # element of one.
    outside = blank_function_bodies(code)
    while (inner := PAREN_GROUP_PATTERN.sub(blank_keeping_lines, outside)) != outside:
        outside = inner
    outside = TRAILING_RETURN_PATTERN.sub(blank_keeping_lines, outside)
    for lineno, line in enumerate(outside.splitlines(), 1):
        if FLOATING_TYPE_PATTERN.search(line):
            found.append((lineno, "holds a floating-point value"))
    return found


def check_a025(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(repo_root, "include/lyra/hir"):
        for lineno, reason in a025_violations(path.read_text()):
            errors.append(
                f"  {rel}:{lineno}: A025 {reason}; the lowerings of one unit "
                f"are one body where their HIR compares equal, so the "
                f"comparison has to be derived and exact -- default it, "
                f"and hold a real value as its bits"
            )
    return errors


# Rule A026
# What the front end keeps of a fold it made on its own: a conditional
# operator's known side and the flags it is chosen by, and a sequence's finding
# that it never matches. A member read and a call are both matched, and a
# value's own `isTrue()` -- a question about a constant already in hand -- is
# not, since it is called rather than read.
A026_PATTERN = re.compile(
    r"(?:->|\.)\s*(?:knownSide\s*\(|isConst\b(?!\s*\()|isTrue\b(?!\s*\()"
    r"|isAlwaysFalse\b)")


def check_a026(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(
            repo_root,
            "src/lyra/lowering/ast_to_hir",
            "include/lyra/lowering/ast_to_hir"):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A026_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A026 reads a fold the front end made "
                    f"where nothing asked for a constant, which bakes a value "
                    f"a parameter decided into the body; lower the expression"
                )
    return errors


# Rule A027
# An expression's front-end type handed to the interner directly: `*e.type`,
# `*e->type`, however the expression is reached. A HIR type id is a value and is
# never dereferenced, so the pattern matches only the front end's type pointer.
A027_PATTERN = re.compile(r"\bInternType\s*\(\s*\*[\w.\->()\[\]]*(?:\.|->)type\b")

# The definition of the deciding function, and what a unit publishes about its
# ports (see A023's exemption).
A027_EXEMPT = (
    "src/lyra/lowering/ast_to_hir/publish_signature.cpp",
    "src/lyra/lowering/ast_to_hir/type.cpp",
)


def check_a027(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(
            repo_root,
            "src/lyra/lowering/ast_to_hir",
            "include/lyra/lowering/ast_to_hir"):
        if rel in A027_EXEMPT:
            continue
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A027_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A027 interns an expression's front-end "
                    f"type directly, which keeps a range an operation's "
                    f"instances need not share; use InternExpressionType"
                )
    return errors


# Rule A028
SUITE_ROOT = "conformance"
A028_INCLUDE_PATTERN = re.compile(r'#\s*include\s*"(?:lyra/|tests/)')
# A label of the main repository outside the suite.
A028_LABEL_PATTERN = re.compile(r'"(//(?!conformance[/:"])[^"]*)"')
# A load names the macros a build file is written with and a visibility names
# who may use a target; neither is something the runner is built from.
A028_NOT_A_DEPENDENCY_PATTERN = re.compile(r'^\s*(?:load\(|visibility\s*=)')


def a028_label_violations(text: str) -> list[tuple[int, str]]:
    found = []
    for lineno, line in enumerate(text.splitlines(), 1):
        if A028_NOT_A_DEPENDENCY_PATTERN.match(line):
            continue
        for label in A028_LABEL_PATTERN.findall(line.split("#", 1)[0]):
            found.append((lineno, label))
    return found


def check_a028(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(repo_root, SUITE_ROOT):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A028_INCLUDE_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A028 the conformance suite includes "
                    f"part of Lyra, so a simulator could not be held to the "
                    f"corpus without building it")
    for build in sorted((repo_root / SUITE_ROOT).rglob("BUILD.bazel")):
        rel = build.relative_to(repo_root)
        for lineno, label in a028_label_violations(build.read_text()):
            errors.append(
                f"  {rel}:{lineno}: A028 the conformance suite depends on "
                f"{label}, which is part of Lyra")
    return errors


# Rule A029
A029_TEXT_FIELD_PATTERN = re.compile(
    r"^\s+(?:std::optional<|std::vector<)?"
    r"(?:std::string|std::string_view|support::QualifiedName|support::DefPath)"
    r">?\s+(\w+)\s*(?:=[^;]*)?;")
A029_STRUCT_PATTERN = re.compile(r"^\s*(?:struct|class)\s+(\w+)\b[^;]*$")
SPELLING = "spelling"
# What still finds a declaration by the field's text below AST-to-HIR.
FOUND_IN_TYPES = "found by name: a type declaration's definition"
FOUND_IN_SCOPES = "found by name: the class of a scope, by its path"
FOUND_IN_UNITS = "found by name: a unit, a lowering or a body"
FOUND_AT_RUN_TIME = "found by name: the run time finds it by this text"
HIR_TEXT_FIELDS = {
    ("array_iterator_method.hpp", "WithClause", "element_name"): SPELLING,
    ("class_declaration.hpp", "DeclaredProperty", "name"): SPELLING,
    ("class_declaration.hpp", "DeclaredStatic", "name"): SPELLING,
    ("class_declaration.hpp", "ClassDeclaration", "class_path"): SPELLING,
    ("class_declaration.hpp", "ClassDeclaration", "instance_scope"):
        FOUND_IN_SCOPES,
    ("class_ref.hpp", "ClassKey", "unit_name"): SPELLING,
    ("class_ref.hpp", "ClassKey", "class_path"): SPELLING,
    ("clocking_block.hpp", "Clockvar", "name"): SPELLING,
    ("clocking_block.hpp", "ClockingBlockDecl", "name"): SPELLING,
    ("compilation_unit.hpp", "CompilationUnit", "name"): FOUND_IN_UNITS,
    ("compilation_unit.hpp", "CompilationUnit", "body_name"): FOUND_IN_UNITS,
    ("compilation_unit.hpp", "CompilationUnit", "source_name"): SPELLING,
    ("compilation_unit.hpp", "CompilationUnit", "declared_in"):
        FOUND_AT_RUN_TIME,
    ("covergroup.hpp", "BinConstruct", "name"): SPELLING,
    ("covergroup.hpp", "Coverpoint", "name"): SPELLING,
    ("covergroup.hpp", "CrossBin", "name"): SPELLING,
    ("covergroup.hpp", "Cross", "name"): SPELLING,
    ("covergroup_ref.hpp", "CovergroupKey", "unit_name"): SPELLING,
    ("covergroup_ref.hpp", "CovergroupKey", "path"): SPELLING,
    ("described_data_object.hpp", "DescribedTypeParameter", "name"): SPELLING,
    ("described_data_object.hpp", "DescribedDefParam", "target"):
        FOUND_AT_RUN_TIME,
    ("described_data_object.hpp", "DescribedParamAssign", "parameter"):
        FOUND_AT_RUN_TIME,
    ("expr.hpp", "ConstraintBlockMode", "name"): FOUND_AT_RUN_TIME,
    ("expr.hpp", "StaticConstraintBlockMode", "block"): FOUND_AT_RUN_TIME,
    ("fixed_name.hpp", "NameBelowInstance", "text"): SPELLING,
    ("fixed_name.hpp", "NameBelowSpecialization", "text"): SPELLING,
    ("fixed_name.hpp", "WholeName", "text"): SPELLING,
    ("foreign_export.hpp", "ForeignExportDecl", "foreign_name"): SPELLING,
    ("foreign_import.hpp", "ForeignImportDecl", "name"): SPELLING,
    ("foreign_import.hpp", "ForeignImportDecl", "foreign_name"): SPELLING,
    ("gate_instance.hpp", "GateInstance", "name"): SPELLING,
    ("keyed_registry.hpp", "KeyedRegistry", "unit_name_"): FOUND_IN_UNITS,
    ("lowering.hpp", "Lowering", "name"): FOUND_IN_UNITS,
    ("lowering_ref.hpp", "LoweringRef", "unit"): FOUND_IN_UNITS,
    ("lowering_ref.hpp", "LoweringRef", "lowering"): FOUND_IN_UNITS,
    ("namespace.hpp", "NamespaceKey", "unit_name"): SPELLING,
    ("namespace.hpp", "NamespaceVariable", "name"): SPELLING,
    ("namespace_values.hpp", "PublishedParameter", "name"): SPELLING,
    ("namespace_values.hpp", "PublishedParameter", "holder"): SPELLING,
    ("pattern.hpp", "VariablePattern", "name"): SPELLING,
    ("primary.hpp", "StringLiteral", "value"): SPELLING,
    ("procedural_scope.hpp", "ControlledAssertionDecl", "name"): SPELLING,
    ("procedural_scope.hpp", "ProceduralScopeDecl", "source_name"): SPELLING,
    ("procedural_var.hpp", "ProceduralVarDecl", "name"): SPELLING,
    ("published_clocking.hpp", "PublishedClockingBlock", "name"): SPELLING,
    ("published_covergroup.hpp", "PublishedCovergroupFormal", "name"):
        SPELLING,
    ("published_covergroup.hpp", "PublishedCovergroup", "path"):
        FOUND_IN_SCOPES,
    ("published_covergroup.hpp", "PublishedCovergroup", "instance_scope"):
        FOUND_IN_SCOPES,
    ("published_member.hpp", "PublishedMember", "name"): SPELLING,
    ("published_member.hpp", "PublishedMember", "holder"): SPELLING,
    ("published_modport.hpp", "PublishedModportPort", "name"): SPELLING,
    ("published_modport.hpp", "PublishedModport", "name"): SPELLING,
    ("published_scope.hpp", "PublishedLoop", "name"): SPELLING,
    ("published_scope.hpp", "PublishedDisableTarget", "path"): SPELLING,
    ("published_scope.hpp", "ScopeClassSignature", "class_path"):
        FOUND_IN_SCOPES,
    ("scope_class.hpp", "ScopeClassKey", "unit_name"): SPELLING,
    ("scope_class.hpp", "ScopeClassKey", "class_path"): SPELLING,
    ("signature_reads.hpp", "UnitSignatureRead", "unit_name"): SPELLING,
    ("signature_reads.hpp", "ValuesRead", "lowering"): SPELLING,
    ("specialization_name.hpp", "OneSpecialization", "name"): SPELLING,
    ("stated_run_time_class.hpp", "StatedMethod", "name"): SPELLING,
    ("stated_run_time_class.hpp", "StatedStaticOfClass", "name"): SPELLING,
    ("stated_run_time_class.hpp", "StatedRunTimeClass", "name"): SPELLING,
    ("structural_data_object.hpp", "StructuralDataObjectDecl", "name"):
        SPELLING,
    ("structural_scope.hpp", "GenerateBlockName", "name"): SPELLING,
    ("structural_scope.hpp", "InstanceMemberDecl", "instance_name"): SPELLING,
    ("structural_scope.hpp", "InterfacePortDecl", "name"): SPELLING,
    ("structural_scope.hpp", "StructuralScope", "declared_classes"): SPELLING,
    ("subroutine.hpp", "SubroutineDecl", "name"): FOUND_AT_RUN_TIME,
    ("subroutine_prototype.hpp", "SubroutinePrototype", "name"): SPELLING,
    ("timing.hpp", "UnreportableAccesses", "why"): SPELLING,
    ("type.hpp", "TypeDeclarationRef", "unit_name"): FOUND_IN_TYPES,
    ("type.hpp", "TypeDeclarationRef", "path"): FOUND_IN_TYPES,
    ("type.hpp", "PackedAggregateField", "name"): SPELLING,
    ("type_definition.hpp", "EnumMember", "name"): SPELLING,
    ("type_definition.hpp", "UnpackedAggregateField", "name"): SPELLING,
    ("typespec.hpp", "ClassTypespec", "name"): SPELLING,
    ("typespec.hpp", "TypedName", "name"): SPELLING,
    ("typespec.hpp", "TypedefTypespec", "name"): SPELLING,
    ("unit_definition.hpp", "UnitDefinition", "name"): SPELLING,
    ("unit_definition.hpp", "UnitDefinition", "library"): SPELLING,
    ("unit_definition.hpp", "UnitDefinition", "cell"): SPELLING,
    ("unit_signature.hpp", "PortDecl", "name"): SPELLING,
    ("unit_signature.hpp", "UnitSignature", "unit_name"): SPELLING,
    ("unit_signatures.hpp", "UnitSignatures", "name"): SPELLING,
    ("unit_signatures.hpp", "UnitSignatures", "names"): SPELLING,
    ("unit_signatures.hpp", "SignatureReader", "reading_unit_"): SPELLING,
    ("value_ref.hpp", "ProgramRunTimeClass", "specialization"):
        FOUND_IN_UNITS,
    ("value_ref.hpp", "ProgramRunTimeClass", "class_path"): SPELLING,
    ("value_ref.hpp", "RunTimeClassPattern", "specialization"):
        FOUND_IN_UNITS,
    ("value_ref.hpp", "RunTimeClassPattern", "class_path"): SPELLING,
}


def a029_fields(text: str) -> list[tuple[int, str, str]]:
    found = []
    owner = "?"
    for lineno, line in enumerate(text.splitlines(), 1):
        declared = A029_STRUCT_PATTERN.match(line)
        if declared:
            owner = declared.group(1)
        field = A029_TEXT_FIELD_PATTERN.match(line)
        if field:
            found.append((lineno, owner, field.group(1)))
    return found


def check_a029(repo_root: Path) -> list[str]:
    errors = []
    seen = set()
    for path in sorted((repo_root / "include/lyra/hir").glob("*.hpp")):
        rel = path.relative_to(repo_root)
        for lineno, owner, field in a029_fields(path.read_text()):
            key = (path.name, owner, field)
            seen.add(key)
            if key not in HIR_TEXT_FIELDS:
                errors.append(
                    f"  {rel}:{lineno}: A029 {owner}::{field} is text HIR "
                    f"carries and is not classed: say it is spelling, or "
                    f"which reader still finds a declaration by it")
    for key in sorted(set(HIR_TEXT_FIELDS) - seen):
        errors.append(
            f"  include/lyra/hir/{key[0]}: A029 {key[1]}::{key[2]} is classed "
            f"and no longer declared; drop it from HIR_TEXT_FIELDS")
    return errors


# Rule A030
A030_LOOKUP_PATTERN = re.compile(
    r"\b(Find(?:Method|Property|Static|Callable|Member|ViewName|"
    r"DisableTarget|ClockingBlock|Parameter|Variable|Subroutine|Class|"
    r"Covergroup|ScopeClass|Extern)|IdOf)\s*\(")
A030_SCOPE = (
    "src/lyra/lowering/hir_to_mir", "include/lyra/lowering/hir_to_mir",
    "src/lyra/mir", "include/lyra/mir", "src/lyra/mir_transform",
    "src/lyra/lowering/mir_to_lir", "include/lyra/lowering/mir_to_lir",
    "src/lyra/lir", "include/lyra/lir", "src/lyra/backend",
    "include/lyra/backend")
# HIR-to-MIR's own helpers that find a declaration by the text of its key or
# its path; their names mean something else below MIR, so they are looked for
# in HIR-to-MIR alone.
A030_HIR_TO_MIR_LOOKUP_PATTERN = re.compile(
    r"\b(DefinitionOf|PublishedClassOf|InstanceClassesOf|"
    r"InstanceCovergroupsOf)\s*\(")
A030_HIR_TO_MIR_SCOPE = (
    "src/lyra/lowering/hir_to_mir", "include/lyra/lowering/hir_to_mir")
HIR_TO_MIR = "src/lyra/lowering/hir_to_mir/"
HIR_TO_MIR_HEADER = "include/lyra/lowering/hir_to_mir/"
HIR_LOOKUPS_BELOW = {
    (HIR_TO_MIR + "class_definition.cpp", "DefinitionOf"): FOUND_IN_TYPES,
    (HIR_TO_MIR + "constraint/named_variables.cpp", "DefinitionOf"):
        FOUND_IN_TYPES,
    (HIR_TO_MIR + "constraint/random_variables.cpp", "DefinitionOf"):
        FOUND_IN_TYPES,
    (HIR_TO_MIR + "covergroup_lowerer.cpp", "DefinitionOf"): FOUND_IN_TYPES,
    (HIR_TO_MIR + "declared_initial_value.cpp", "DefinitionOf"):
        FOUND_IN_TYPES,
    (HIR_TO_MIR + "expression/selects.cpp", "DefinitionOf"): FOUND_IN_TYPES,
    (HIR_TO_MIR + "pattern.cpp", "DefinitionOf"): FOUND_IN_TYPES,
    (HIR_TO_MIR + "pattern_rendering.cpp", "DefinitionOf"): FOUND_IN_TYPES,
    (HIR_TO_MIR + "translate_type.cpp", "DefinitionOf"): FOUND_IN_TYPES,
    (HIR_TO_MIR + "covergroup_lowerer.cpp", "PublishedClassOf"):
        FOUND_IN_SCOPES,
    (HIR_TO_MIR + "unit_lowerer.cpp", "PublishedClassOf"): FOUND_IN_SCOPES,
    (HIR_TO_MIR + "unit_lowerer.cpp", "InstanceClassesOf"): FOUND_IN_SCOPES,
    (HIR_TO_MIR + "unit_lowerer.cpp", "InstanceCovergroupsOf"):
        FOUND_IN_SCOPES,
    (HIR_TO_MIR_HEADER + "unit_lowerer.hpp", "PublishedClassOf"):
        FOUND_IN_SCOPES,
    (HIR_TO_MIR_HEADER + "unit_lowerer.hpp", "InstanceClassesOf"):
        FOUND_IN_SCOPES,
    (HIR_TO_MIR_HEADER + "unit_lowerer.hpp", "InstanceCovergroupsOf"):
        FOUND_IN_SCOPES,
}


def check_a030(repo_root: Path) -> list[str]:
    errors = []
    seen = set()
    scans = [(root, A030_LOOKUP_PATTERN) for root in A030_SCOPE]
    scans += [(root, A030_HIR_TO_MIR_LOOKUP_PATTERN)
              for root in A030_HIR_TO_MIR_SCOPE]
    for root, pattern in scans:
        for path, rel in iter_files(repo_root, root):
            for lineno, line in enumerate(path.read_text().splitlines(), 1):
                for lookup in pattern.findall(strip_comment(line)):
                    key = (str(rel), lookup)
                    seen.add(key)
                    if key not in HIR_LOOKUPS_BELOW:
                        errors.append(
                            f"  {rel}:{lineno}: A030 {lookup} finds a "
                            f"declaration by name below AST-to-HIR; name it "
                            f"by the id AST-to-HIR gave it")
    for key in sorted(set(HIR_LOOKUPS_BELOW) - seen):
        errors.append(
            f"  {key[0]}: A030 {key[1]} is listed and no longer called there; "
            f"drop it from HIR_LOOKUPS_BELOW")
    return errors


# Rule A031
A031_ROOTS = (
    "src/lyra/backend", "include/lyra/backend",
    "src/lyra/lowering/mir_to_lir", "include/lyra/lowering/mir_to_lir")
A031_PATTERN = re.compile(r"\bTypeInterfaceOf\s*\(")
A031_BACKEND_ROOTS = ("src/lyra/backend", "include/lyra/backend")
A031_DECLARATION_PATTERN = re.compile(r"\bOperationDeclarationOf\s*\(")


def check_a031(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(repo_root, *A031_ROOTS):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A031_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A031 a backend or the lowering to LIR "
                    f"asks for a type's whole interface, and so chooses which "
                    f"of its operations exist; read the implementation MIR "
                    f"states instead")
    for path, rel in iter_files(repo_root, *A031_BACKEND_ROOTS):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A031_DECLARATION_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A031 a backend asks an operation's "
                    f"declaration, which it is handed with the operation's "
                    f"body")
    return errors


# Rule A032
A032_ROOTS = (
    "src/lyra/runtime", "include/lyra/runtime", "src/lyra/value",
    "include/lyra/value")
# A choice made by a value type's kind: a case on it or a comparison with it.
A032_CHOICE_PATTERN = re.compile(
    r"\bcase\s+(?:value::)?ValueTypeKind::|[=!]=\s*(?:value::)?"
    r"ValueTypeKind::|\bValueTypeKind::\w+\s*[=!]=")
# An ask: of a composed kind's own description, of a question a type's kind
# answers -- called, or named as a concept that calls it -- and of the kind a
# facility declares for those questions to answer. The declarations of the
# accessors and the questions are none of these.
A032_ASK_PATTERN = re.compile(
    r"(?:\.|->)\s*(AsFixedArray|AsDynamicArray|AsQueue|AsAssociativeArray)"
    r"\s*\("
    r"|(?<!auto )\b(ChangesSizeAtRunTime|NamedByIndex|AppendsPastItsLast)"
    r"\s*\("
    r"|\b(ResizableArray|ChangesSizeByKind|AppendsPastItsLastByKind|"
    r"NamedByIndexByKind)\s*<"
    r"|\b(kKind)\b")
RESIZED_BY_KIND = (
    "chooses which record holds a random array's resize by its kind, where "
    "the resize trait's item answers it for the type")
WRITTEN_BY_KIND = (
    "chooses by an array's kind what a write through an index reports and "
    "keeps -- the step's path, whether it is exact, whether it may reshape, "
    "whether the whole is kept first, the run kept before a run write -- "
    "which no item of a trait the type implements answers yet")
KEPT_BY_KIND = (
    "keeps the run of a fixed-size array's elements a write changes by the "
    "array's kind, where a body MIR states for the type keeps them")
KIND_QUESTIONS = (
    "defines or declares what the kind questions are asked of -- whether an "
    "array's size changes, whether an index names an entry, whether a write "
    "past the last appends -- which the holders' writes and the run keep ask "
    "and which go with them")
LIBRARY_TYPE_READS = {
    ("include/lyra/value/value_type_kind.hpp", "ValueTypeKind"):
        KIND_QUESTIONS,
    ("include/lyra/value/container_core.hpp", "kKind"): KIND_QUESTIONS,
    ("include/lyra/value/unpacked_array.hpp", "kKind"): KIND_QUESTIONS,
    ("include/lyra/runtime/var.hpp", "kKind"): WRITTEN_BY_KIND,
    ("include/lyra/runtime/var.hpp", "AppendsPastItsLast"): WRITTEN_BY_KIND,
    ("include/lyra/runtime/var.hpp", "AppendsPastItsLastByKind"):
        WRITTEN_BY_KIND,
    ("include/lyra/runtime/var.hpp", "ChangesSizeAtRunTime"): WRITTEN_BY_KIND,
    ("include/lyra/runtime/var.hpp", "ChangesSizeByKind"): WRITTEN_BY_KIND,
    ("include/lyra/runtime/var.hpp", "NamedByIndex"): WRITTEN_BY_KIND,
    ("include/lyra/runtime/var.hpp", "NamedByIndexByKind"): WRITTEN_BY_KIND,
    ("include/lyra/runtime/var.hpp", "ResizableArray"): WRITTEN_BY_KIND,
    ("src/lyra/runtime/randomize.cpp", "AsDynamicArray"): RESIZED_BY_KIND,
    ("src/lyra/runtime/randomize.cpp", "AsQueue"): RESIZED_BY_KIND,
    ("src/lyra/runtime/randomize.cpp", "ValueTypeKind"): RESIZED_BY_KIND,
    ("src/lyra/runtime/runtime_abi.cpp", "AsFixedArray"): KEPT_BY_KIND,
    ("src/lyra/runtime/runtime_abi.cpp", "ChangesSizeAtRunTime"):
        KEPT_BY_KIND,
}


def a032_reads(line: str) -> list[str]:
    """What a line reads of a composed type: `ValueTypeKind` for a choice by
    its kind, or the accessor, question or description it asks."""
    reads = ["ValueTypeKind" for _ in A032_CHOICE_PATTERN.finditer(line)]
    for m in A032_ASK_PATTERN.finditer(line):
        reads.append(next(group for group in m.groups() if group))
    return reads


def check_a032(repo_root: Path) -> list[str]:
    errors = []
    seen = set()
    for path, rel in iter_files(repo_root, *A032_ROOTS):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            for read in a032_reads(strip_comment(line)):
                key = (str(rel), read)
                seen.add(key)
                if key not in LIBRARY_TYPE_READS:
                    errors.append(
                        f"  {rel}:{lineno}: A032 {read} -- the library chooses "
                        f"by a composed type's kind or reads what it is "
                        f"composed of; state the work as a body MIR builds for "
                        f"the type, or call an item of a trait it implements")
    for key in sorted(set(LIBRARY_TYPE_READS) - seen):
        errors.append(
            f"  {key[0]}: A032 {key[1]} is listed and no longer read there; "
            f"drop it from LIBRARY_TYPE_READS")
    return errors


# Rule A033
A033_HOME = "src/lyra/lowering/ast_to_hir/accesses.cpp"
A033_RECORD_HOME = "src/lyra/lowering/hir_to_mir/access_summary.cpp"
# A text is never a build, so what a line quotes is left out of the match.
A033_STRING = re.compile(r'"(?:[^"\\]|\\.)*"')
# What adds to a field: assigning it or an element of it, or a container's own
# adds.
A033_ADD = (
    r"\s*(=[^=]|\[[^\]]*\]\s*=[^=]|\.(push_back|emplace_back|emplace|insert"
    r"|assign"
    r"|append_range|insert_range|clear|resize|swap)\b)")
# `declared_statics` is the summary's own word. What a body reads, writes and
# calls are words other records use too, so those are matched where a summary
# holds them, which is named for it.
A033_FIELD = r"(\.|->)declared_statics|\bsummary(\.|->)(reads|writes|calls)\b"
A033_PATTERN = re.compile(
    r"(?<!->\s)(?<!->)(?<!::)(?<!struct\s)(?<!class\s)"
    r"\b(hir::)?AccessSummary(\s+\w+)?\s*(=\s*)?\{"
    r"|(" + A033_FIELD + r")" + A033_ADD +
    r"|\bback_inserter\(\s*[\w.>*-]*?"
    r"(declared_statics|\bsummary(\.|->)(reads|writes|calls))\b")


def check_a033(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_lyra_files(repo_root):
        if str(rel) in (A033_HOME, A033_RECORD_HOME):
            continue
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A033_PATTERN.search(A033_STRING.sub('""', strip_comment(line))):
                errors.append(
                    f"  {rel}:{lineno}: A033 puts a summary of what a body "
                    f"accesses together outside {A033_HOME} and "
                    f"{A033_RECORD_HOME}; state what the body's code reads, "
                    f"writes, declares and calls there, so the summary is built "
                    f"whole")
    return errors


# Rule A034
A034_MACRO = "tools/bazel/compiles_at_once.bzl"
# A width spelled as a number: an argument of its own after `-j`, `--jobs` or
# `--workers`, or the same inside one string of a command line.
A034_WIDTH_PATTERN = re.compile(
    r'"(?:-j|--jobs|--workers)"\s*,\s*"(\d+)"'
    r"|(?<![\w-])(?:-j|--jobs|--workers)(?:\s*|=)(\d+)")
A034_RESERVATION_PATTERN = re.compile(r'"cpu:|LYRA_COMPILES_AT_ONCE')


def a034_widths(text: str, comment: str = "//") -> list[tuple[int, str]]:
    """Each width `text` spells as a number other than one, by line, outside
    what `comment` begins."""
    stripped = "\n".join(
        line.split(comment, 1)[0] for line in text.splitlines())
    found = []
    for match in A034_WIDTH_PATTERN.finditer(stripped):
        width = match.group(1) or match.group(2)
        if width != "1":
            found.append((stripped.count("\n", 0, match.start()) + 1, width))
    return found


def a034_build_files(repo_root: Path):
    """Each build file the repository holds, tracked or about to be.

    Asked of git, since a checkout also holds trees the build never reads -- a
    worktree an agent works in, a fetched dependency -- whose build files are
    not this repository's.
    """
    listed = subprocess.run(
        ["git", "ls-files", "--cached", "--others", "--exclude-standard"],
        capture_output=True, text=True, check=True, cwd=repo_root)
    for rel in listed.stdout.splitlines():
        name = rel.rsplit("/", 1)[-1]
        if name in ("BUILD.bazel", "BUILD") or name.endswith(".bzl"):
            path = repo_root / rel
            if path.exists():
                yield path, rel


def check_a034(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(repo_root, "tests"):
        for lineno, width in a034_widths(path.read_text()):
            errors.append(
                f"  {rel}:{lineno}: A034 a test hands a build the width "
                f"{width} of its own; hand it CompilesAtOnce(), which its "
                f"target reserves cores for, and declare the target a "
                f"parallel_cc_test")
    for path, rel in a034_build_files(repo_root):
        if rel == A034_MACRO:
            continue
        text = path.read_text()
        for lineno, width in a034_widths(text, comment="#"):
            errors.append(
                f"  {rel}:{lineno}: A034 a target hands its test the width "
                f"{width}; declare it a parallel_cc_test, whose test reads "
                f"the count as CompilesAtOnce()")
        for lineno, line in enumerate(text.splitlines(), 1):
            if A034_RESERVATION_PATTERN.search(line.split("#", 1)[0]):
                errors.append(
                    f"  {rel}:{lineno}: A034 reserves cores or states a count "
                    f"of compiles outside {A034_MACRO}; declare the target a "
                    f"parallel_cc_test, so the two are one number")
    return errors


# Rule A035
A035_HOME = "include/lyra/lowering/ast_to_hir/scope_members.hpp"
A035_ROOTS = ("src/lyra/lowering/ast_to_hir", "include/lyra/lowering/ast_to_hir")
A035_PATTERN = re.compile(
    r"(?:\.|->)\s*(?:members\s*\(|(?:template\s+)?membersOfType\s*<"
    r"|getFirstMember\s*\(|getNextSibling\s*\(|nextInScope\b)")


def check_a035(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(repo_root, *A035_ROOTS):
        if str(rel) == A035_HOME:
            continue
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A035_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A035 reads a scope's members around "
                    f"the counted entry; read them with MembersOf or "
                    f"MembersOfType, so a growth test sees the read")
    return errors


# Rule A036
A036_ROOTS = ("src/lyra/lowering", "include/lyra/lowering")
A036_PATTERN = re.compile(
    r"#include\s*<slang/(?:syntax/|parsing/Token)"
    r"|(?:\.|->)\s*(?:syntax\b|getSyntax\s*\()"
    r"|\bsyntax::|\bslang::syntax\b|\bTokenKind\b")


def check_a036(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(repo_root, *A036_ROOTS):
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A036_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A036 reads the text the front end's "
                    f"tree was built from; read what the bound node states, "
                    f"and where it states nothing, the front end is where "
                    f"that fact is added")
    return errors


# Rule A037
A037_HOME = "include/lyra/backend/cpp/formatting.hpp"
A037_ROOTS = ("src/lyra/backend/cpp", "include/lyra/backend/cpp")
A037_PATTERN = re.compile(
    r'(?:R"[^(\s"]*\(|")(?:\\[nt]|[\s;{}()])*'
    r'(?:(?:static|extern|inline|constexpr|thread_local)\s'
    r'|\[\[gnu::weak\]\]|asm\()')


def check_a037(repo_root: Path) -> list[str]:
    errors = []
    for path, rel in iter_files(repo_root, *A037_ROOTS):
        if rel == A037_HOME:
            continue
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            if A037_PATTERN.search(strip_comment(line)):
                errors.append(
                    f"  {rel}:{lineno}: A037 spells a declaration's specifier "
                    f"outside {A037_HOME}; write the declaration through the "
                    f"writer there, which reads it off what the declaration "
                    f"states")
    return errors


# Rule A038
A038_LAYERS = ("hir", "mir", "lir", "source", "support")
A038_PATTERN = re.compile(
    r"\bstruct\s+(\w+Id)\s*\{\s*(?://[^\n]*\n\s*)*std::u?int\d+_t\s+value\b")


def a038_violations(text: str) -> list[tuple[int, str]]:
    return [(text.count("\n", 0, match.start()) + 1, match.group(1))
            for match in A038_PATTERN.finditer(text)]


def check_a038(repo_root: Path) -> list[str]:
    errors = []
    roots = [f"{top}/lyra/{layer}"
             for top in ("src", "include") for layer in A038_LAYERS]
    for path, rel in iter_files(repo_root, *roots):
        for lineno, name in a038_violations(path.read_text()):
            errors.append(
                f"  {rel}:{lineno}: A038 {name} holds one number by hand; "
                f"declare it as a base::Id of a tag of its own, and state "
                f"kStableWithinBody on the tag where its number holds still "
                f"within a body")
    return errors


# Rule A039
A039_SKIPPED = tuple(
    f"{top}/lyra/{layer}/"
    for top in ("src", "include") for layer in ("runtime", "value", "observed"))
# A read of the world outside: a stream or a buffer opened on a file, a
# question of the file system, the environment, the terminal, where the
# program's own files lie, and the driver's readers built on those. The
# recorder's own reader is reached by its namespace, and a reader's
# declaration is none of these.
A039_READ = re.compile(
    r"\bstd::(ifstream|fstream)\b"
    r"|\b(?:std::filesystem|fs)::(exists|is_regular_file|is_directory|status"
    r"|file_size|last_write_time|canonical|weakly_canonical|equivalent"
    r"|directory_iterator|recursive_directory_iterator|read_symlink"
    r"|current_path)\b"
    r"|\bMemoryBuffer::(getFile\w*)\b"
    r"|(?<![.>])\b(fopen|getenv|secure_getenv|isatty|opendir|getpwuid_r)"
    r"\s*\("
    r"|\b(environ)\b"
    r"|\bRunfiles::(Create)\b|\b(Rlocation)\s*\("
    r"|(?<![.>])(?<!observed::)(?<!auto )\b(ReadFile|CopyFile)\s*\(")
THE_STORE = (
    "the store of kept results, and where it lies: what a build keeps is "
    "never what keeping it depends on")
WRITTEN_BY_THE_BUILD = (
    "reads back what this build wrote -- an action's output, its scratch, the "
    "file it was asked to write -- which is no input of anything kept")
COMPARED_WITH_AN_OUTPUT = (
    "asks in every build whether an output is one of the inputs, which "
    "decides whether the build goes on and nothing it keeps")
NAMED_BY_ITS_ACTION = (
    "reads an input of the action that names it by that input's bytes or "
    "path, so another answer is another action")
NAMES_THE_BUILD = (
    "reads what the name every build is first kept under holds -- this "
    "compiler, the working directory, whether messages are in color")
ASKED_BY_EVERY_BUILD = (
    "asks what only the link or the written project reads -- where the "
    "runtime lies, what kind of file a handed-over object is, whether the "
    "loader would find another file for a library -- again in every build, "
    "taken or not, and the link names each such file by its bytes")
COPIED_INTO_A_PROJECT = (
    "copies what a written project holds -- the runtime, foreign code -- "
    "into it; a written project is no kept result")
NOT_AN_INPUT = (
    "reads what no build makes anything of -- how its own process is "
    "doing, how progress is shown, what a run of the program is handed")
NAMED_WITH_THE_HOST_TOOL = (
    "hands a host tool the whole environment Lyra runs in, of which every "
    "action running one names the variables that change what it makes")
READS_AROUND_THE_RECORDER = {
    ("include/lyra/driver/action_cache.hpp", "ReadFile"): THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "directory_iterator"): THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "file_size"): THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "getFile"): THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "getenv"): THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "getpwuid_r"): THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "is_regular_file"): THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "last_write_time"): THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "recursive_directory_iterator"):
        THE_STORE,
    ("src/lyra/driver/action_cache.cpp", "status"): THE_STORE,
    ("src/lyra/driver/file_output.cpp", "ifstream"): WRITTEN_BY_THE_BUILD,
    ("src/lyra/driver/file_output.cpp", "ReadFile"): WRITTEN_BY_THE_BUILD,
    ("src/lyra/driver/pch.cpp", "ifstream"): WRITTEN_BY_THE_BUILD,
    ("src/lyra/driver/claimed_file.cpp", "is_directory"): WRITTEN_BY_THE_BUILD,
    ("src/lyra/driver/scratch_directory.cpp", "directory_iterator"):
        WRITTEN_BY_THE_BUILD,
    ("src/lyra/driver/scratch_directory.cpp", "opendir"): WRITTEN_BY_THE_BUILD,
    ("src/lyra/program/program_sink.cpp", "file_size"): WRITTEN_BY_THE_BUILD,
    ("src/lyra/driver/cpp_build.cpp", "ReadFile"): WRITTEN_BY_THE_BUILD,
    ("src/lyra/driver/cpp_build.cpp", "ifstream"): (
        "reads back a probe this build wrote, and the runtime's lists of its "
        "own sources, which become the flags of the action compiling the "
        "runtime, whose key holds the digest of the whole tree"),
    ("src/lyra/driver/pch.cpp", "canonical"): NAMED_BY_ITS_ACTION,
    ("src/lyra/backend/llvm/link_time_optimization.cpp", "getFile"):
        NAMED_BY_ITS_ACTION,
    ("src/lyra/backend/llvm/link_time_optimization.cpp", "ReadFile"):
        NAMED_BY_ITS_ACTION,
    ("src/lyra/cli/commands.cpp", "read_symlink"): NAMES_THE_BUILD,
    ("src/lyra/cli/commands.cpp", "current_path"): NAMES_THE_BUILD,
    ("src/lyra/cli/command_line.cpp", "current_path"): NAMES_THE_BUILD,
    ("src/lyra/cli/command_line.cpp", "getenv"): (
        "reads whether messages are in color, which the name every build is "
        "first kept under holds, and whether progress is redrawn, which "
        "nothing kept depends on"),
    ("src/lyra/cli/command_line.cpp", "isatty"): (
        "reads whether messages are in color, which the name every build is "
        "first kept under holds, and whether progress is redrawn, which "
        "nothing kept depends on"),
    ("src/lyra/driver/dpi_boundary.cpp", "getFile"): ASKED_BY_EVERY_BUILD,
    ("src/lyra/driver/dpi_boundary.cpp", "is_regular_file"):
        ASKED_BY_EVERY_BUILD,
    ("src/lyra/driver/dpi_boundary.cpp", "equivalent"): ASKED_BY_EVERY_BUILD,
    ("src/lyra/driver/dpi_boundary.cpp", "exists"): ASKED_BY_EVERY_BUILD,
    ("src/lyra/driver/runtime_export.cpp", "Create"): ASKED_BY_EVERY_BUILD,
    ("src/lyra/driver/runtime_export.cpp", "Rlocation"): ASKED_BY_EVERY_BUILD,
    ("src/lyra/driver/runtime_export.cpp", "exists"): ASKED_BY_EVERY_BUILD,
    ("src/lyra/driver/dpi_boundary.cpp", "CopyFile"): COPIED_INTO_A_PROJECT,
    ("src/lyra/driver/cpp_build.cpp", "CopyFile"): COPIED_INTO_A_PROJECT,
    ("src/lyra/driver/runtime_export.cpp", "CopyFile"): COPIED_INTO_A_PROJECT,
    ("src/lyra/driver/runtime_export.cpp", "recursive_directory_iterator"):
        COPIED_INTO_A_PROJECT,
    ("src/lyra/base/peak_memory.cpp", "ifstream"): NOT_AN_INPUT,
    ("src/lyra/cli/commands.cpp", "getenv"): NOT_AN_INPUT,
    ("src/lyra/cli/commands.cpp", "equivalent"): COMPARED_WITH_AN_OUTPUT,
    ("src/lyra/driver/subprocess.cpp", "environ"): NAMED_WITH_THE_HOST_TOOL,
}


def a039_reads(line: str) -> list[str]:
    """What a line reads of the world outside, by the name of what it calls."""
    return [next(group for group in m.groups() if group)
            for m in A039_READ.finditer(line)]


def check_a039(repo_root: Path) -> list[str]:
    errors = []
    seen = set()
    for path, rel in iter_lyra_files(repo_root):
        if rel.startswith(A039_SKIPPED):
            continue
        for lineno, line in enumerate(path.read_text().splitlines(), 1):
            for read in a039_reads(strip_comment(line)):
                key = (rel, read)
                seen.add(key)
                if key not in READS_AROUND_THE_RECORDER:
                    errors.append(
                        f"  {rel}:{lineno}: A039 {read} -- reads the world "
                        f"outside around the recorder, so no kept build's name "
                        f"holds the answer; ask it through lyra/observed, or "
                        f"list it in READS_AROUND_THE_RECORDER with why "
                        f"nothing kept depends on it")
    for key in sorted(set(READS_AROUND_THE_RECORDER) - seen):
        errors.append(
            f"  {key[0]}: A039 {key[1]} is listed and no longer read there; "
            f"drop it from READS_AROUND_THE_RECORDER")
    return errors


# Self-tests
def run_self_tests() -> bool:
    def expect(cond, msg):
        if not cond:
            print(f"SELF-TEST FAILED: {msg}")
            return False
        return True

    ok = True
    # A001
    ok &= expect(HIR_FORBIDDEN_TERM_PATTERN.search("class Runtime {"),
                 "A001 Runtime")
    ok &= expect(HIR_FORBIDDEN_TERM_PATTERN.search("Engine{}"), "A001 Engine")
    ok &= expect(not HIR_FORBIDDEN_TERM_PATTERN.search("class Slot {};"),
                 "A001 false-pos")

    # A002 / A003
    ok &= expect(
        HIR_FORBIDDEN_INCLUDE_PATTERN.search('#include "lyra/mir/x.hpp"'),
        "A002")
    ok &= expect(
        IR_FORBIDDEN_INCLUDE_PATTERN.search('#include "lyra/driver/x.hpp"'),
        "A003 driver")
    ok &= expect(
        IR_FORBIDDEN_INCLUDE_PATTERN.search('#include "lyra/backend/x.hpp"'),
        "A003 backend")
    ok &= expect(
        not IR_FORBIDDEN_INCLUDE_PATTERN.search(
            '#include "lyra/support/x.hpp"'),
        "A003 false-pos")

    # A004
    ok &= expect(
        RAW_EXPECTED_DIAGNOSTIC_PATTERN.search(
            "auto f() -> std::expected<int, diag::Diagnostic>;"),
        "A004 single-line")
    ok &= expect(
        RAW_EXPECTED_DIAGNOSTIC_PATTERN.search(
            "std::expected<\n  int,\n  diag::Diagnostic\n>"),
        "A004 multi-line")
    ok &= expect(
        not RAW_EXPECTED_DIAGNOSTIC_PATTERN.search("diag::Result<int>"),
        "A004 wrapper alias")
    ok &= expect(
        not RAW_EXPECTED_DIAGNOSTIC_PATTERN.search(
            "std::expected<int, std::string>"),
        "A004 unrelated expected")

    # A005
    ok &= expect(
        STATE_HOLDS_FACTS_PATTERN.search("const UnitLoweringFacts* facts_;"),
        "A005 pointer member")
    ok &= expect(
        STATE_HOLDS_FACTS_PATTERN.search("ProcessLoweringFacts& facts_;"),
        "A005 ref member")
    ok &= expect(not STATE_HOLDS_FACTS_PATTERN.search("std::string name_;"),
                 "A005 false-pos")

    # A006
    ok &= expect(
        SUPPORT_UNSUPPORTED_PATTERN.search("support::Unsupported(\"x\");"),
        "A006 helper")
    ok &= expect(not SUPPORT_UNSUPPORTED_PATTERN.search("diag::Fail(...)"),
                 "A006 false-pos")

    # A007
    ok &= expect(
        RAW_UNEXPECTED_PATTERN.search(
            "return std::unexpected(diag::Diagnostic{...});"),
        "A007 raw construction")
    ok &= expect(
        not RAW_UNEXPECTED_PATTERN.search(
            "return std::unexpected(std::move(r.error()));"),
        "A007 propagation OK")
    ok &= expect(
        not RAW_UNEXPECTED_PATTERN.search(
            "return std::unexpected(std::format(\"...\"));"),
        "A007 string-typed expected OK")

    ok &= expect(
        strip_comment("auto x = 1;  // Runtime here") == "auto x = 1;  ",
        "strip_comment")

    # A008 / A009 / A010 -- regex sanity
    src = (
        "auto LowerExpression(int x) -> diag::Result<hir::ExprId>;\n"
        "auto LowerScopeInto(int x) -> diag::Result<void>;\n"
        "auto AppendExpr(int x) -> hir::ExprId;\n"
        "auto LowerStmtData(int x, const State& s) -> mir::StmtData;\n"
        "auto LowerExprData(int x, MutableState& s)"
        " -> diag::Result<hir::ExprId>;\n"
    )
    matches = {m.group(1): (m.group(2), m.group(3))
               for m in LOWER_FN_PATTERN.finditer(src)}
    ok &= expect("LowerExpression" in matches,
                 "A008 parser saw LowerExpression")
    ok &= expect("LowerScopeInto" in matches,
                 "A009 parser saw LowerScopeInto")
    ok &= expect("AppendExpr" not in matches,
                 "parser only matches Lower*")
    ok &= expect("LowerStmtData" in matches,
                 "A010 parser saw LowerStmtData")

    args, ret = matches["LowerExpression"]
    ok &= expect(RETURN_HAS_ID_RE.search(ret) is not None,
                 "A008 detects Id return")
    ok &= expect(not _has_appender_verb("LowerExpression"),
                 "A008 LowerExpression has no append verb")
    ok &= expect(_has_appender_verb("AppendExpression"),
                 "A008 AppendExpression has append verb")
    ok &= expect(_has_appender_verb("LowerAndAddType"),
                 "A008 LowerAndAddType picked up Add")

    args, ret = matches["LowerScopeInto"]
    ok &= expect(RESULT_VOID_RE.search(ret) is not None,
                 "A009 detects Result<void>")
    ok &= expect(_has_into_verb("LowerScopeInto"),
                 "A009 LowerScopeInto has Into")
    ok &= expect(not _has_into_verb("LowerScope"),
                 "A009 LowerScope lacks Into")

    args, ret = matches["LowerExprData"]
    ok &= expect(LOWER_DATA_RE.match("LowerExprData") is not None,
                 "A010 LowerExprData matches Data shape")
    ok &= expect(MUTABLE_STATE_PARAM_RE.search(args) is not None,
                 "A010 detects MutableState&")

    # A011
    ok &= expect(
        LOWERED_STAGING_STRUCT_PATTERN.search("struct LoweredIfGenerate {"),
        "A011 detects struct LoweredIfGenerate")
    ok &= expect(
        LOWERED_STAGING_STRUCT_PATTERN.search("class LoweredCaseItem {"),
        "A011 detects class LoweredCaseItem")
    ok &= expect(
        not LOWERED_STAGING_STRUCT_PATTERN.search("struct LoweringContext {"),
        "A011 false-pos: Lowering* != Lowered*")
    ok &= expect(
        not LOWERED_STAGING_STRUCT_PATTERN.search("// Lowered above"),
        "A011 false-pos: bare word in comment")

    # A012 -- parser shapes covered today
    auto_form = (
        "auto AppendStmt(State& s, const slang::ast::Stmt& src)\n"
        "    -> mir::StmtId {\n"
        "  auto data = LowerStmtData(s, src);\n"
        "  return s.AppendStmt(std::move(data));\n"
        "}\n"
    )
    fm = APPEND_FN_DEF_PATTERN.search(auto_form)
    ok &= expect(fm is not None and fm.group(1) == "AppendStmt",
                 "A012 parser sees `auto Append*` definition")

    void_form = (
        "void AppendRootStmt(mir::StmtId id) {\n"
        "  body_.root_stmts.push_back(id);\n"
        "}\n"
    )
    vm = APPEND_FN_DEF_PATTERN.search(void_form)
    ok &= expect(vm is not None and vm.group(1) == "AppendRootStmt",
                 "A012 parser sees `void Append*` definition")

    # A012 -- forbidden patterns
    ok &= expect(
        FORBIDDEN_IN_APPEND[0][0].search("auto data = LowerStmtData(...)") is
        not None,
        "A012 detects Lower* call")
    ok &= expect(
        FORBIDDEN_IN_APPEND[1][0].search("if (sym.kind == X)") is not None,
        "A012 detects .kind")
    ok &= expect(
        FORBIDDEN_IN_APPEND[2][0].search("e.as<slang::ast::Foo>()") is not None,
        "A012 detects .as<>")
    ok &= expect(
        FORBIDDEN_IN_APPEND[3][0].search("return diag::Fail(\"x\")")
        is not None,
        "A012 detects diag::Fail")
    ok &= expect(
        FORBIDDEN_IN_APPEND[3][0].search("return diag::Make(span, \"x\")")
        is not None,
        "A012 detects diag::Make")
    ok &= expect(
        FORBIDDEN_IN_APPEND[4][0].search(
            "throw InternalError(\"oops\");") is not None,
        "A012 detects throw InternalError")
    ok &= expect(
        FORBIDDEN_IN_APPEND[4][0].search(
            "throw lyra::InternalError(\"oops\");") is not None,
        "A012 detects throw lyra::InternalError")
    ok &= expect(
        FORBIDDEN_IN_APPEND[4][0].search(
            "return MakeInternalErrorReport();") is None,
        "A012 does not fire on a name merely containing InternalError")

    # A012 -- thin body must pass
    thin_append = (
        "auto AppendExpr(hir::Expr expr) -> hir::ExprId {\n"
        "  return scope_->AppendExpr(std::move(expr));\n"
        "}\n"
    )
    tm = APPEND_FN_DEF_PATTERN.search(thin_append)
    ok &= expect(tm is not None,
                 "A012 parser sees thin AppendExpr definition")
    body = thin_append[tm.end() - 1:]
    ok &= expect(
        not any(p.search(body) for p, _ in FORBIDDEN_IN_APPEND),
        "A012 thin Append body has no violations")

    # A012 -- a fat body must fail, parsed and scanned the way a file is. A
    # pattern proven on a hand-written string and a parser proven on a
    # hand-written signature still leave the pair untested against each other,
    # which is how a pattern that matched nothing in the tree survived.
    fat_append = (
        "auto AppendThing(hir::Expr expr) -> hir::ExprId {\n"
        "  if (expr.kind == hir::ExprKind::kBad) {\n"
        "    throw InternalError(\"oops\");\n"
        "  }\n"
        "  return scope_->AppendExpr(std::move(expr));\n"
        "}\n"
    )
    fm = APPEND_FN_DEF_PATTERN.search(fat_append)
    ok &= expect(fm is not None, "A012 parser sees fat AppendThing definition")
    fat_body = fat_append[fm.end() - 1:]
    ok &= expect(
        sum(1 for p, _ in FORBIDDEN_IN_APPEND if p.search(fat_body)) == 2,
        "A012 fat Append body reports its .kind and its throw")

    # A012 -- out-of-line shape (auto + trailing return)
    out_of_line_auto = (
        "auto Foo::AppendStmt(hir::Stmt s) -> hir::StmtId {\n"
        "  return s_.AppendStmt(std::move(s));\n"
        "}\n"
    )
    om = APPEND_FN_DEF_PATTERN.search(out_of_line_auto)
    ok &= expect(om is not None and om.group(1) == "AppendStmt",
                 "A012 parser sees `auto Class::Append*` definition")

    # A012 -- out-of-line shape (void)
    out_of_line_void = (
        "void Foo::AppendRootStmt(mir::StmtId id) {\n"
        "  body_.root_stmts.push_back(id);\n"
        "}\n"
    )
    om2 = APPEND_FN_DEF_PATTERN.search(out_of_line_void)
    ok &= expect(om2 is not None and om2.group(1) == "AppendRootStmt",
                 "A012 parser sees `void Class::Append*` definition")

    # A013
    declared = (
        "// How the source spelled it, so it is not a dispatch set.\n"
        "enum class Base : std::uint8_t { kBin, kOct, kDec };\n"
        "\n"
        "// LRM 13.5 argument directions.\n"
        "enum class Direction : std::uint8_t {\n"
        "  kInput,\n"
        "  kOutput,\n"
        "  kRef,\n"
        "};\n"
    )
    found = {m.group(1): m for m in ENUM_DECL_PATTERN.finditer(declared)}
    ok &= expect(set(found) == {"Base", "Direction"},
                 "A013 parser sees both declarations")
    ok &= expect(
        enumerators(found["Direction"].group(2)) == ["kInput", "kOutput",
                                                     "kRef"],
        "A013 parser counts alternatives")
    ok &= expect(
        enumerators(
            "  // Forcibly terminated by `kill`.\n  kKilled,\n  kDone,\n")
        == ["kKilled", "kDone"],
        "A013 a comment word that reads like an enumerator is not counted")
    ok &= expect(
        NOT_A_DISPATCH_SET_MARKER
        in leading_comment(declared, found["Base"].start()),
        "A013 exemption marker read off the comment above")
    ok &= expect(
        NOT_A_DISPATCH_SET_MARKER
        not in leading_comment(declared, found["Direction"].start()),
        "A013 exemption does not leak to the next declaration")
    within = ("  // An ordered scale, so not a dispatch set.\n"
              "  enum class Reach { kNone, kAlone, kWhole };\n")
    ok &= expect(
        NOT_A_DISPATCH_SET_MARKER
        in leading_comment(within, within.index("enum class")),
        "A013 exemption marker read above an indented declaration")
    ok &= expect(switches_on("case hir::Direction::kInput:", "Direction"),
                 "A013 qualified switch counts")
    ok &= expect(switches_on("case Direction::kInput:", "Direction"),
                 "A013 unqualified switch counts")
    ok &= expect(
        not switches_on("case slang::ast::Direction::In:", "Direction"),
        "A013 slang's own enum does not count")
    ok &= expect(
        not switches_on("if (d == hir::Direction::kInput) {", "Direction"),
        "A013 a comparison is not consumption")

    # A014
    codes = DIAG_CODE_ENUM_PATTERN.search(
        "enum class DiagCode : std::uint32_t {\n"
        "  kUnsupportedTypeKind,\n"
        "\n"
        "  kHostIoError,\n"
        "};\n"
    )
    ok &= expect(
        codes is not None
        and enumerators(codes.group(1)) == ["kUnsupportedTypeKind",
                                            "kHostIoError"],
        "A014 parser reads the declared codes")
    ok &= expect(
        DIAG_CODE_ENTRY_PATTERN.findall(
            "    HostError(DiagCode::kHostIoError),\n"
            "    std::pair{\n"
            "        DiagCode::kInternalFailure,\n"
            "        DiagCodeInfo{.kind = DiagKind::kInternalError}},\n")
        == ["kHostIoError", "kInternalFailure"],
        "A014 parser reads a registry entry")

    # A015
    ok &= expect(
        RUNTIME_TYPE_LITERAL_PATTERN.search(
            '"lyra::value::String::FromBytes({}, {})"'),
        "A015 static factory of a runtime type")
    ok &= expect(
        RUNTIME_TYPE_LITERAL_PATTERN.search(
            'std::format("{}lyra::runtime::SynchronizationObject::Wait()", pad)'),
        "A015 type named mid-literal")
    ok &= expect(
        not RUNTIME_TYPE_LITERAL_PATTERN.search(
            '"lyra::value::MakeQueueConcat({})"'),
        "A015 free function is not a type")
    ok &= expect(
        not RUNTIME_TYPE_LITERAL_PATTERN.search(
            '"lyra::runtime::CurrentRuntime()"'),
        "A015 free function false-pos")
    ok &= expect(
        not RUNTIME_TYPE_LITERAL_PATTERN.search(
            "  Write(out, CppType(unit, id), \"::Concat\");"),
        "A015 a mapped type reached into is not a literal")

    # A016
    ok &= expect(
        variant_alternatives(
            "using ExprData = std::variant<\n    UnaryExpr, BinaryExpr,\n"
            "    CallExpr>;\n",
            "ExprData") == ["UnaryExpr", "BinaryExpr", "CallExpr"],
        "A016 parser reads the alternative list")
    ok &= expect(
        not variant_alternatives("using Callee = std::variant<Direct>;\n",
                                 "ExprData"),
        "A016 parser reads only the named alias")

    # A017
    ok &= expect(
        REF_NODE_PATTERN.sub("Expr", "UnionGetRefExpr") == "UnionGetExpr",
        "A017 a Ref form names its plain form")
    ok &= expect(
        REF_NODE_PATTERN.sub("Expr", "DerefExpr") == "DerefExpr",
        "A017 a node merely ending in Expr is not a Ref form")

    # A018
    ok &= expect(
        DECLARATION_REGISTRY_PATTERN.search(
            "if (!LookupStructuralDataObjectBinding(var).has_value()) {"),
        "A018 a membership test on the registry")
    ok &= expect(
        not DECLARATION_REGISTRY_PATTERN.search(
            "auto binding = LookupInterfacePortBinding(port);"),
        "A018 another registry is not this one")

    # A019
    ok &= expect(
        LIR_NAMES_MIR_PATTERN.search('#include "lyra/mir/type.hpp"'),
        "A019 a MIR header")
    ok &= expect(
        LIR_NAMES_MIR_PATTERN.search("  mir::TypeId source;"),
        "A019 a MIR identity named in a declaration")
    ok &= expect(
        not LIR_NAMES_MIR_PATTERN.search("  lir::TypeId source;"),
        "A019 this layer's own identity is not the one above")

    # A020
    a020_offender = "switch (k) { case Kind::A: return 1; default: return 0; }"
    a020_clean = "switch (k) { case Kind::A: return 1; case Kind::B: break; }"
    a020_not_an_enum = "switch (c) { case 'a': return 1; default: return 0; }"
    a020_nested = (
        "switch (k) { case Kind::A: { switch (c) { default: break; } } }")
    ok &= expect(
        len(switch_bodies(a020_offender)) == 1,
        "A020 one switch body is found")
    ok &= expect(
        labels_at_top_level(
            switch_bodies(a020_offender)[0][1], DEFAULT_LABEL_PATTERN),
        "A020 a default beside a scoped case")
    ok &= expect(
        not labels_at_top_level(
            switch_bodies(a020_clean)[0][1], DEFAULT_LABEL_PATTERN),
        "A020 an exhaustive switch is clean")
    ok &= expect(
        not labels_at_top_level(
            switch_bodies(a020_not_an_enum)[0][1], SCOPED_CASE_PATTERN),
        "A020 a switch over no enum is not this rule")
    ok &= expect(
        not labels_at_top_level(
            switch_bodies(a020_nested)[0][1], DEFAULT_LABEL_PATTERN),
        "A020 an inner switch's default is not the outer one's")

    # A021 -- parser and pattern against each other, on the shapes the tree
    # actually holds. A pattern proven on a hand-written parameter list says
    # nothing about whether the arm it sits in was found.
    a021_offender = (
        "  return unit.types.Get(type).Visit(\n"
        "      Overloaded{\n"
        "          [&](const lir::PointerType& pointer) {\n"
        "            return over_values(pointer.pointee);\n"
        "          },\n"
        "          [](const auto&) -> std::optional<Kind> {\n"
        "            return std::nullopt;\n"
        "          }});\n"
    )
    a021_typed = (
        "  return x.Visit(Overloaded{\n"
        "      [&](const lir::PointerType& t) { return borrowed(t); },\n"
        "      [&](const lir::ManagedRefType& t) { return borrowed(t); }});\n"
    )
    a021_nested = (
        "  return x.Visit(Overloaded{\n"
        "      [&](const mir::CallExpr& c) {\n"
        "        return std::ranges::all_of(\n"
        "            c.arguments, [&](const auto& op) { return f(op); });\n"
        "      }});\n"
    )
    a021_template = (
        "  return x.Visit(Overloaded{\n"
        "      [](Var<int>&) { return 1; },\n"
        "      [&]<typename T>(T& value) { return f(value); }});\n"
    )
    a021_family = (
        "  return x.Visit(Overloaded{\n"
        "      []<typename T>(Var<T>&) { return 1; },\n"
        "      []<typename T>(SampledHistory<T>&) { return 2; }});\n"
    )
    a021_helper = "const auto none = [](const auto&) { return 0; };\n"
    ok &= expect(len(overloaded_bodies(a021_offender)) == 1,
                 "A021 parser sees one arm list")
    ok &= expect(
        len(generic_arms(overloaded_bodies(a021_offender)[0][1])) == 1,
        "A021 an arm declared auto is reported")
    ok &= expect(
        not generic_arms(overloaded_bodies(a021_typed)[0][1]),
        "A021 typed arms calling a generic helper are clean")
    ok &= expect(
        not generic_arms(overloaded_bodies(a021_nested)[0][1]),
        "A021 a generic lambda inside an arm body is not an arm")
    ok &= expect(
        len(generic_arms(overloaded_bodies(a021_template)[0][1])) == 1,
        "A021 an arm taking the template parameter itself is reported")
    ok &= expect(
        not generic_arms(overloaded_bodies(a021_family)[0][1]),
        "A021 an arm over a family of the template parameter is clean")
    ok &= expect(not overloaded_bodies(a021_helper),
                 "A021 a named generic helper is not an arm list")

    # A024
    ok &= expect(
        COMPOSED_TEXT_PATTERN.search(
            '  return std::format("({} {} {})", lhs, token, rhs);'),
        "A024 a node composing its text as a value")
    ok &= expect(
        COMPOSED_TEXT_PATTERN.search('  out += std::format ("{}::{}", a, b);'),
        "A024 the space before the parenthesis does not hide it")
    ok &= expect(
        not COMPOSED_TEXT_PATTERN.search(
            '  std::format_to(std::back_inserter(out), "{:x}", value);'),
        "A024 writing into a destination is the shape asked for")
    ok &= expect(
        not COMPOSED_TEXT_PATTERN.search(
            strip_comment('  // std::format("{}", x) is what this replaced')),
        "A024 a comment naming the shape is not the shape")

    # A025
    ok &= expect(
        not a025_violations(
            "struct A {\n  int x;\n"
            "  auto operator==(const A&) const -> bool = default;\n};\n"),
        "A025 a derived equality is clean")
    ok &= expect(
        not a025_violations(
            "struct Long {\n"
            "  auto operator==(const Long&) const\n"
            "      -> bool = default;\n};\n"),
        "A025 a derived equality wrapped over two lines is clean")
    ok &= expect(
        len(a025_violations(
            "struct B {\n  int x;\n"
            "  auto operator==(const B& o) const -> bool {\n"
            "    return x == o.x;\n  }\n};\n")) == 1,
        "A025 an equality written out is reported")
    ok &= expect(
        len(a025_violations("struct C {\n  double value;\n};\n")) == 1,
        "A025 a floating-point member is reported")
    ok &= expect(
        not a025_violations(
            "struct D {\n"
            "  static auto Of(double value) -> D;\n"
            "  auto Value() const -> double;\n};\n"),
        "A025 a double in a signature is not a member")
    ok &= expect(
        len(a025_violations(
            "struct E {\n  bool operator == (const E& o) const {\n"
            "    return true;\n  }\n};\n")) == 1,
        "A025 an equality spelled with spaces is reported")
    ok &= expect(
        len(a025_violations(
            "struct F {\n  auto operator!=(const F&) const -> bool;\n};\n")) == 1,
        "A025 a written-out inequality is reported")
    ok &= expect(
        len(a025_violations(
            "struct G {\n  double a{};\n  std::optional<float> b;\n};\n"
            "using V = std::variant<\n    int, double>;\n")) == 3,
        "A025 a real held by initializer, wrapper or alternative is reported")
    ok &= expect(
        not a025_violations("/* holds a\n  double value; */\nstruct H {};\n"),
        "A025 a block comment naming a double is not a member")
    ok &= expect(
        [line for line, _ in a025_violations(
            "struct I {\n  double a = Default();\n  double b{Default()};\n};\n")]
        == [2, 3],
        "A025 a real whose initializer calls something is reported")
    ok &= expect(
        not a025_violations(
            "struct J {\n  static auto Of(\n      double value)\n"
            "      -> double;\n};\n"),
        "A025 a signature wrapped over lines names no member")
    ok &= expect(
        not a025_violations(
            "struct K {\n  auto Value() const -> double {\n"
            "    return std::bit_cast<double>(bits);\n  }\n};\n"),
        "A025 a function body naming a double names no member")

    # A026
    ok &= expect(
        A026_PATTERN.search("  if (cond.isConst) return *cond.knownSide();"),
        "A026 a conditional's fold flag is reported")
    ok &= expect(
        A026_PATTERN.search("  const Expression* side = e->knownSide();"),
        "A026 a conditional's known side is reported")
    ok &= expect(
        A026_PATTERN.search("  if (e.isTrue) {"),
        "A026 which side the fold chose is reported")
    ok &= expect(
        A026_PATTERN.search("  return result.isAlwaysFalse;"),
        "A026 a sequence found never to match is reported")
    ok &= expect(
        not A026_PATTERN.search("  if (value.isTrue()) {"),
        "A026 asking a constant in hand whether it is true is clean")
    ok &= expect(
        not A026_PATTERN.search("  if (conversion.isConstCast) {"),
        "A026 a longer name sharing the prefix is clean")
    ok &= expect(
        not A026_PATTERN.search(
            strip_comment("  // e.knownSide() is the fold being avoided")),
        "A026 a comment naming the fold is not a read")
    # A027
    ok &= expect(
        A027_PATTERN.search("  auto t = lowerer.Owner().InternType(*sel.type, span);"),
        "A027 an expression's type interned directly is reported")
    ok &= expect(
        A027_PATTERN.search("  auto t = InternType(*call.arguments()[0]->type, span);"),
        "A027 a type reached through an arrow is reported")
    ok &= expect(
        not A027_PATTERN.search("  auto t = InternType(symbol.getType(), span);"),
        "A027 a declaration's type is clean")
    ok &= expect(
        not A027_PATTERN.search("  auto t = InternExpressionType(sel, span);"),
        "A027 the deciding function is clean")

    # A028
    ok &= expect(
        A028_INCLUDE_PATTERN.search('#include "lyra/base/overloaded.hpp"'),
        "A028 a Lyra header in the suite is reported")
    ok &= expect(
        A028_INCLUDE_PATTERN.search('#include "tests/framework/cli_fixture.hpp"'),
        "A028 Lyra's test framework in the suite is reported")
    ok &= expect(
        not A028_INCLUDE_PATTERN.search(
            '#include "conformance/framework/process.hpp"'),
        "A028 the suite's own header is clean")
    ok &= expect(
        a028_label_violations('    deps = ["//:driver"],') == [(1, "//:driver")],
        "A028 a Lyra library in the suite's build is reported")
    ok &= expect(
        not a028_label_violations(
            '    data = ["//conformance:corpus"],\n'
            '    deps = [":reader", "//conformance/framework:process", "@fmt"],\n'
            'load("//tools/bazel:copts.bzl", "LYRA_COPTS")\n'
            '    visibility = ["//tests:__subpackages__"],'),
        "A028 the suite's own targets, a load and a visibility are clean")

    # A029
    ok &= expect(
        a029_fields("struct S {\n  std::optional<std::string> item;\n};")
        == [(2, "S", "item")], "A029 optional text field")
    ok &= expect(
        a029_fields("struct S {\n  TypeId type;\n};") == [],
        "A029 false-pos")
    # A030
    ok &= expect(A030_LOOKUP_PATTERN.search("hir::FindMethod(methods, n)"),
                 "A030 lookup")
    ok &= expect(not A030_LOOKUP_PATTERN.search("FindEvaluator(e)"),
                 "A030 false-pos")
    ok &= expect(
        A030_LOOKUP_PATTERN.search("declared.methods.IdOf(name)"),
        "A030 a keyed pool's lookup by name is reported")
    ok &= expect(
        not A030_LOOKUP_PATTERN.search("signature.ClassIdOf(key)"),
        "A030 an identity interned for a key is no lookup by name")
    # A031
    ok &= expect(
        A031_PATTERN.search("mir::TypeInterfaceOf(unit, type)"),
        "A031 a backend asking for a type's interface is reported")
    ok &= expect(
        not A031_PATTERN.search("mir::ImplOf(unit, type)"),
        "A031 reading a type's implementation is not reported")
    ok &= expect(
        A031_DECLARATION_PATTERN.search("mir::OperationDeclarationOf(unit, s)"),
        "A031 a backend asking an operation's declaration is reported")
    ok &= expect(
        not A031_DECLARATION_PATTERN.search("mir::ImplOf(unit, type)"),
        "A031 reading a type's implementation is no declaration asked")
    # A032
    ok &= expect(
        a032_reads("    case value::ValueTypeKind::kQueue:")
        == ["ValueTypeKind"], "A032 a case on a value type's kind is reported")
    ok &= expect(
        a032_reads("if (type.Kind() == ValueTypeKind::kFixedArray) {")
        == ["ValueTypeKind"],
        "A032 a comparison with a value type's kind is reported")
    ok &= expect(
        a032_reads("const auto* q = type.AsQueue();") == ["AsQueue"],
        "A032 asking a composed kind's description is reported")
    ok &= expect(
        a032_reads("static constexpr ValueTypeKind kKind = "
                   "ValueTypeKind::kQueue;") == ["kKind"],
        "A032 a facility declaring the kind a question is asked of is "
        "reported, and the kind it names is no choice")
    ok &= expect(
        a032_reads("const auto* i = type.AsIntegral();") == [],
        "A032 asking for the library's own integral is not reported")
    ok &= expect(
        a032_reads("if (value::NamedByIndex(Container::kKind)) {")
        == ["NamedByIndex", "kKind"],
        "A032 a question answered by kind, and the kind it is asked of, are "
        "reported")
    ok &= expect(
        a032_reads("[[nodiscard]] auto AsQueue() const -> const Q* {") == [],
        "A032 declaring an accessor is not reported")
    ok &= expect(
        a032_reads("constexpr auto NamedByIndex(ValueTypeKind kind) -> bool {")
        == [], "A032 declaring a question is not reported")
    ok &= expect(
        a032_reads("if constexpr (runtime::ResizableArray<T>) {")
        == ["ResizableArray"],
        "A032 a question asked through its concept is reported")
    ok &= expect(
        a032_reads("const auto& array = ArrayTypeAt(type);") == [],
        "A032 reaching a fixed-size array through its own description is "
        "no choice by kind")

    # A033
    for built in (
            "  hir::AccessSummary set{.reads = {}, .writes = {},",
            "  return hir::AccessSummary{",
            "  hir::AccessSummary set = {.reads = r, .writes = w,",
            "  return AccessSummary{.reads = r,",
            "      .declared_statics = {},",
            "  process.summary.writes.push_back(entry);",
            "  summary->reads = {};",
            "  set.declared_statics[0] = entry;",
            "  code.summary.calls.assign(first, last);",
            "  set.declared_statics.append_range(more);",
            "  std::ranges::move(x, std::back_inserter(p->summary.writes));"):
        ok &= expect(A033_PATTERN.search(built), f"A033 builds: {built}")
    for kept in (
            "  hir::AccessSummary set;",
            "  for (const auto& e : summary.writes) {",
            "  out += Format(summary.calls[i].value);",
            "  if (set.declared_statics == other) {",
            "auto SummaryOf(Lowerer& lowerer) -> hir::AccessSummary {",
            "auto Reach(const AccessSummary& set) ->AccessSummary{",
            "  return hir::UnreportableAccesses{",
            "struct AccessSummary {",
            "  AccessSummaryBuilder record{",
            "  return abi::AccessSummary{",
            "  hir::DeclaredStaticProperties declared_statics;",
            "  drive.writes.push_back(prefix);",
            "  return hir::GateOutput{.target = t, .writes = w};"):
        ok &= expect(not A033_PATTERN.search(kept), f"A033 keeps: {kept}")

    # A034
    for spelled, width in (
            ('"run --backend llvm -j 4 --top Top"', "4"),
            ('"cd out && sh build.sh -j 0"', "0"),
            ('{"build", "-j", "0", "--top"}', "0"),
            ('{"build",\n      "-j",\n      "8",', "8"),
            ('"--jobs=2"', "2"),
            ('{"--path", "cpp", "--workers", "3"}', "3")):
        ok &= expect([w for _, w in a034_widths(spelled)] == [width],
                     f"A034 spells a width: {spelled}")
    ok &= expect(a034_widths('{"a",\n  "-j",\n  "4"}') == [(2, "4")],
                 "A034 names the line the width is spelled on")
    for kept in (
            '{"build", "-j", std::to_string(CompilesAtOnce())}',
            'std::format("sh build.sh -j {}", CompilesAtOnce())',
            '"run -j 1 --top Top"',
            '{"-j", "1"}',
            '"--no-j 4"',
            "// a build at -j 0 says the machine is its own"):
        ok &= expect(a034_widths(kept) == [], f"A034 keeps: {kept}")
    ok &= expect(
        a034_widths('    args = ["--workers", "3"],', comment="#") ==
        [(1, "3")], "A034 spells a width in a build file's arguments")
    ok &= expect(
        a034_widths("# a test given -j 4 takes cores", comment="#") == [],
        "A034 keeps a build file's comment")
    for reserving in ('    tags = ["cpu:3"],',
                      '    env = {"LYRA_COMPILES_AT_ONCE": "3"},'):
        ok &= expect(A034_RESERVATION_PATTERN.search(reserving),
                     f"A034 reserves outside the macro: {reserving}")
    ok &= expect(not A034_RESERVATION_PATTERN.search(
        '    tags = ["nightly"],'), "A034 keeps an unrelated tag")

    # A035
    for read in (
            "  for (const auto& member : scope.members()) {",
            "  for (const auto& member : scope->members()) {",
            "       cls.membersOfType<slang::ast::ClassType>()) {",
            "       aggregate.template membersOfType<slang::ast::FieldSymbol>()",
            "  const slang::ast::Symbol* at = scope.getFirstMember();",
            "    at = at->getNextSibling();",
            "    at = at->nextInScope;"):
        ok &= expect(A035_PATTERN.search(read), f"A035 reads around: {read}")
    for kept in (
            "  for (const auto& member : MembersOf(scope)) {",
            "       MembersOfType<slang::ast::ClassType>(cls)) {",
            "  const auto members = MembersOf(ScopeOf(*found));",
            "  return hir::StructType{.members = std::move(members)};",
            "  for (const auto& field : type.members) {"):
        ok &= expect(not A035_PATTERN.search(kept), f"A035 keeps: {kept}")

    # A036
    for read in (
            "#include <slang/syntax/AllSyntax.h>",
            "#include <slang/parsing/TokenKind.h>",
            "  if (expr.syntax != nullptr) {",
            "  const auto* written = point.getSyntax();",
            "  const auto* node = written->syntax;",
            "  if (syntax->kind != slang::syntax::SyntaxKind::Coverpoint) {",
            "  namespace syntax = slang::syntax;",
            "      scoped->separator.kind != slang::parsing::TokenKind::Dot) {"):
        ok &= expect(A036_PATTERN.search(strip_comment(read)),
                     f"A036 reads the text: {read}")
    for kept in (
            "#include <slang/parsing/KnownSystemName.h>",
            "#include <slang/parsing/LexerFacts.h>",
            "  return frontend::SpanOf(expr.sourceRange);",
            "  // A node built from no syntax answers with the enclosing span.",
            "  const bool syntax_free = true;"):
        ok &= expect(not A036_PATTERN.search(strip_comment(kept)),
                     f"A036 keeps: {kept}")

    # A037
    for spelled in (
            '  Write(out, "static const ", type, " ", name, ";\\n");',
            '            return R"(extern "C" )";',
            '  out += "inline ";',
            '      out, "constexpr auto ", name, " = ", value, ";\\n");',
            '  return "[[gnu::weak]] ";',
            '  Write(out, "thread_local ", type);',
            '  Write(out, ";\\n  static ", type);',
            '  out += "} inline ";',
            '  return R"x(extern "C" )x";',
            '  Write(out, " asm(\\"", name, "\\")");'):
        ok &= expect(A037_PATTERN.search(strip_comment(spelled)),
                     f"A037 spells a specifier: {spelled}")
    for kept in (
            '  "static", "extern", "inline",',
            '  // a `static const` member, declared in its class',
            '  Write(out, "auto ", name, "(");',
            '  Write(out, "lyra::runtime::InterfaceDispatch<");',
            '  out += "operator()";',
            '  Write(out, ") : ", base, "(&", definition, ")");',
            '      "backend::cpp: a static datum is named that the unit "'):
        ok &= expect(not A037_PATTERN.search(strip_comment(kept)),
                     f"A037 keeps: {kept}")

    # A038
    for written in (
            "struct DerivedPartId {\n  std::uint32_t value = 0;\n};",
            "struct XId {\n  // Its place.\n  std::uint64_t value;\n};",
            "struct LocalId { std::int32_t value; };"):
        ok &= expect(a038_violations(written),
                     f"A038 holds one number by hand: {written}")
    for kept in (
            "struct DerivedPartIdTag {\n"
            "  static constexpr bool kStableWithinBody = true;\n};",
            "struct SpanId {\n  OwnerId owner;\n  LocalSpanId local_id;\n};",
            "struct WithClauseDepth {\n  std::uint32_t value = 0;\n};",
            "using DerivedPartId = base::Id<DerivedPartIdTag>;",
            "struct ExprId;"):
        ok &= expect(not a038_violations(kept), f"A038 keeps: {kept}")

    # A039
    for written, read in (
            ("  std::ifstream in(path);", "ifstream"),
            ("  if (std::filesystem::exists(path, ec)) {", "exists"),
            ("  for (const auto& e : fs::directory_iterator(dir)) {",
             "directory_iterator"),
            ("  auto buffer = llvm::MemoryBuffer::getFile(path);", "getFile"),
            ("  const char* value = std::getenv(\"CPATH\");", "getenv"),
            ("  return ::isatty(STDERR_FILENO) != 0;", "isatty"),
            ("      std::ranges::subrange(environ, end) |", "environ"),
            ("  auto text = ReadFile(dir / relpath);", "ReadFile"),
            ("  if (auto r = driver::CopyFile(from, to); !r) {", "CopyFile")):
        ok &= expect(a039_reads(written) == [read],
                     f"A039 reads around the recorder: {written}")
    for kept in (
            "  auto text = observed::ReadFile(file);",
            "auto ReadFile(const std::filesystem::path& path)",
            "  const auto made = std::filesystem::create_directories(dir);",
            "  std::ofstream out(path, std::ios::binary);",
            "  if (lookup.exists(name)) {",
            "  const auto kind = observed::Status(path);"):
        ok &= expect(not a039_reads(kept), f"A039 keeps: {kept}")
    return ok


# Main
CHECKS = [
    ("A001 HIR forbidden terms", check_a001),
    ("A002 HIR includes MIR headers", check_a002),
    ("A003 HIR/MIR includes driver/backend headers", check_a003),
    ("A004 raw std::expected<..., diag::Diagnostic>", check_a004),
    ("A005 state class holds facts member", check_a005),
    ("A006 support::Unsupported helper", check_a006),
    ("A007 raw std::unexpected diagnostic construction", check_a007),
    ("A008 Lower* returning Id without append verb", check_a008),
    ("A009 Lower* returning Result<void> without Into/Append/Populate",
     check_a009),
    ("A010 Lower*Data shape violation", check_a010),
    ("A011 Lowered* staging struct in lowering layer", check_a011),
    ("A012 Append* body must be thin storage", check_a012),
    ("A013 closed alternative set nothing switches on", check_a013),
    ("A014 DiagCode without a registry entry", check_a014),
    ("A015 backend names a runtime library type", check_a015),
    ("A016 MIR node kind only one consumer reads", check_a016),
    ("A017 MIR node kind split by read versus write", check_a017),
    ("A018 construct consults the declaration registry", check_a018),
    ("A019 LIR names a MIR identity", check_a019),
    ("A020 switch over a closed set carries default", check_a020),
    ("A021 visit arm naming no alternative", check_a021),
    ("A022 holds a sequence of compilation units", check_a022),
    ("A023 expression taken for its folded value", check_a023),
    ("A024 backend text composed as a value", check_a024),
    ("A025 HIR equality not derived exactly", check_a025),
    ("A026 front end's own fold read", check_a026),
    ("A027 expression type interned directly", check_a027),
    ("A028 conformance suite depends on Lyra", check_a028),
    ("A029 HIR text field not classed", check_a029),
    ("A030 declaration found by name below AST-to-HIR", check_a030),
    ("A031 backend chooses a type's operations", check_a031),
    ("A032 library reads a composed type", check_a032),
    ("A033 access set put together outside its home", check_a033),
    ("A034 test runs more at once than it reserves", check_a034),
    ("A035 scope's members read around the counted entry", check_a035),
    ("A036 lowering reads the front end's syntax", check_a036),
    ("A037 declaration specifier spelled outside its writer", check_a037),
    ("A038 identity holding one number by hand", check_a038),
    ("A039 world outside read around the recorder", check_a039),
]


def main() -> int:
    if not run_self_tests():
        return 1

    repo_root = Path(__file__).resolve().parent.parent.parent

    failed = False
    for label, fn in CHECKS:
        errors = fn(repo_root)
        if errors:
            failed = True
            print(f"ERROR: {label}:")
            for e in errors:
                print(e)
            print()

    if failed:
        print(VIOLATION_HINT)
        print("See tools/policy/check_architecture.py for rule definitions.")
        return 1

    print("OK: architecture policy enforced")
    return 0


if __name__ == "__main__":
    sys.exit(main())
