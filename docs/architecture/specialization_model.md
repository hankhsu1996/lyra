# Specialization Model

The compiler does not yet realize two of the rules below, and each binds regardless. A lowering on a
cycle of units, each of which publishes a type another on the cycle declares -- two interfaces
holding virtual interfaces of each other -- is a unit of its own written by its instance's
hierarchical path rather than by what it publishes (invariants 7 and 10), which loses a share and
never an answer. And the frontend compares each type argument and each interface port alone, so it
finds an instance given one enumeration or structure twice alike one given those of two instances
([What the frontend supplies](#what-the-frontend-supplies)), and the second takes its two types as
one, which is a wrong answer. A class it tells apart.

## Purpose

**A specialization is a definition applied to arguments.** `Reg #(8)` is the definition `Reg` with
`W` fixed to 8; `Leaf` connected to a `Bus #(16)` is the definition `Leaf` with its port fixed to
that interface. This doc says what counts as an argument, which applications the compiler lowers
apart, and what is shared across the instances of one: a unit where what they publish reads alike,
and a body where their code comes out equal.

Sharing is the compile-time **optimization**: the correctness baseline is concrete elaboration --
every instance lowered from the body elaborated for it -- and a shared artifact is admitted only
where distinct concrete forms are shown alike. Where they cannot be shown alike, concrete artifacts
are retained, which is a correct outcome (an optimization miss, not a failure).

Two kinds of definition are applied to arguments: a design element, whose applications are its
instances, and a generic class (LRM 8.25), whose applications are types. One of a package's or a
`$unit` scope's generic stands on its own, named from anywhere, and is lowered on its own; one of a
generic a design element declares is held by that element's unit and lowered with it. Both kinds are
shared by the same comparison. An instance's object holds the values its arguments gave it; a type
has no such object, so its run-time class holds what its arguments gave it (invariant 13).

Four words carry the model, each for one thing:

| Word     | What it is                                                                                                                                           | Named by                                                            |
| -------- | ---------------------------------------------------------------------------------------------------------------------------------------------------- | ------------------------------------------------------------------- |
| Instance | an occurrence of a definition in the hierarchy (LRM 23.3)                                                                                            | its hierarchical path (LRM 23.6)                                    |
| Lowering | one body the frontend elaborated and did not share, lowered for the instance it was elaborated for, or one specialization of a free-standing generic | that instance's hierarchical path, or the specialization's spelling |
| Unit     | the lowerings whose published structure reads alike                                                                                                  | the definition, with the digest of what it publishes                |
| Body     | the lowerings of one unit whose code comes out equal                                                                                                 | the unit's name, with the digest of the code it states              |

## The two questions

Everything here is one of these, and they are not the same question.

**Which instances run one code?** Two the frontend found alike -- the same definition, the same
arguments, nothing reaching either from outside -- are served by one lowering; every other instance
is lowered on its own, and lowerings whose code comes out equal are one body. The number of
instances that agree never enters into it -- ten thousand `Reg #(8)` the frontend found alike are
one lowering, and the compiler's work does not grow with them.

**How do two separately compiled units agree on which unit they mean?** They cannot look each other
up: a unit compiles from its own contents and the signatures it consumes, with no table between
them. So a unit has a _name_, a function of what its lowerings publish and of nothing a body
produces, worked out once before any body is lowered; the parent's reference to a child and the
child's own artifact both carry it, and that name is the only identity that survives crossing a
boundary two units share nothing across.

The second question is what makes the first one strict. If identity were only ever compared inside
one compiler run, an ordinary object comparison would do. Because a parent naming a child's unit and
the child's artifact must mean one thing, the unit's name has to be a pure function of what is
published, renderable as a name both can write down, and settled before either compiles further.

```mermaid
flowchart LR
  subgraph W["what the frontend elaborated"]
    direction TB
    A["Reg #(8) a"]
    B["Reg #(8) b"]
    C["Reg #(16) c"]
    D["Leaf, port on Bus #(8)"]
    E["Leaf, port on Bus #(16)"]
  end
  subgraph S["lowerings"]
    direction TB
    S1["a's body"]
    S2["c's body"]
    S3["D's body"]
    S4["E's body"]
  end
  A --> S1
  B -. "found alike a" .-> S1
  C --> S2
  D --> S3
  E --> S4
  S1 --> R1["one unit and one body each"]
  S2 --> R1
  S3 --> R1
  S4 --> R1
```

Five instances, four lowerings, four units. `a` and `b` collapse because the frontend found them
alike, their arguments agreeing. `D` and `E` do not, even though neither writes a parameter -- which
is the point of the next section.

## What counts as an argument

Everything the design fixes for an instance is an argument of the specialization: every value or
type its instantiation may assign (LRM 23.10), the interface each of its interface ports is bound to
(LRM 25.3), where each name written in it or below it lands once it leaves (LRM 23.8), and what a
`defparam`, a `bind` or a configuration fixes for it or below it (LRM 23.10.1, 23.11, 33.4). Which
of them make the lowering another unit is not decided from the arguments: it is whatever makes what
the lowering publishes differ, which is found by comparing. An argument is **not** only "what was
written as a parameter", and the difference is not a corner case:

```systemverilog
interface Bus #(parameter int W = 8);
  logic [W-1:0] data;
endinterface

module Leaf (Bus b);          // no parameters at all
  initial b.data = 3;
endmodule

module Top;
  Bus #(8)  narrow ();
  Bus #(16) wide ();
  Leaf on_narrow (.b(narrow));   // b.data is 8 bits
  Leaf on_wide   (.b(wide));     // b.data is 16 bits
endmodule
```

`Leaf` declares no parameter, and SystemVerilog gives no way to declare one for this: a port list
names the interface _definition_, and `Bus #(8) b` there is rejected. So `Leaf` is generic over its
interface, and the connection is where the argument is deduced rather than written. Two `Leaf`
instances bound to different interfaces reach different types at different member positions, so they
are two units -- exactly as two bindings of a parameter the declarations use would be. The argument
is the interface's own unit, never its parameter bindings, so a module bound to an interface
inherits whatever sharing that interface's units already have, except that a body reading one of the
interface's parameters follows the value it settled to (invariant 4).

Read as templates, with the argument deduced rather than written:

```
interface Bus #(int W);   ~   template <int W> struct Bus { ... };
module Leaf (Bus b);      ~   template <class B> struct Leaf { B* b; };
Leaf on_narrow (.b(narrow));  ~   Leaf<Bus<8>> on_narrow{&narrow};
```

`Bus` is not a base class and `Bus #(8)` is not derived from it: two specializations of one
interface share a name and a source text and nothing else, and neither is substitutable for the
other.

## What the frontend supplies

The frontend elaborates the design into symbols, and three of them correspond to concepts here:

| This model                                      | Frontend symbol                                                                                           |
| ----------------------------------------------- | --------------------------------------------------------------------------------------------------------- |
| An instance                                     | an instance                                                                                               |
| The elaborated body an instance is read through | that instance's body, or the body of the earlier instance it was found alike and points at                |
| A lowering                                      | an elaborated body the frontend left no instance pointing at from elsewhere, lowered for its own instance |

The frontend elaborates a body for every instance, and where it finds one alike an earlier one --
the same definition, the same parameter values, each interface port bound to an instance alike, no
hierarchical name leaving upward, nothing written elsewhere reaching it or anything below it -- it
leaves the later instance pointing at the earlier one's body and does not visit its own. That record
is read as given. An instance pointing at a body is read through that body; one standing below such
an instance is read through the member at the same site under the body pointed at; and a share the
frontend got wrong is its defect, corrected there and never second-guessed here. Every elaborated
body nothing points at from elsewhere is lowered on its own, for the instance it was elaborated for,
and whether it shares code with another is found afterwards by comparing what the two lowered to.

Which instances a body's types come from does not tell two bodies apart, and which of those
instances are the same one does: a type declared in an instance is a type of that instance (LRM
6.22.1), so a body given one type twice may assign between the two, and a body given the types of
two instances may not. An instance is therefore handed, by the scope instantiating it, each instance
a type argument is a type of, as it is handed the values of its parameters
([`object_model.md`](object_model.md) invariant 14), and its code names the instance by what it was
handed, which reads alike wherever that instance stands.

```mermaid
flowchart TB
  subgraph FE["frontend symbols"]
    direction TB
    N["instance A"]
    W["instance B"]
    C["instance C"]
    BN["body elaborated for A"]
    BC["body elaborated for C"]
    N --> BN
    W -. "found alike A, points at A's body" .-> BN
    C --> BC
  end
  subgraph SP["lowerings"]
    direction TB
    S1["A's body, lowered for A"]
    S2["C's body, lowered for C"]
  end
  BN ==> S1
  BC ==> S2
  S1 --> A1["one body where the two lowered equal; two where not"]
  S2 --> A1
```

The dotted arrow is the frontend's answer to which elaborations are alike, and the only one: B is
served by A's lowering. Whether A's and C's lowerings are one body is this model's answer, and it is
a comparison of what they came out as, never a prediction from what the design fixed for them.

**An instance is its body and its environment, and a lowering reads it through nothing else.** The
environment is everything the body's text reaches outside itself: where each name it writes lands
once it leaves the instance, where it reaches each class another instance declares, the constant a
parameter of another instance it reads settled to (invariant 4), what the parent bound to each
interface port, and which of its own parameters it is handed. It is worked out once per instance,
and a fact the lowering asks for and does not find there is this compiler's defect rather than a
reason to ask the frontend again. A build optimized above the lowest level hands the body phase one
fact more, which of those parameters every lowering of the unit holds alike (invariant 4). Of the
body itself, the lowering reads only what the text states: the expressions as written, where the
standard requires a constant as much as anywhere else, the type a declaration states, and a type the
frontend read as a fact (invariant 12). Each expression is the text of the body that wrote it,
wherever the frontend keeps it. The values an instantiation assigns are the holding body's though
they sit on the child's parameters, a parameter's default is the declaring body's whatever an
instantiation assigned (LRM 6.20.1, 23.10), and a generate construct's condition, case items and
loop are the construct's, written once whichever blocks they selected (LRM 27.4, 27.5). What has no
range of its own -- an operator, a conversion, a concatenation, an unbased unsized literal (LRM
11.6.1, 5.7.1) -- is typed by its width, signedness and element count, and what a node reads and
writes is the longest static prefix the source wrote (LRM 9.2.2.2.1, 11.5.3). An index the program
names an element of such a value by counts in the range the frontend types the value with, which no
expression of the source states; that range is read as a value of the object (invariant 12). The
frontend also folds answers it was not asked for -- a dead branch, a flow analysis's bit runs --
which differ between instances whose code is the same, so reading them would make equal code compare
unequal.

## Owns

- What counts as an argument of a specialization.
- The correspondence between this model and the frontend's symbol graph, including that its record
  of which elaborations are alike is read as given.
- What a lowering reads of an instance: its body and its environment.
- The rule that lowerings publishing alike are one unit, and those whose code comes out alike one
  body, shared by every instance they serve.
- How a unit, a body and a lowering are named, and how a definition, a value and a type are spelled
  in a name.
- The rule for which parameter reads are fields of the object, which are read of a run-time class,
  and which are constants.
- What the code of a specialization states itself and what it leaves to the specialization it runs
  for.

## Does Not Own

- The internal shape of a compilation unit and what it publishes (see
  [`compilation_unit_model.md`](compilation_unit_model.md)).
- Identity kinds inside a unit (see [`identity_and_ownership.md`](identity_and_ownership.md)).
- Cache keys for incremental reuse (see [`incremental_build.md`](incremental_build.md)). Unit and
  body names feed into that cache, but this doc does not define the cache's contract.
- The whole scheme from source to artifacts and how it lines up with other compilers (see
  [`compiling_a_design.md`](compiling_a_design.md)).

## Core Invariants

1. **Concrete elaboration is the correctness baseline; sharing is the optimization.** Every accepted
   program has a correct concrete lowering in which each instance is lowered from the body
   elaborated for it. Sharing one artifact across distinct lowerings is admitted only where what
   they state is shown equal; absent that, the concrete artifacts are retained. Correctness never
   depends on proving sharing.
2. **Artifacts are driven by what is published and what is compiled, not by instance count.** A new
   unit is created only where what two lowerings publish differs, and a new body only where their
   code does. The number of instances a lowering serves does not affect how many artifacts exist.
3. **Nothing classifies a parameter in advance.** A body is elaborated under every argument; which
   arguments change the unit is what comparing what lowerings publish finds, and which change the
   code is what comparing their code finds. Neither is a precondition for lowering a program
   correctly.
4. **A value parameter of the unit's own that can differ between its objects is a field of the
   object, whether or not its code reads it; one every object of a body holds alike is a constant
   the body states.** A reader reaching the design by name finds every parameter and reads its value
   as elaboration left it (LRM 37.28), so a parameter an instantiation may assign, and a local one
   written from such, is held by each object even where no code of the unit reads it. Where a value
   decides the class -- a width a type holds, a type -- the front end has settled it in each
   elaboration, and what is left of a parameter is a read the object answers from what it was built
   with (invariant 12). So a value that only steers what the code computes -- an initial value, a
   count, a flag, which generate blocks a construction builds -- forks neither the unit nor the
   code. A parameter an instance is handed is a declaration of its unit: the construction hands, in
   the order the unit declares them, whether the instantiation assigned it and the value it
   assigned, and where it assigned none the unit evaluates the default its declaration states in its
   own scope (LRM 23.10.2.2, 6.20.1). A local parameter written from such a value, or a specparam
   (LRM 6.20.5), is worked out when the object is built, and a function it calls runs as the
   constant function call it is (LRM 13.4.3), acting on nothing but its value ([`mir.md`](mir.md)).
   A parameter given `$` represents no value (LRM 6.20.2.1), so no object is handed it or works it
   out: that it is `$` is what the code is compiled for, and an instance given `$` and one given a
   number are of two units. A build optimized above the lowest level also reads, as its value, a
   parameter every copy of whose declaration holds one value across the unit's lowerings and the
   blocks of each, as an optimizer propagates an argument every caller passes alike: each lowering
   compiles its own value, so the unit's lowerings come out as many bodies as before, and the
   parameter is still declared and handed, so what the unit publishes does not move. The price is
   that a body then depends on what every instance of its unit is handed, which the lowest level
   does not pay ([`compiling_a_design.md`](compiling_a_design.md)). A parameter of another instance
   -- through an interface port, by a hierarchical name, or of the unit enclosing a design element
   declared inside it (LRM 23.4) -- is no field of this object. A body reads it as the constant
   elaboration settled it to, wherever it reads it, as a C++ template reads a template argument of
   another class, so lowerings reaching instances that settled it differently are two bodies, as
   `M<Bus<3>>` and `M<Bus<5>>` are. Its value is that instance's, computed by that instance's
   construction, which this object's construction may run before, and whether that instance's
   objects hold it is its own lowering's choice and never reaches the reader.
5. **A lowering is one elaborated body the frontend did not share, lowered once for the instance it
   was elaborated for under that instance's environment.** Nothing is worked out before lowering to
   say that two instances may share one lowering: which bodies exist is the frontend's answer, and
   which of them come out as one code is the comparison of what they lowered to. A construction
   table is stated per lowering, by its instance's hierarchical path.
6. **One unit compiles once per distinct body.** A unit is the lowerings whose declarations publish
   alike, and each distinct code they come out as is a body of it, found by comparing their HIR
   whole, and compiled once, shared by every lowering and instance it serves. Two lowerings whose
   code differs and reaches one digest are reported, never taken for one body, as two units are
   (invariant 10). Text a `bind` writes into an instance (LRM 23.11) -- the instance it inserts, the
   connections it writes and any net those declare implicitly (LRM 6.10) -- is code of the body it
   lands in, compared by what it states; where it lies is no part of the code, since the same
   directive text can stand at another place for each instance it binds, and each object is handed
   where its own lies through its construction table, as it is handed its elaboration constants
   (invariant 12). Two instances served by one body are indistinguishable at compile time; two of
   one unit and different bodies are objects of one published class that a referrer cannot tell
   apart. What a body's code states of anything outside itself is what that thing published and
   where the source wrote it, never which body it compiled to: a reach leaving the reader's own
   scope, into a block or up to an enclosing scope, goes through the class that scope published, a
   subroutine of another scope is called through the slot its published class introduces, and which
   class and which body each child and block is belongs to the object's construction table. So two
   bodies that do the same thing state the same code. A class a structural scope declares is stated
   from the declaration alone, alike by every body that states it, and a body states the classes its
   objects are and build and none other; its code is the code of the scope body that compiled it, so
   two lowerings differing only there are two bodies ([`object_model.md`](object_model.md) invariant
   15).
7. **A unit's name is a function of its definition and what it publishes, and a body's of its unit
   and the code it states.** Neither depends on traversal order, instance enumeration, or which
   other units and bodies the design holds. A design element's unit is named by the definition and
   the digest of what it publishes, whether or not the design holds another unit of it, since
   whether it does is a fact about the rest of the design; a package, which is one unit wherever it
   is, by its name alone. A body is named by its unit's name and the digest of its code, so adding,
   dropping or reordering another body of the unit renames none. The code is digested reading every
   class and declaration it reaches by its key and every type by what it is, never by where the
   unit's pools placed them, as rustc hashes a definition by its path and a type by its structure;
   what is numbered in an order no other unit or body can move -- an expression or a statement of
   the unit's own text, a member of a record another unit published -- is read by that number. A
   kind of identity is read by its number only where its declaration says the number holds still,
   and a kind given no reading cannot be named over, so no number is read for want of a reading. So
   a body whose code did not change keeps its name when the content of what it reads changes, which
   the compile reading that content still sees. Within one unit and one build, what the name leaves
   out -- the identifier a local was declared under, the place a pool gave a type -- is determined
   by what the name keeps and the unit's fixed environment, so two lowerings of one name state one
   code, and two that do not are reported (invariant 6). The design root is one body, named as its
   unit. A lowering is named by its instance's hierarchical path, inside one run.
8. **A lowering is read from the body elaborated for it, and from nothing else.** What the design
   fixed for an instance -- what its parent wrote, what was written elsewhere that reaches it or an
   instance below it (LRM 23.10.1, 23.11, 33.4), where each hierarchical name written in it or below
   it lands once it leaves (LRM 23.8) -- is what the frontend elaborated its body under, and is what
   makes it share no body with an instance it differs from in any of them. Instances handed
   different constructor inputs may build different blocks, since those inputs decide which
   alternative of a conditional generate stands, and an alternative not selected is not elaborated
   (LRM 27.5); each is lowered from what it built, and which blocks stand where is the
   construction's. How many blocks a loop counts out is nobody's argument: the constructor runs the
   loop.
9. **A unit's name is settled before any body is lowered, and every party carries it alike.** A unit
   is a function of what every lowering publishes, all of which exists before any unit's later
   stages run, so the parent naming a child's unit and the child's own artifact carry one name with
   no table between them -- which is what lets units compile in any order and in isolation after
   that point. No unit's name reads the name of a scope it holds (invariant 10), so nothing orders
   the naming down the hierarchy. The comparison of what is published is what decides whether two
   lowerings are one unit, and a name that no longer tells two units apart is a defect in the
   naming, not a second definition of the unit.
10. **What is published is compared with every scope it holds written by its name and dimensions,
    and every other instance it reaches by where that one stands.** A scope the lowering holds -- a
    child instance, an instance array, a generate construct, an interface port -- is written by its
    name and its dimensions, never by which class each object of it turns out to be: that is a fact
    of how the object is built (invariant 6), and a reader reaching into a held object views it as
    the class its own environment says it is, as javac erases a field typed by a type variable to
    its bound and casts where the use knows the argument. So an edit to what a child publishes
    renames the child's unit and no holder's. Where a name in its code lands is no part of it, since
    no referrer compiles against code; an instance outside it that a type it publishes reaches is
    written by its place among those its environment reaches, so two lowerings reaching different
    instances of one class read alike, and the unit of each such instance is added to the name once
    it is known. A generate block is a class of its own, named by its unit, its construct's path and
    the digest of what the block declares, a path inside the block written from the block and one
    reaching a block around it by how far out that block stands, so blocks of a loop that declare
    alike are one class whatever their index, and a lowering that builds another alternative adds a
    class and renames none. A unit is of one definition, so two cells of one name in two libraries
    (LRM 33.2.1) are two whatever they publish, and two different writings reaching one digest are
    reported, never taken for one unit.
11. **A definition, a value and a type are spelled by what is stable about each, and a name is
    folded from that spelling once.** A definition is its cell as a person writes one -- `cell` in
    the default library, `library.cell` in any other -- and a design element declared inside another
    is named in the one declaring it, `Outer::Inner` (LRM 33.2.1, 23.4). A value is spelled so that
    its end can be seen: a real by its bits in fixed-length hexadecimal, a string by its length and
    its text, an aggregate by its elements between brackets, an integral by its width, signedness
    and every bit, unknowns included. A type is spelled by its declaration where the source declares
    it -- a class, an enumeration, a structure or a union, packed or not (LRM 8.3, 6.22.1) -- and by
    its form where it is built in or built of other types; which instance elaborated the declaration
    is no part of it. The spelling is this compiler's own, so the frontend's hash or rendering of a
    type, which folds addresses and numbers types in the order it made them, never enters a name. A
    specialization of a generic class is spelled the same way, so two specializations of a package's
    or a `$unit` scope's generic differing only in the instances their parameters' types belong to
    are one name, with one addition: where each such instance stands among those the specialization
    reaches, counting repeats, since which of its types are the same type is what its code can
    compare (LRM 6.23). Specializations spelled alike are lowered once, and which of them is lowered
    is settled by its instances' hierarchical paths rather than by where the frontend allocated it,
    so every compilation of the design lowers the same one; the instances are applied as the run
    makes each type ([`object_model.md`](object_model.md) invariant 14). That spelling names the
    specialization and never the artifact: which unit and which body it is are found as any
    lowering's are (invariant 13).
12. **What a body states is lowered as the expression the source wrote, never as the answer the
    front end settled, whether or not the standard requires a constant there.** A clause requiring a
    constant expression says the value is known before the program runs, a fact about the source,
    not that the artifact has to hold it; and a value read at lowering is compiled in, so two
    elaborations that settled it differently become two bodies. Whether a value belongs to the class
    is one question: would a different value be a different class, or the same class holding a
    different value? A value deciding which members, types or instantiated units exist is the
    class's; one that ends up as a number a field holds, a count a loop runs to or an index a query
    names is supplied at construction. Which it is follows from what the artifact does with the
    value, read from whoever owns its representation -- a declared width sits in a type, so
    [`lir.md`](lir.md) answers for it -- never from how important the value sounds. The rule reaches
    what a body states and not the declaration surface: a unit's header and a type declaration are
    elaborated once per parameterization, which is already an artifact of its own, so reading their
    settled value costs no second one. Nor does it reach a name of another instance's parameter,
    which invariant 4 settles. Evaluating an expression the source wrote is an optimization, which
    belongs after the shape is fixed. Where the frontend settles an answer the source writes no
    expression for -- the range of a value with no range of its own, as it types the value for each
    instance (LRM 7.4.5, 11.5.1) -- the answer is read, and the body reads it as an elaboration
    constant, a value the object's construction table supplies as it supplies which body each child
    is, never compiled in, so code that states alike still compares alike.
13. **A specialization of a generic class owns an identity and data; the code is a body's, and what
    an argument changes reaches that code as data wherever the code does the same with it.** Every
    specialization is a type of its own (LRM 8.25), with a run-time class of its own
    ([`object_model.md`](object_model.md) invariant 14), and every free-standing one is lowered to
    HIR. They are then grouped as every lowering is: one unit where what they publish reads alike,
    one body where their HIR is equal (invariant 6). Nothing asks which argument is a class or which
    parameter the text uses (invariant 3). What makes the comparison find them equal is what HIR
    states of a thing another unit declares, which follows what the code relies on of it, as C++
    tells an incomplete type from a complete one:
    - A class the code only holds handles to is stated by its position among such classes, since a
      handle is alike whatever class it is of (LRM 8.4). What a unit publishes states it the same
      way, by where it first appears.
    - A class it creates an object of or casts to, a static method or a constructor it calls, a
      static property it names and a value parameter it reads are each stated by a position among
      those this specialization resolves, with what the code relies on beside it -- a prototype, a
      type. The run-time class the code runs for holds the thing itself at that position, as a
      shared generic's dictionary does in CoreCLR and Go.
    - Where the code relies on how the class is laid out or dispatches -- it extends it, reaches a
      property of it, calls a virtual method it introduced -- the class is stated by its name.

    So a width, a member's position or a base is in the code, and arguments that differ there are
    two bodies: a lost share, never a wrong answer. Two arguments that are one class and two that
    are two classes state different positions, and stay apart as they must where the code compares
    its types (LRM 6.23). A value parameter every specialization of the unit holds alike is compiled
    as its value in an optimized build, by invariant 4's rule for an object's. A referrer cannot see
    which body a specialization came out as: a call of a method that is not virtual, from outside
    the body, goes through the specialization, and one inside the body is direct. What each
    specialization resolves is written by the design's root, which already states which body each
    object is of, so one specialization more recompiles no body that others share.

## Boundary to Adjacent Layers

- [`compilation_unit_model.md`](compilation_unit_model.md) defines the compilation unit. This doc
  defines which lowerings are one unit and which one body.
- [`incremental_build.md`](incremental_build.md) uses unit and body names as cache keys. The rules
  in this doc are upstream of incremental reuse.
- HIR is per lowering, and every layer after it per body, never per instance. See the individual IR
  docs for how each manifests in HIR, MIR, and LIR.

## Forbidden Shapes

The test each answers to: does it make artifacts follow instances ([`north_star.md`](north_star.md)
invariant 2), make correctness rest on sharing (its invariant 3), or make two units agree through
something other than computing the same function (its invariant 5)?

- A unit keyed on a parameter's value where the value changes nothing the unit publishes. It fails
  [`north_star.md`](north_star.md) invariant 2: a value that follows the instance -- a loop handing
  each child its index -- makes units follow instances.
- In the optimized steady state, leaving every lowering as its own unit without comparing what the
  lowerings publish. It fails [`north_star.md`](north_star.md) invariant 2; the concrete baseline of
  invariant 1 does exactly this and is correct, and the sharing optimization must not stop there.
- A unit or body name derived from instance path, instance ordinal, instance enumeration, or the
  order bodies come out in. It fails invariant 9: the child's artifact and every parent must compute
  one name without a table; and a name that moves when another unit or body appears makes a build
  remake what did not change ([`north_star.md`](north_star.md) invariant 4). A lowering, which never
  crosses a run, is named by its instance's path (invariant 7).
- A second answer, beside the frontend's record, to which elaborations are alike: a key worked out
  before lowering that says two instances may share one lowering, or a lowering of an instance the
  frontend left pointing at another's body through its own body, to check the frontend. It fails
  [`north_star.md`](north_star.md)'s Forbidden Shapes, which read that record as given; such a key
  was kept right one field at a time, and each miss had an instance run another's code with no
  error.
- Predicting before lowering which parameters a declaration or a body relies on. It fails invariant
  3: the prediction is a list of how SystemVerilog lets a value reach a class, which has no end, and
  each miss is a wrong program rather than a lost share.
- Deciding by the kind of an argument that specializations share code, as a compiler does whose
  generics are checked against a constraint. It fails [`north_star.md`](north_star.md) invariant 3:
  SystemVerilog checks each specialization's text against its own argument (LRM 8.25), so `obj.a`
  may name members at two places of two classes, and only comparing the code says it is equal.
- A shared body, or anything compiled with it, holding a list of the specializations it serves. It
  fails [`north_star.md`](north_star.md) invariant 4: one specialization more would rebuild it.
- Leaving it to the linker or the optimizer to fold bodies that came out equal. It fails
  [`north_star.md`](north_star.md) invariant 1: each copy is still lowered and compiled, and copies
  that name different classes do not fold.
- Compiling, for one lowering, a body elaborated for an instance outside it. It fails invariant 8:
  that body states different types at the same positions.
- A lowering compiling into a body an answer the frontend folded, other than the value of another
  instance's parameter (invariant 4). It fails invariants 6 and 12: equal code would compare unequal
  between instances that fold differently. An answer the source writes no expression for reaches a
  body only as an elaboration constant (invariant 12). An index the frontend builds into such a
  value is moved into the value's own numbering, where it is one number in every object, and is
  compiled as that number.
- Reading a settled value wherever the standard requires a constant, citing the clause. It fails
  [`north_star.md`](north_star.md) invariant 2: a position the standard fixes can still differ
  between elaborations, and the clause says the value is known, not where it belongs.
- An identity stored as the name it renders to, so that two applications are told apart by comparing
  renderings. It fails invariant 11: a name drops whatever the target it is written for recovers by
  other means, while an identity may drop nothing, and where the two are one value the day they
  disagree is silent.
- A shared table, registry, or ordinal that both a unit and its instantiator consult to agree on
  which unit is meant. It fails [`north_star.md`](north_star.md) invariant 5: agreement comes from
  computing the same function, never from reading the same table.
- Two bodies taken as one on a digest alone. It fails [`north_star.md`](north_star.md) invariant 3:
  bodies that differ become one wherever the digest misses a field or collides.
- Forking a unit or a body per instance, or allowing instance count to drive the number of
  artifacts. It fails [`north_star.md`](north_star.md) invariant 2.
- Rejecting a program because two lowerings cannot be shown alike. It fails
  [`north_star.md`](north_star.md) invariant 3: the correct fallback is concrete artifacts.

## Notes / Examples

`parameter int W = 8` used as `logic [W-1:0] data`: W changes the packed width of what the unit
publishes. Instances with different W values belong to different units.

`parameter int INIT = 0` used only as the initial value of a register: INIT changes neither what is
published nor the code. Instances with different INIT values are two lowerings of one unit that come
out as one body, each object handed its own value.

`parameter int N` controlling a `generate for` that instantiates N children: the compiled
constructor loops N times, producing N child objects. Neither what the unit publishes nor its code
depends on N, so the unit compiles once for any N that builds blocks of the same kinds.

`Leaf #(.K(i)) u` inside `for (genvar i = 0; i < 256; i++)`, where `K` is read only as a value: the
256 children are one unit and one body, each object handed its own `K`, and the loop's blocks are
one class and one body. Where `K` instead sizes a port, each value publishes differently and is a
unit of its own.

`Box #(.Width(100))` twice, with `localparam int W = Width / 25` bounding a loop: every object of
the unit holds `W` as 4, so an optimized build compiles the loop's bound as 4 and the loop unrolls,
while each object still holds `Width` and `W` as at the lowest level. `INIT` above, handed 0 to one
instance and 1 to another, differs between the objects of its unit and is read from each at every
level.

`parameter type T = int` substituting a type parameter: T changes emitted types and operations, so a
module handed distinct types is distinct units. "Distinct" follows the language: a built-in type, or
one built out of others, is told apart by its form, and a type the source declares -- a class, an
enumeration, a structure or a union, packed or not -- by its declaration (LRM 6.22.1, 8.3), so two
declared alike are two. Which instance of a design element a declaration was elaborated for is no
part of it: the children every instance of a module hands a type the module declares are one unit
and, where their code comes out alike, one body, whether or not the frontend found them alike.

`lib::Pair #(p.narrow_e, p.narrow_e)` and `lib::Pair #(p.narrow_e, other.narrow_e)`, named in a
module whose two ports are bound to two instances of one interface: both spell `Pair` on that
interface's `narrow_e` twice, and they differ in where their instances stand -- the first reaches
one instance twice, the second two instances once each -- so they are two units -- as they must be
where `type(A) == type(B)` sizes a member. `lib::Pair #(p.narrow_e, p.narrow_e)` named by two
instances whose ports are bound to different interface instances is one unit and one body, and two
run-time classes.

`Registry #(A, "a")` and `Registry #(B, "b")` of `class Registry #(type T = Base, string N = "")`,
whose `create` does `T made = new; return made;` and prints `N`: one unit, one body and two run-time
classes, each holding the class its `T` is, that class's constructor and its own `N`. Where `T`
extends `Base` in both and `create` also reads a property of `Base`, they are still one body; where
it reads a property `T` itself declares, `A` and `B` are named and there are two.
