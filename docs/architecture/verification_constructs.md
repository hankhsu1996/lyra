# Verification Constructs

A testbench drives and samples a design through clocking blocks (LRM 14), measures what it reached
through covergroups (LRM 19), and chooses stimulus under constraints (LRM 18). Each of the three is
carried out by what the layers already state and a library, never by a node or a runtime type of its
own: a clocking block is variables, events, executions and placements of the scope declaring it; a
covergroup is a class the step to MIR writes over a coverage library written in SystemVerilog; a
constraint is code describing a problem to a solver in the runtime. Below MIR nothing is any of the
three. What each means depends on values only the running program has -- a skew is an instance's
parameter, a bin may be computed from a queue at `new`, a constraint reads the variables it does not
choose -- and both backends translate one MIR without deciding anything
([backend_contract.md](backend_contract.md)), so a node for any of them would make a backend decide
how it is carried out.

Where a construct's work is placed in a time slot -- a placement naming a region outright, the end
of a pass, the order executions woken at one occurrence run in, a sample taken under `strobe` -- is
[scheduling.md](scheduling.md)'s; the sampled value a `#1step` input reads is
[assertions.md](assertions.md)'s; an object's generator and random stability are
[runtime_model.md](runtime_model.md)'s; and the disputed texts each construct met are ruled on in
[language_conformance.md](language_conformance.md).

## A clocking block is storage of its scope and an observer of its clock

A clocking block is used in four ways -- an input is read and waited on, the block's event is waited
on, a cycle delay counts the block's events, an output is driven -- from the scope declaring it, a
unit holding an interface port to it, and a class holding a virtual interface to it (LRM 14.9,
25.9). Each use has to mean the same wherever it is written, while what the block is, its signals
and its skews, is known only to the unit declaring it. LRM 14.7 makes the block "both a declaration
and an instance of that declaration ... one copy is created for each instance of the block
containing the declaration", of static lifetime; nothing names it as a value, and a clockvar is a
variable of the block whose initializer is the signal it names.

**The block is what the source wrote, held by its scope.** The scope declares it as its clocking
event and its clockvars, each with its signal and its skew per direction as written or as LRM 14.3
defaults it, and the variables the standard gives the block: each input's sample, which a read reads
and `@(cb.x)` waits on (LRM 14.13, 14.15), the event the block's name stands for (LRM 14.10), and
for each output the variable inside the block holding what the block drives onto its signal, which
every drive writes (LRM 14.16). These are declarations rather than storage a lowering adds, because
a use in any unit names them as it names a variable and the standard defines each. Nothing a
lowering invents to carry the block out -- what counts its occurrences, what keeps a skewed input's
copy, what lands a drive, what puts a variable output's value onto its variable -- is part of the
declaration. A net output is the one exception the standard writes: its net is driven "as if by a
continuous assignment from" its variable (LRM 14.16), so the declaration names that variable's read
and what it watches, as a continuous assignment states its own, and the driver built from it is the
lowering's.

**Sampling is an execution of the scope woken inside each occurrence of the clocking event.** It
counts the occurrence, samples every input, and places the trigger of the block's event into that
time step's Observed region (LRM 14.10). The samples change before the block's event, as the event
is processed (LRM 14.13), except one skewed by `#0`, which LRM 14.4 places in the Observed region,
ahead of the trigger. So a process woken by a sample changing before that region, waiting on the
block from there, is reached by the event of that same time step, and one a `#0` sample wakes runs
after it. Running inside the occurrence means anything the occurrence wakes sees it counted, which
is what gives "the event of its own time step" one answer. It belongs to no lineage (LRM 9.6.1).

**Each skew reads from the earliest moment that knows the answer.** A `#1step` input is the signal
over its leaves' sampled values, settled before the time step began, so it is stored as the event is
processed. A delay -- `#0`, the delay of none, among them -- is a copy of the signal kept that far
behind it: an execution of the scope following every change of what the signal reads lands each
value in the Active region of the slot the delay names. The sample is a deferred effect of the
event's slot, in that same Active region, placed behind every update of the copy for the slot,
whichever region the event came in -- a blocking write's, a nonblocking one's, a program's, a
foreign callback's in Pre-Active -- and whichever region set the scope's code runs in; or, for a
skew of no step, read and rounded as a delay control's amount is, in the Observed region. Which of
the two is the lowering's to say, from the steps the run counts the skew as, so the run's placements
stay ones naming a region outright. A delay sample a program's event takes is changed only once the
active set runs again, which a program reading it without waiting on the block races with (LRM
14.13). No reader at the event can know what the signal was before it, and a skew "can be specified
as a parameter" (LRM 14.4), so its value is the instance's and no compile-time test of it is made.

**A drive is landed by the scope declaring its block, on the instance its target is reached on.** It
never blocks the statement (LRM 14.16): it reads its value, its target's selects, its count of
cycles and the instance it reaches where it is reached, and hands the write to an execution of no
lineage. Through a virtual interface the drive names the member access of its target whose instance
the landing is made on, so one evaluation serves both. The execution calls the declaring scope's
landing of the output, a task taking the count: it waits for the occurrence the drive matures at --
`n` on, or the next where `n` is none and its time step has had no occurrence yet -- and from that
occurrence for the skew, returning in the Re-NBA region of the slot the skew names, a skew of none
being that occurrence's own slot. Executions stopped at one event control are woken in the order
they stopped there, so drives of one block maturing together land in the order they were made. `##n`
is the same count over the block's event (LRM 14.11). "When the same variable is an output from
multiple clocking blocks, the last drive determines the value of the variable" (LRM 14.16.2), so
drives of different blocks maturing in one pass land in the order they were made too. Ordering them
so is not yet implemented: they land in the order the blocks' clocking events wake them.

**An output onto nets drives them from its variable, and an output onto a variable takes the last
value of each pass.** A net output's driver is the continuous assignment LRM 14.16 names, driving
`(strong1, strong0)` and `'z` until the first drive, and it runs once after the pass, so it reads
only what the pass's drives left. Every output onto one variable, of one block or several, shares
one driving variable, put onto the signal once each Re-NBA pass that drives it has run: the first
drive of the pass to land keeps an effect for the end of the pass, which sets the driving variable
to what the signal holds then, lets the waiting drives write it in the order they landed, and writes
the signal once from it. So only the last value each part was given reaches the variable, a value
the pass took back is no change, a part no drive wrote keeps what the signal had, and the drive
landing last sets each part, as "the value most recently assigned by either clocking block" asks
(LRM 14.16.2). Each pass commits by itself, so an output still changes once per pass, since Re-NBA
may run more than once in a time step.

**What another unit reaches is published, and what carries it out is not.** A block publishes its
event, its inputs' samples and its net outputs' driving variables as members under the block, the
driving variable outputs onto one variable share as a member of the scope named after that variable,
and each output's landing as a callable whose body the declaring unit writes. The names of what the
standard keeps invisible to user code -- the block's event, the driving variables, the landings --
each carry a space, which no identifier can, so name lookup in the language finds none of them. The
count of occurrences, the copies and what a variable output commits by are fields the declaring unit
adds after its published fields and nothing names, so how a skew or a commit is carried out moves
nothing a referrer compiled against ([emission_model.md](emission_model.md)).

**The runtime learns no clocking block.** It has placements naming a region outright, the end of the
running pass as a placement, and a start kind for an execution of a scope woken at an occurrence
([scheduling.md](scheduling.md)); everything else is variables, events, closures, waits and
executions MIR already states.

## A covergroup is a class over a coverage library

A covergroup (LRM 19) is a user-defined type whose instances count, at each sample, which of the
value sets and value sequences it declares the sampled values fall in, and answer coverage for an
instance, for the type and for the run (LRM 19.11). Its bins may be computed from its arguments and
from queues the design builds, so they are known only when an instance is made (LRM 19.3, 19.5.1.2),
and what an instance counted outlives it: a type's coverage covers every instance ever made, and a
database written at the end of the run holds it (LRM 19.9).

**A covergroup is a class the compiler writes from its declaration, over a coverage library written
in SystemVerilog.** What depends on the declaration -- which expressions are evaluated, when, and
over which bins -- is code of the covergroup's own class: its constructor evaluates the arguments,
the options and every bin's values and hands them to the library; its `sample` evaluates each
coverpoint's guard and expression and hands the values over; its built-in methods call the library.
What does not -- distributing values into bins, matching a value or a sequence, the cross product,
the arithmetic of LRM 19.11, naming bins, keeping what was counted -- is the library, written in
SystemVerilog as `std`'s classes are, and read into a compilation as a compilation-unit scope of its
own only where the design asks for coverage, by declaring a covergroup or calling a coverage
function. A design asking for none compiles nothing of it and depends on nothing of it, as clang's
driver adds its profile runtime to a link only where the invocation asks for profiling.

**HIR holds the covergroup as the source declares it, and the class is written in the step to MIR.**
A layer writes a construct as a class where its own language can say the result: clang writes a
lambda's closure class in Sema because C++ has a reference member, while rustc builds a coroutine's
state machine as a MIR transform because its surface language cannot say one. The covergroup's class
needs what SystemVerilog cannot say -- a property naming another variable's storage, an execution no
process owns, code added to another declaration's blocks -- so it is written where it can be, by one
lowering of the declaration, and each use (`new`, a built-in method, an option) is lowered where it
stands to the class's construction or a call. A unit naming a covergroup of another unit reads what
that unit published of it -- its formals, its items with their value types, the method of the class
embedding it that makes it, the covergroup it extends and the instance it belongs to -- and lays the
class out by the same function the declaring unit lays its own out with, from that same published
form.

**Bin membership is data built at `new`, and matching is a library operation over it.** The data
grows with the text that gave it, never with the number of values it stands for: an integral
coverpoint holds a set of values as pieces, each the values between two bounds whose known bits are
fixed -- a range knows none, and a wildcard value knows the bits it compares (LRM 19.5.4). Removing
ignored and illegal values, cutting a fixed array into its bins, a cross's `intersect` and removing
excluded sequences (LRM 19.5.5, 19.5.6) each work on pieces and give pieces, as rustc's pattern
analysis splits integer ranges rather than listing their values, so making a bin never costs the
number of values it holds; only what the standard defines per value -- a bin per value, a `with`
filter, a bin per sequence -- lists them. A bin's values are handed to the coverpoint's library
object one range list element at a time; a `with` filter is a compiled loop over the values the
library lists, and a cross's over each candidate tuple. The library takes no callable. The variables
a filter declares for its value -- `item`, or one per crossed coverpoint -- are the filter's own,
bound for every candidate whether or not its expression reads them, as a lambda's parameters are,
and the front end states them on the filter. A coverpoint of an integral expression is the library's
integral coverpoint specialized at the coverpoint's type (LRM 19.5.7), and a real one is the real
coverpoint. Which of a listed value or range that type holds is the library's to decide, in one
place for a constant, an argument and a queue's element alike, so each value of an integral
coverpoint reaches it uncast, as the bits and the signedness of the type it is written in: a cast
loses the very bits the clause compares.

**The record outlives the instance, and the options are fields of it.** The library keeps each
instance's record, items and counts, and each type's record with every instance ever made of it. A
covergroup is a user-defined type (LRM 19.3), and one declared inside an instance of the design
hierarchy is a type of that instance (LRM 6.22), so its type record, which `get_coverage()` reads
and the database names, is the instance's, named by the covergroup's hierarchical name (LRM 23.6),
while the class it is written as is one for every instance; one a package or `$unit` declares is one
type. One a class embeds is a type of each run-time class of it ([object_model.md](object_model.md)
invariant 14), since each specialization declares its own (LRM 8.25), so the run-time class holds
the type record; two types whose names come out alike are told apart in the database by a number
after the name. The program reads and writes `option` and `type_option` as variables of the
library's structure for them (LRM 19.10), in place. A member the source names is the library
structure's member of that name, and the whole is a value of that structure wherever the front end
declares its own with the same members, as it does under IEEE 1800-2023. A member the library does
not declare, which a tolerant reading accepts and gives no meaning, sets nothing where the
covergroup's declaration sets it and is refused where it is read.

**A clocking event samples inside its occurrence.** LRM 19.3 samples "the instant the clocking event
takes place, as if the process triggering the event were to call the built-in sample() method", as
many times as it occurs in a time step, so the execution waiting on the event is an observer run
inside the occurrence that woke it ([scheduling.md](scheduling.md)). It is started by `new` and
belongs to no process (LRM 9.6.1, 9.6.3 do not reach it). Under `strobe` the first occurrence of a
slot places one sample in the slot's Postponed region instead (LRM 19.7).

**A block event is triggered by the block's own code.** A named block, task, function or method a
covergroup samples at the beginning or end of (LRM 19.3) triggers an event of the covergroup's
before its first statement and after its last. A `return`, `break` or `continue` jumping out of the
block triggers the end of every block it leaves, innermost first and after a returned value is
evaluated, while a `disable`, a run-time error and the release of a process stopped when the run
ends leave the block without reaching its end. The lowering of a block states what its end owes, and
a jump runs what each scope it leaves owes, as clang pushes a normal cleanup for a scope and emits
it on every normal edge out of it. Where the block belongs to the scope declaring the covergroup,
the event is a cell the scope's instance keeps for the covergroup's type, so every instance of the
covergroup that instance holds samples and no other does; where a class embeds the covergroup and
the block is its method, the event is the record of the covergroup the object holds.

**A `ref` argument is a property naming storage elsewhere**, bound once as the object is constructed
and read through for every sample (LRM 19.3 reads it as a `const ref`). A body of the class that
reads the covergroup's arguments takes each into a variable of its own -- an input's value, and a
`ref` one's reference -- so a wait on one watches what it names as a wait watches any `ref` formal.

**A run that made an instance of a covergroup its build samples writes the database at its end**, to
the name `$set_coverage_db_name` gave or else `coverage.xml` in the working directory, in the XML
format of Accellera's Unified Coverage Interoperability Standard, which `$load_coverage_db` reads
(LRM 19.9). The writing is owed because the simulation is over, so it is a call held to run after
the final procedures ([scheduling.md](scheduling.md), How a run ends), and a run the tool could not
carry on writes none, its counts being no longer trustworthy. A covergroup in the source is itself
the request for coverage, as `-fprofile-instr-generate` is clang's, so the database is written
unasked.

**A build that skips covergroups runs as though each were stopped as it is made and never started**
(LRM 19.8; [project_model.md](project_model.md) says why a build may ask for that). HIR states such
a covergroup as never sampled and holds none of what only a sample evaluates -- the coverpoints'
expressions, every guard and the sampling event -- so nothing waits for the event, no block triggers
for it, and no past value is recorded for it, since each of those follows from an expression held.
`sample` is still called, because its arguments are evaluated as any call's are, and does nothing
with them. What `new` evaluates is the constructor's and stays, the bins included: a query counts
the bins defined (LRM 19.8). The one thing a stopped covergroup does that the build leaves out is
the database, since the build has withdrawn the request for coverage that the source makes, and one
holding nothing this run sampled would replace the file a run that did sample wrote.

**A covergroup extending another (LRM 19.4.1) is a class extending the other's class.** Each class
holds only what its own declaration adds. The first class of the lineage makes the instance's record
and starts the sampling, once; the record is of the object's own type, which a virtual method of the
lineage answers, since dispatch during construction reaches the object's class. An item replaces the
item of the same kind and name nearest it up the lineage, which then no longer counts, and which
items count is a fact of the type -- a derived covergroup and its base are separate types -- so the
type's record states it, and an item built for an instance asks its type. A replaced item is built
and sampled still, for the crosses over it. The base sets its options first and the extension its
own after; `sample` is virtual and the extension's samples the base's first. The embedding class
makes the covergroup through a virtual method of its own, which a class extending it overrides, so
the base's `new` makes the extension, and the variable the extending class declares is the base's,
with no storage of its own that its class's construction would reset (LRM 8.7).

**Every part of a covergroup is named by its declaration, settled where names are resolved.** A
coverpoint and a cross are named by the covergroup declaring them and their place there, and a bin
construct by its place in its coverpoint, counted from the front end's declaration so every unit
naming an item counts alike. Which item a derived one replaces is found once along the lineage, as
clang's Sema finds an overridden method. The library's members a covergroup's class calls are
resolved once, where the unit names the library, so a member left out is a build error rather than
an entry missing at run time. An item's name is what its report and the database print; the run is
handed an item's place and a bin construct's number, and finds by name only the bins of instances
merged (LRM 19.11.3) and what a database read back holds.

## A constraint describes a problem the runtime solves

LRM 18 makes `randomize()` choose values for a class's random variables, at random from the object's
own generator, so that every constraint in force holds -- uniformly over the assignments that do,
unless `solve ... before` orders them (LRM 18.5.9), and leaving every variable as it was where none
does (LRM 18.6.3). What is in force is decided while the program runs: a constraint reads the values
of variables it does not choose, `rand_mode()` and `constraint_mode()` switch variables and blocks
per object (LRM 18.8, 18.9), a call may list what it chooses or add constraints of its own (LRM
18.7, 18.11), and a random handle brings the object it reaches into the call (LRM 18.4). A class
extending another adds variables and blocks, often in another compilation unit, and a block of the
name of one it inherits replaces it (LRM 18.5.2).

**What a call promises is stated of constraints and not of solvers, so it can be read before a run
and checked without knowing how a call is answered.** No solver known meets LRM 18.5.9 for every
constraint within a bound (below), so the promise says where it is met:

- Whatever the constraints, the values a call gives meet every one of them, and it returns 0 only
  where no values do, or none beside a value the standard has chosen first, a cyclic variable's or a
  function's argument (LRM 18.4.2, 18.5.11). A call that cannot tell within its work stops the run
  and says so.
- A call that cannot give every solution its chance says so once for its place in the source.
- The forms of constraint below are drawn evenly, or by their weights, for 1 to 32 values of 8 to 64
  bits, whatever state they read, with a sixteenth of the default node budget as with all of it,
  which leaves room for what else a call asks. What that takes is bounded too: a draw's work follows
  the bits it draws, and finding what a call chooses from, its weights' items too, takes at most a
  sixteenth of what one question may plan on, since a call that is right and slow stops a testbench
  as surely as one that is not even.
- Up to three ordinary relations over the same values, 8 or 32 of 8 or 32 bits, are promised the
  same together, since a class is written from a few and no list of forms holds how they meet. The
  ordinary ones are ranges, an order, a most by which each may pass the one before, unlikeness to
  the one before or to all, a total, a multiple, a count of set bits, weights, a limit, a bound or a
  product with a second value, what a kind of each value or a mode of them all implies, and an
  ordering of any of those before what it is tied to.
- The exceptions are the sizes the tests record ([testing_strategy.md](testing_strategy.md)), and at
  such a size whatever holds a mixture recorded there. A constraint of no listed form and no such
  mixture is promised the first two and no more.

| What the listed forms relate      | How                                                                                                                                                                                                                                        |
| --------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| Each value by itself              | in some ranges                                                                                                                                                                                                                             |
| Values one after another          | in order, strictly or not; unlike the one before; within a distance of the one before; copied from an earlier one                                                                                                                          |
| All of the values                 | unlike each other, from many numbers or from few; regions of memory apart, in order or in any                                                                                                                                              |
| A total                           | equal to a number, under one, around a wrap, with weights; of products; of conditions, as a count                                                                                                                                          |
| A product, a remainder, a shift   | under a limit, whole or at the operands' width, each pair its own or one factor shared; by a constant or a chosen divisor                                                                                                                  |
| Bits                              | how many are set, one alone, a parity, a mask, a field of a word                                                                                                                                                                           |
| A choice                          | of a mode, an element or a position, and what follows from it                                                                                                                                                                              |
| Weights, an ordering, preferences | a distribution on each value or beside a total, a mode ordered before what follows it, a soft constraint                                                                                                                                   |
| A start and a length              | a multiple as the start, and an end under a limit; a start aligned by a chosen power of two, and no page crossed                                                                                                                           |
| Two of these over the same values | an order or unlikeness with a total or with ranges; a total with set bits, a multiple, a product or another total; weights with an order; a mode that says which of two holds; a pair one of which asks nothing new; a pair no values meet |

What a design asks that is on no such list is what a run's statistics are read for: they name the
kinds of constraint drawn, by their widths and operations, and how many draws of each were not even
([scheduling.md](scheduling.md)).

**A constraint is code that describes a problem to a solver in the runtime, as a C++ program using a
constraint library writes it; MIR has no node for a constraint or a random variable.** Every system
that randomizes under constraints makes the description at run time, by code, from the run's state,
which is the part the standard forces; clang and rustc have no construct for one, since a solver is
a library.

- **A call is a runtime object the code describes its problem to.** A variable enters it through a
  reference to its storage, so a random variable is the storage it names and an object reached twice
  is one variable; a value a constraint reads that names no storage enters as a constant; each
  operation is a call answering a term, and each constraint a requirement or a preference on one.
  The call alone holds what is of the run -- storage, objects, arrays to resize, cycles, the
  generator -- and what it is told of the problem names none of it (below). A random variable is
  walked by its own type's code: the call begins a walk on the variable's reference, an array type's
  body names the array to the problem -- one whose size the program chooses before its elements (LRM
  18.4), with its type's own body making it a count long -- then enters each element at its
  position, or each entry of an associative array at its index, by a reference formed from the
  array's as a write through it would form one, and a structure type's body enters each member its
  type declares random, except, in a walk that reaches only the objects handles name, a member that
  can hold no handle. So the runtime is handed references, positions and indices and never a type to
  walk, and a write the solver makes is told at the element it wrote.
- **An expression in a constraint means what it means anywhere else (LRM 18.3), so it has one
  lowering, and the constraint carries out the operations that lowering states.** Which operations
  an operator, a conditional, a conversion, a concatenation, a replication, a streaming
  concatenation, an assignment pattern or a set membership is -- each operand sized and signed by
  clause 11, each conversion of the kind the front end states, and which operands are evaluated only
  where another leaves them in question -- is stated once, by the lowering a program's expression
  has; a program carries each operation out as MIR, a constraint as a term of its problem, as LLVM's
  `IRBuilder` emits an instruction or folds it through the same call. A subexpression that reads no
  random variable is a value of the program, so the program evaluates it before any of this and it
  enters as a constant. So is an operation reading a value the solver does not hold -- characters, a
  handle, an unpacked aggregate -- since what the solver solves is over integral and real values
  (LRM 18.3): the program computes it where the constraint is stated, after the random variables it
  reads are chosen, as it computes the answer of a function the program declares (LRM 18.5.11). A
  built-in function whose value the standard gives wholly by that of its integral argument -- a
  count of bits, `$clog2`, a step through an enumeration -- is such an operation as an operator is,
  a term like any other, since choosing its argument first would fail calls that have an answer (the
  ruling is in [language_conformance.md](language_conformance.md)). A condition is read for its
  truth alone -- an operand of `&&`, `||` and `->`, the condition of `?:`, a guard, and a constraint
  held of its own -- so each is a term whatever its type, one of a value the solver does not hold
  entering as the truth the program computes of it (where the standard allows no such operand,
  [language_conformance.md](language_conformance.md) holds the ruling); and a set membership asks
  only of the value it matches, each item matching by its own kind. So the shared lowering meets a
  value of characters or of elements, or a null handle, only in a program, and builds it there; a
  constraint's forms are those of bits. A structure holds a chosen value only in a member declared
  random (LRM 18.4), so one with none is a value of the program. A name and a select reach their
  storage by the path a program's lowering gives them, and what only a constraint reads differently
  is whether that storage is a variable the solver chooses and which positions on the way the call
  chooses (next point); beside storage, it reads differently the elements of an array a set names
  and the bounds of a range a random variable decides; the bits a stream joins, each operand being
  its own; and the element a keyed pattern writes, which a program stores over the value it builds
  and a constraint, whose value has no storage, writes into the value itself, as clang's constant
  evaluator builds an initializer's value where its code generator emits stores. The rule a select's
  receiver numbers its parts by is the same rule in both, applied in the problem's arithmetic. The
  problem holds no real random variable, so a call that would choose one is refused before it
  chooses anything, and nothing waits on a real. An operation the problem has no term for -- a real
  value read from a variable, a relative tolerance range a random variable decides, a
  pattern-matching condition -- is refused in the constraint where the shared lowering meets it.
- **An operand reaches its part one way: by the place it names in HIR, from the value its selects
  begin from through each select, member, property and component of an interface on the way, as
  rustc's analyses read a place off its typed source tree.** The constraint only tells the place's
  parts apart: what the way begins from, which positions the call chooses, and where the frame
  already holds a value. The value the way begins from is storage a name declares, or a value
  computed -- a parameter's, what a function answers -- which is evaluated once where the constraint
  is stated and held, as clang materializes a temporary before a member of it is read, so every part
  of it the constraint reads is a part of that one value. Like a function's answer, it is a value
  the program computes, so the random variables it reads are chosen before the constraint reading a
  part of it (LRM 18.3, 18.5.11, below), and until they are, which part the way reaches, and whether
  it reaches one at all, is not known: a constraint reads an unknown value there, an ordering or a
  disable waits to learn what it names, and another computed value reads that one. An index is known
  or not by the same rule, so everything on the way to a part is asked in one place whether it is
  known. The part is a variable of the problem only where the whole way lies in storage a variable
  is (LRM 18.4); any other part, of a held value included, is read as it is now (LRM 18.3), whatever
  position it is selected at, so a position a random variable decides chooses among values the
  description holds. An unpacked array in a set stands for each of its singular elements, those of
  an array of arrays at any depth (LRM 11.4.13), as one a uniqueness constraint names stands for its
  leaf elements (LRM 18.5.4), so both are stated by one walk to those elements, each read as any
  other part is. The element a reduction's `with` clause names is the array's own element at the
  index the clause binds (LRM 7.12.4), so a way that begins at it begins at that element, and a part
  of it is a part of the array. A static property or method named through a value is the member
  itself, which the value's type fixes, as clang makes a member naming a static data member that
  declaration's lvalue and calls a static method directly. The value is still evaluated first, as
  clang evaluates such a base as an ignored expression, because evaluating it may meet an error that
  fails the call (LRM 18.5.12); it may itself be a null handle, since only a member that is not
  static needs an object (LRM 8.4).
- **A select at a position a random variable decides stands for the part the answer's position
  reaches**, as the element constraint of a constraint library does; LRM 18.4 and 18.5.7.1 list what
  an index may read without naming a random variable or forbidding one, and the ruling is in
  `language_conformance.md`. Its term is a choice, by the index's term, among the term at each
  position the selected value holds -- counted, or its keys visited, as a `foreach` visits them,
  while the description is stated -- and, at a position it does not hold, the term of what a read
  there gives, the element type's default, the array's own, or 0 for a character of a string (LRM
  6.16, 7.4.5, 7.8.6, 7.9.11). A member reached through a handle that is null at a position the call
  may take holds zero, as a position past the elements does, where the standard leaves the result of
  such an access to the tool (LRM 8.4; the ruling is in `language_conformance.md`), and so does a
  member of a tagged union whose tag, at such a position, names another (LRM 11.9); a position the
  index's type cannot hold is one it never takes. Each position's term is the same expression stated
  with the index standing for that position, so a size, a reduction, a member or a further select
  past the element is carried with it, and a name selecting at two such positions is a choice of
  choices, the one nearest its variable outermost. Whether the call chooses the index is known only
  as the description is stated, by the object's modes and the call's list, so the description asks
  the problem, and an index the call holds names the one part at its value. A `foreach` over an
  array at such a position iterates the array at the position the answer takes (LRM 18.5.7): its
  body is stated for each array some position reaches, under the condition that the answer takes
  that position. Which arrays those are is known as the call runs, so the body is written once, in a
  loop over them; for an associative array the last of them is the one its `default:` clause gives,
  stated under the condition that the answer takes no key the array holds (LRM 7.9.11). While the
  body is stated for one position the problem reads the index as that position, as a symbolic
  executor puts a value its path condition fixes in place of the expression (KLEE's constraint
  manager), so another array the body reads at the same index is read only there and one shorter
  elsewhere gives no error. An array whose indices its declaration fixes is iterated once, whatever
  the position.
- **A position the description holds names a part only where the selected value holds that
  position**, as a C++ program reads a map by looking a key up rather than by indexing it, which
  would add the entry. Elsewhere the select names no storage, so the constraint reads it as any read
  does -- the element type's default or the array's own, with the warning a read of an associative
  array gives (LRM 7.4.5, 7.8.6, 7.9.11) -- and the array is as it was, since only a write or a
  reference argument adds an entry (LRM 7.8.7). A `foreach` over what such a select names iterates
  the entry where the array holds it and a copy of what the read gives where it does not, one
  reference naming whichever it is, as a C++ `const` reference is bound to either operand of `?:`.
  Where the call chooses the array's size, which positions it holds is the answer's to say (a call
  of `randomize()`, below). Where it chooses the elements and not the size, their values exist only
  at the positions the array holds, so a read past them cannot be evaluated (LRM 18.5.12, below),
  and where it chooses the size too, neither can a read past the size inside a `foreach` over the
  array, where the size is state (LRM 18.5.7.1). Which positions a value holds is what a `foreach`
  over it would visit. A soft constraint, an ordering or a `disable soft` naming such a part names a
  run of no bits of the variable the array lies in, which only that variable named whole overlaps,
  and a computed value reads a variable only where the value holds its position. A name reached
  through a handle that is null names no part at all, the handle naming no object (LRM 8.4), so an
  ordering or a disable naming it does nothing; a member of a tagged union lying among a variable's
  bits names those bits whatever member the tag holds, since naming a place reads no tag (LRM 7.3.2,
  11.9), while a position it is selected at that cannot be evaluated fails the call as a
  constraint's error does (the ruling is in `language_conformance.md`). A position a function's
  argument reaches, a part-select's included, is read by the call as the argument is (LRM 18.5.11),
  and so is one a method call in the argument reaches the object or value it acts on by. What such a
  method reads of a string, an array or an object -- characters, keys, a length, the object's state
  -- is never a value the call chooses (LRM 18.4), so it reads them as they are; an operation over
  integral values, `$clog2` say, reads the bits of the value it is handed, which a random variable
  may be, so that value is read as an argument is.
- **What a constraint states is a term over whole values, or an evaluation error**, and the
  operators combine them as Figure 18-3 combines a guard's values (LRM 18.5.12): `&&`, `||`, `->`
  and `?:` whose deciding operand holds a value never look at the operand it makes irrelevant, and
  any other operator with an operand that is an error is that error. A term holds a value where the
  values its text names are held, or a held operand decides it, and is random otherwise. Arithmetic
  over a random variable is never worked out to tell, since the standard asks whether an expression
  "includes random variables": `x & 0` is random, and beside an error it fails the call. A part of a
  value joined from others reads only those it lies in, so a variable chosen in part is as held as
  the part named. A select is stated as the part it names, from a position held or chosen, and never
  as a shift, which is arithmetic over the whole value: `v[7:4]` reads those four bits, `v >> 4`
  reads `v`. At a position the description holds, a member read or a method called through a null
  handle, a member of a tagged union its tag does not name, and an element at a position a random
  array does not hold -- where the call does not choose the array's size, or inside a `foreach` over
  it -- is an evaluation error, placed where the source reads it. An element's value is read once
  the array's size is chosen (LRM 18.4), so where one operand of a deciding operator is an error and
  another reads an element of an array whose size is open, the size is chosen in a step first, as a
  `foreach`'s is, and the operator is asked then; a size the text names itself is a random variable
  like any other. An evaluation error a constraint needs fails the call and the run goes on, but for
  a component read through a null virtual interface, whose use the standard makes fatal wherever it
  stands (LRM 25.9), so that one ends the run.
- **A value a constraint reads before anything is solved is evaluated where the description is
  stated, and an evaluation that meets an error stops there**, as a Rust expression with `?` does:
  what consumes the value -- an operator, an index, a function's argument, the object a method acts
  on -- is never evaluated, and the constraint's term is the error. The right operand of `&&`, `||`
  or `->` is evaluated only where the left one does not decide the operation, an operand of `?:`
  only where its condition may select it, so neither where the condition has no value, and a
  condition of `&&&` only where those before it may all be true (LRM 12.6.2); whether an operand
  decides is asked of the problem as a guard is, so one reading a random variable decides nothing
  before the solve. An operand that decides `&&`, `||` or `->` decides it from either side even
  where the other is an error, by Figure 18-3 at every depth, the conjunction a hard constraint is
  split into included (the rulings are in `language_conformance.md`). Each handle the value reads
  through, and each tagged union whose member it reads, a function's argument and an operand nested
  in one included, is evaluated once and tested, and the read goes through the value tested. The
  random variables a computed value reads are found by its text, wherever in it they stand -- each
  random variable within a whole array or structure it names, an element once the array's size is
  chosen and a member where it is declared random -- through a value on the way that is computed
  once and read by the evaluation too, as clang binds an opaque value two readers share, so the
  variable chosen is the one read. A value that may meet an error, inside an operand of an operation
  that may leave it unevaluated, is not computed ahead, since the error may be none the constraint
  meets, so finding the variables reaches it again, as does naming the parts a soft constraint reads
  and the operands a decided operation leaves out, since a function in a constraint has no side
  effects and may run any number of times, at least once (LRM 18.5.11). A part that cannot be
  reached so is not read, and the constraint reading the value meets the error, if it reads it at
  all. A function's body runs as procedural code, which a constraint does not reach into. A guard --
  the condition of an implication or an `if` -- is asked of the problem as the description is
  stated, so the constraints under one that holds false are never stated and can generate no error,
  and those under one reading a random variable hold where it does. An error that reaches a
  constraint, hard or soft, or a guard is reported once and fails the call, which answers 0 and
  leaves every variable as it was (LRM 18.6.3); the run goes on.
- **Every class object starts with the part the runtime library declares for it**, holding the
  object's generator beside the modes every object keeps, and its class's definition states five
  bodies: declare the random variables, state the constraints, name the random objects its handles
  reach, and the two hooks. Each source class states the first three, doing what the class it
  extends does first by calling that body directly, whichever unit declares it, so a class of
  another unit can call its base's without knowing what the base declares. A constraint block is a
  virtual method of its class, called where its mode is on, so a block of the same name in an
  extension replaces it by the ordinary means. A class declaring `pre_randomize` or `post_randomize`
  overrides the hook with a call to it, which gives the hooks the standard describes as not virtual
  but reached as though they were (LRM 18.6.2). A class the library defines, a process, states none
  of the five, so randomizing one chooses nothing. A random variable is a tree of parts (LRM 18.4),
  and a part's mode and a `randc` part's cycle are kept for the variable the class declares and the
  path to the part within it, never for the part's storage, which moves when its array is resized.
  The path names a member of a structure by its place, an element by its position and an entry of an
  associative array by its index. A part is on as the nearest setting on its path says, and as the
  object's own mode says where none does; setting a part forgets every setting within it, so a
  structure switched off and one member switched on after leaves only that member on, and the
  object's `rand_mode()` forgets them all (LRM 18.8). A call of `randomize()` that makes an array
  hold fewer elements forgets the settings and cycles of the positions it no longer holds; an array
  the program itself makes shorter, and an entry it deletes, do not yet forget theirs, so a part
  later made at the same position or index takes them up. `rand_mode()` on a part walks from the
  declared variable to that part, entering each member, element and entry its selects name, as a
  declaration's walk enters each part it reaches.
- **A call of `randomize()` is a series of steps**, each stating the description whole -- the
  objects the call joins fixed first, `pre_randomize` run once on each, every object declaring its
  variables before any states a constraint, then the inline constraints -- and ending in what the
  problem answers next. A value the standard makes state to a constraint is chosen in a step of its
  own and held: a variable a function is handed, or any other value the program computes reads, with
  the size of an array it is an element of, chosen before it (LRM 18.5.11); and the size of an array
  a `foreach` or a reduction iterates over (LRM 18.5.7.1, 18.5.7.2). The computed value is a value
  of the problem, unknown until what it reads is held and computed only then, so the program never
  computes it from values the call has not chosen; and what it reads is ordered before each other
  random variable of a constraint reading it, the guard the constraint is under included, and before
  nothing else. So a step solves every constraint but one that reads a value still unknown or a
  variable such an order puts a step later, a value an iteration would read standing for any value.
  A variable no order names is solved with the step and drawn after it, which keeps the constraints
  tying it to an argument satisfiable; functions in a chain take a step each; and a constraint
  reading nothing but computed values is checked once they are known. What a step decides rests on
  nothing unknown: a distribution is weighed where every value it reads is known, a soft constraint
  is ordered by the condition of a disable naming it as by its own expression, and no array is grown
  while a value not known yet bears on its size. While a part of the description is not stated at
  all -- a name whose part is not known, an iteration waiting for a size -- it may turn out to bear
  on any variable, so the step holds only what that part waits for and what an order puts before it,
  a `randc` variable tied to it included (LRM 18.4.2), since what is held weighs what is drawn after
  it; a build tool that learns an edge as it runs holds back only the edge that names what is
  missing (Ninja's `dyndep`), because there every other edge is known not to change. Those splits
  are the only places a call that has an answer may fail: what is stated once they are held may not
  hold. What a step holds only because an order the program writes puts it first is state to no
  constraint, and an ordering leaves the solution space as it is (LRM 18.5.9), so where a later
  statement finds no answer beside it, it alone is opened again and drawn with the rest. A size is
  otherwise solved with the elements and everything else, drawn before the elements it holds (LRM
  18.4): a constraint reading an element at a position, past the elements the array holds now, in
  `inside` or `unique`, or at a position the call chooses, is one the size's draw meets, and an
  element at a position the answer's size does not hold reads what a read past the elements gives
  (the rulings are in `language_conformance.md`). Where the description reads past the elements the
  array holds now, the array is first grown to the largest size the hard constraints tied to it
  allow, and where the answer's size passes what it holds, what was drawn is held and the array
  grown to it, its new elements free; a size past what the run can count fails the run. An array of
  handles whose size the call chooses has its size chosen in a step before the objects its elements
  name join, since those are fixed before anything is solved (LRM 18.6.2). Each soft constraint is
  kept or dropped again in every statement, against what is held. An error met in a statement fails
  the call only where it stands in the last one, since one met before what it reads is chosen is not
  met at the values the constraint reads (LRM 18.5.11). A hard constraint whose expression is a
  conjunction is stated as each of its operands, so a size and a constraint over the elements joined
  by `&&` are two constraints, except where the description holds one operand false: then the
  conjunction is false whatever the others give, as `&&` is. A size no hard constraint the program
  states and no soft constraint the answer keeps reads keeps the length the array had (LRM 18.4).
  What an array holds is its elements and, for each array within it, that array's size and elements,
  so its size is drawn before all of them; an array within it at a position the answer's size does
  not hold is no part of the answer, so its size keeps the length it had there. A call that fails
  puts back everything a step held and every array it grew, and runs no `post_randomize` (LRM
  18.6.3); the cycle of a `randc` variable a step held has given the value all the same, or every
  later call would be given it again and fail again (LRM 18.4.2). Resizing an array moves the arrays
  within it, so an array within another is resized first, and what a failed call puts back within an
  array whose size it chooses is a copy of the outermost such array, taken before the call first
  changes it.
- **A call that lists what it chooses** chooses each listed variable as it would be were it declared
  random with its mode on (LRM 18.11): a structure as its members declared random, at any depth, the
  same walk a class's declaration takes, begun on the variable the class declares and entered to the
  listed part, and a value declared `randc` cyclically, since the list never changes a cyclic mode.
  Each statement first names the parts the call lists, by the walk a `rand_mode()` call takes to the
  part it names, before any other walk, so a part within a listed one is chosen whichever walk
  reaches it first; the walk bringing the objects of an array of handles is what settles whether
  that array's size is chosen. A handle the call lists brings every object it names into the call
  whatever its mode, and its mode is the same after the call (LRM 18.8). The objects the listed
  handles bring join first, in the order the calling class declares the handles, and every object
  the call has joined then brings what its own random handles reach by their modes, so their soft
  constraints rank by the handles' declarations whatever order the call writes them in (LRM
  18.5.13.1). The list decides only the calling object's own variables. An object a handle brings
  chooses by its own declarations and modes. The list "controls the set of active random variables
  for the duration of the call" as calls of `rand_mode()` would (LRM 18.11), and the callbacks run
  within the call (LRM 18.6.2), so `rand_mode()` answers the list's modes in them; answering so is
  not yet implemented, and a callback reads the modes as they were before the call. A scope's call
  lists handles and structures too (LRM 18.12). The standard ranks a handle by its declaration only
  within a class or a structure, so the objects a scope's call brings rank in the order the call
  writes them, a handle named through an object included. A select a scope's call names, which the
  front end accepts as an extension, is a part of the variable its place lies in -- the property its
  outermost select through a handle names, or else the variable it begins from -- and is chosen as
  that part is declared: a member of an unpacked structure by its own qualifier (LRM 18.4), and
  anything else a select reaches, an element, a bit or a member of a packed structure, as the part
  around it.
- **What the standard asks of a group's constraints is read off one statement of them, their terms**
  -- which of its variables the values held leave tied together, what an ordering names, what a
  function waits for, whether a cycle's constraints changed -- at the cost of the terms that say it.
  Which groups there are is read before that, off the text the call told (below). Variables no
  constraint ties together are solved apart, so a call of many such groups costs the sum of what the
  different ones take: groups that say the same of the same numbers, as each element of an array
  constrained alike does, are worked out and paid for once, and each is then drawn for itself. What
  a group is found to come to names its variables by their places in it for that. What is chosen is
  put into the terms as constants before anything more is asked, and a variable an ordering cuts is
  stated as its parts joined, so whatever is chosen at once is a whole value. That a value is one of
  some numbers, as `inside` a list and a variable of an enumerated type both say, is one term
  however many the numbers are, as a constraint library's domain constraint takes its set whole, so
  solving with it costs the ranges the numbers fall into. A list is walked where the constraint is
  stated and each element named to one membership, which keeps the numbers as a set and states a
  comparison only for an element no number stands for: one the call chooses, one that not every
  answer holds, or one wider than a word. Comparisons of one value the source joins by `||` are
  gathered into the same term, as clang's optimizer reads a run of them as one set of cases.
- **What is described is a text apart from the values it reads, and what follows from the two is
  worked out once for the whole run.** A program calls `randomize()` many times over the same few
  constraints, and what those constraints allow follows from what the call was told and from nothing
  else. So the code runs on every call, since only running it says what is in force, and each thing
  it tells is compared with what an earlier call told at the same place. A variable, an array or a
  term is named by the place it was told at, as LLVM compares two functions by numbering their
  values in the order it meets them, so two handles naming one object and two naming two are two
  texts, and two objects of one shape are one. A value the call does not choose is an input of the
  text and not part of it, so a value never met before does not make the description new: a question
  the code asks while describing, and each group of variables the text ties together, is answered by
  the values of just the inputs it reads, compared whole. Only an answer the code acts on leads to
  another text, by what the code tells next. A group whose inputs are new is stated by itself and
  worked out, and the others are not touched; what is kept is what a draw reads -- its counts, or,
  where a cycle, a distribution, an ordering or a later step makes what is solved follow from what
  has been drawn, the stated group, which each draw works on a copy of. A problem is made from a
  text and its inputs alone, and what is worked out of it is kept beside how much work its questions
  planned on, so nothing kept can depend on which call asked first. What is kept has a bound in
  bytes, past which the run begins again with none (as RE2 resets the cache of its automaton), and a
  statement under way keeps what it began on.
- **What a group's constraints allow is asked as questions**: a value drawn uniformly, how many
  values there are, every value where they are few, which conditions can hold, which soft ones are
  kept, the largest each size can be. A question is the text of some conditions, their variables
  numbered as that text meets them, what is asked of it, and how much work may go into answering it,
  and its answer and the work it takes follow from those alone. So what a call draws follows from
  the problem and the object's generator, never from what any call drew before (LRM 18.14), and an
  answer worked out once serves every later call that asks the same, the ones longest unasked being
  let go past a bound on what is kept.
- **Whether one more condition can hold costs what is tied to it.** The items of a distribution are
  picked one after another, each beside those picked before it. So what the conditions leave is kept
  between questions, what each value may be and one solution, as a satisfiability solver keeps its
  clauses and the last value of each variable: a condition narrows the values it reads, and holds
  where the solution makes it hold, or does once those values are moved. Only then is another
  solution searched for, over whole values and a few numbers each, and what that does not settle is
  asked of one satisfiability solver, told each condition once. What the conditions of a call and
  the first item picked leave is an answer like any other, worked out once and with one solution
  found of them all, and beside it is kept what each item asked after the same others was found to
  do, up to a bound (as RE2 builds the states of its automaton while it matches). So a small
  distribution, whose calls soon ask only what earlier ones did, looks its picks up, and a call
  copies what is held only where it first asks something new. Values that must all differ run out of
  numbers together where no one of them does alone, which trying numbers shows only after every
  arrangement, so they are matched to the numbers they may be (as a constraint solver decides that
  variables all differ; Regin, AAAI 1994).
- **What no constraint ties together is a question of its own, so a call works out only the parts no
  earlier call did.** A testbench changes some state between calls, which makes a new question of
  the whole though most of what it asks is as before. So a draw first settles what the constraints
  leave one number, which is where state that decides nothing falls out, and each part then left is
  stated by itself -- its relations, what its values may be, and which of them are asked for -- and
  asked as any other question is. Several parts that say the same are one question. A part is stated
  before anything is spent on it, so finding that it was asked before costs its size and not its
  solutions. The work an answer took is spent wherever it is met, once for a question that holds it
  several times, so what a call spends does not show which parts were known.
- **How many values there are is asked apart from a draw of one.** Which of several distributions
  waits for another can turn on whether two counts are equal, and one that is not known makes it
  wait. A draw is answered without a count wherever that is cheaper, so a count read off a draw's
  answer would be there or not by how the draw was made, and what is weighed first with it.
- **A division costs what its divisor can be.** Where a divisor has at most one bit set whatever is
  chosen, by its own text or because a condition of the same question lists what it may be, the
  remainder is the dividend's bits below that bit and the quotient those from it up, and a question
  is restated so once, before any way of answering it (as LLVM does with a divisor it proves to be a
  power of two, from its operands or from a condition that dominates it). LLVM may leave a zero
  divisor out, where dividing by zero has no behaviour; here it gives zero, so the restatement asks
  for it. A condition that tells what a value may be stays as written, since restated by what it
  tells it would tell less. The text of a constraint is never restated so, because which variables
  it reads is a question about that text (LRM 18.5.12).
- **A uniform draw is a count followed down.** A group is drawn set by set where orderings name some
  of it (below), and every set uniformly among the values the rest can complete (LRM 18.5.9), so
  what is counted is always the values some variables take together, the others needing only to
  complete them. Counting is over whole values, because a sum or an equality is one fact there and
  many over bits. A value read only by parts is those parts, each a value of its own, parted
  wherever a part something reads begins or ends (as LLVM's SROA splits an allocation at the slices
  its uses read), so a count of a vector's ones is a sum of values and not a circuit over one; a
  value some operation reads as itself stays whole, but for a word at a time. What each value may be
  is narrowed by what is asked of it alone and by the bounds of the sums it stands in; a value the
  others give is taken out (a definition; Lagniez, Lonca and Marquis, IJCAI 2016); and what no
  constraint ties together is counted apart and multiplied. What is left of a part is counted by the
  method its form admits: relations that tie the values in a tree (a sum, an order, a product of
  two, a chain of any) by how many ways each number of a value can be completed, a condition whose
  decision diagram is small by the diagram, whether anything completes it by a search that ends at
  the first answer, and any other by fixing one value to each number it may be, which leaves a
  simpler part, and adding the counts up (search with component analysis and caching; Bayardo and
  Pehoushek, AAAI 2000; Sang et al., SAT 2004). Numbers nothing tells apart are counted once, and a
  part is known again under other names of its values, which is what keeps "all differ" and a table
  read at a chosen position small (symmetric components; van Bremen et al., AAAI 2021). Where values
  are only compared, fixing goes before a diagram, because a diagram keeps apart every set of
  numbers already taken. Everything a count does is taken from what it is given, as work and never
  as time, so a count that is given up is given up on every machine alike. The count is kept as it
  was found and a draw reads it down without working anything out (Sharma et al., LPAR-22, 2018), so
  neither what a draw costs nor whether it stops depends on what was asked before.
- **What counting a tree of relations costs follows how the values are tied, not how many numbers
  each may be.** Over a range of numbers the ways are a polynomial of the number, so a range is kept
  as one, and a relation gives each number of the next value a sum over a range of the last (a
  piecewise polynomial of one number, as counting the integer points of a polytope gives of any;
  Verdoolaege et al., Algorithmica 48, 2007). A range of few numbers beside its polynomial's terms
  is a list of counts instead, which is cheaper there to find and to read. Only the sums the values
  drawn before can come to are counted, so numbers out of a long list cost what the list holds and
  not how far it reaches. Each range is kept with how many ways the numbers below it have together,
  so a sum over many ranges costs its two ends. A value the others decide, as an address is by a row
  and a place in it, is drawn after them, since it leaves each of their numbers as many ways.
- **Values that must all differ are one relation of them all, and counted over the numbers.** The
  source says it once of a whole set, so it is stated so, as SMT-LIB's `distinct` and a constraint
  solver's all-different are, and pairs are written out only where bits are needed. A member a
  condition leaves out is given a number none of the others can be. Relations of two values each
  that say it of every pair of some values are read as the same thing, so what counting them costs
  does not turn on how it is written. Two values with no number in common differ whatever is said of
  them, so a set falls apart where its values' numbers do. Values meet only in the numbers they
  take, and what one of them leads to depends on its own number alone, so a tree of relations hangs
  from the set as from one value, and all that is counted of numbers that lead to as many ways is
  how many of them values of each kind take. That costs by the kinds of value, two being of one kind
  where each number has the same ways for both, and by the numbers themselves where what a value
  leads to changes from each to the next. Many unlike kinds stay out of reach, and so do wide values
  whose every number leads to as many ways of its own. Where the relations put the values of a set
  in a line, each no less than the last, to differ is to be more, and the set is that line.
- **All that ties one pair of values ties it once.** An entry of a table holds values tied to each
  other several ways, a size and a limit, a kind that names the set a size is from, and entries are
  tied in turn. Over a range of numbers of the one value, what all relations of the two allow the
  other lies in the same few windows, each edge of which moves with the number at a rate of its own,
  so an entry is one step of the tree however many relations it holds. A quotient by a constant is
  such an edge too, that it is at least so many being that what is divided is at least as many times
  the divisor, and so is an implication from one value to another, which is that one at least of two
  conditions holds. A product of two values within limits leaves one of them the same numbers over
  whole ranges of the other, those over which the limit divided by it is the same, and those are at
  most about twice the root of the limit, so it is an edge that does not move within a range. Where
  the other value counts more than once in a relation of the two, how many of its numbers fit turns
  on a remainder and not on a range, and the values are counted another way.
- **Several values of one sum may each have ways of their own.** What is past one of them is taken
  from the sum itself. For each other the ways are listed by what the values drawn after it leave,
  which costs what the sum can come to times the terms of the value's own ways where those are a
  polynomial, and times its numbers where they are listed. That is little for a total of sizes and
  more than a count may take for a sum of wide values, which is then not counted so. A value is
  drawn from such a list by the ways of the rest, kept as often as its own ways say, so a draw goes
  through its numbers only where few would be kept.
- **A value that need only exist is left out where one choice does for all.** Asked for with others
  that only complete them, some values are often free of those: some number of each completes
  whatever the asked ones may be. One such choice, searched for beside the least and the greatest
  the asked ones add, proves it, and the relations it meets go with it. Two bounds on a pair, added
  so that one value goes, first say what the pair leaves the other (Fourier and Motzkin; LLVM's
  constraint elimination asks the same of a system of bounds). Where no one choice does, nothing is
  concluded and the count goes on with them.
- **Values each tied to one before them by how far apart they lie, and all of them by a total, are
  counted over those distances.** The least distance is a number, and what a value lies further is a
  slack that may be anything in its range (as linear programming makes an inequality an equation),
  so an order with a total over the same values is one total over slacks, each counting as often as
  the values past it do. Values that must all differ and that the total adds alike are drawn in
  rising order, each at least one more than the last, and then put in any order. A slack says
  nothing of which numbers a value may be, so a draw that gives one another is not kept, and where
  few are kept the limits are weighed (below). A total that nothing ties further is the same with
  every value its own slack.
- **A total is counted in units of about what the draws can afford to miss, not number by number.**
  Counted number by number, a total whose values have different factors costs as much as the total
  is large. So each slack is parted into blocks of consecutive numbers, a block adds the whole units
  that fit in it, and the blocks are counted under the total in units, lowered by what rounding may
  lose, so that no solution is left out. A place in each block is drawn freely, and the draw is kept
  where the total itself holds, so solutions stay equally likely whatever the unit (Dyer, STOC 2003,
  counts a knapsack's solutions so). Where the total leaves less room than the places may add, one
  value is left out of the count and taken from what the others leave. Smaller units lose fewer
  draws and take longer to count, so they are halved while that costs less than the draws to come
  would lose by rounding, and a total within reach is counted number by number, which loses none. A
  draw whose others leave no multiple of the factor of the value left out is lost whatever the unit.
  Work is allowed in growing steps, so a count in larger units is taken where the draws to come cost
  less than all the next step may take, and is made in smaller units there where they cost more.
- **Several limits of the same values are weighed, since counting them would need the ways of
  several numbers at once.** Two totals need that, and so do a total and what turns on a value's own
  number: ranges apart, a kind, a most, a second value it bounds. So a total is not counted here.
  Each list of values is drawn less often the more it adds, by a base for each total raised to what
  it adds, which every value answers for by itself; the base is the one at which what the values add
  comes to the limit on average. A list a total does not allow is drawn again, and any other is kept
  as seldom as its weight made it likely, so solutions stay equally likely (a Boltzmann sampler
  tuned to several parameters; Bendkowski, Bodini and Dovgal, arXiv 2002.12771).
  - What else ties the values stands beside the weights only as a line: numbers each no less than
    the last, some distance apart, counted by how many of them lie past each number. An order is
    one, so are values that must all differ and that every total adds alike, put in any order once
    drawn, and a value nothing orders is a line of itself. What hangs from one value of a line by a
    tree of relations is counted by that value's number. A small value that most of the relations
    read, a mode, makes a problem of each of its numbers.
  - A value is told to a block of numbers, and a block is as long as some share of how far it lies
    past the least the value may be, as a histogram that keeps relative precision parts its range
    (HdrHistogram, DDSketch). What is not told of all the values is then that share of a limit,
    however unlike they are in how much they add, so the blocks follow how many values there are and
    not how far any reaches.
  - Counts are doubles, each sum and product of them rounded up, and a draw is still exactly even: a
    part of a table is drawn exactly as often as its doubles say, so the chance a list was drawn
    with is known exactly, and what it is kept with is a whole number over that. Doubles tell the
    comparison but for one draw in very many, which is told with whole numbers. The library is built
    so that a compiler joins no two operations into one, since a seed gives the same values on every
    machine (LRM 18.14).
  - Ties of other shapes over values that share a total, such as a distance either way or an order
    that branches, are left to the check of a draw where the weights are used.
- **Relations that tie many values in more than a tree may stay out of reach.** A value not asked
  for that is tied to its neighbours, with no one choice that does for all, would need the ways of a
  set of its numbers. Regions that lie apart in any order, and unlike values each from ranges of its
  own, tie each value to every other, and counting the second is counting the matchings of a graph,
  which no method is known to do cheaply (Valiant, Theoretical Computer Science 8, 1979). Numbers
  that lie in very many ranges, as those with few bits set do, cost by the range, and a total of the
  bits set in many wide values is over as many numbers as there are bits. Such a part is drawn
  evenly while a diagram or checked draws reach it.
- **A draw is also had without counting the whole, by checking.** The relations of a part that draws
  are found to break most are counted, the others left out, and a draw from that count is kept only
  where the whole part holds, which gives every solution an equal chance still, however seldom one
  is kept. Where too few are kept, draws do not tell which it is best to count, so those of one kind
  are tried together -- that values differ, what else ties two, what ties more -- and the kind that
  leaves the least work, how many solutions there are times what a draw of one takes, is counted.
  Finding which to count takes no more work than finding some tens of solutions would without, and a
  small share of what the question may plan on where weighed limits already answer, since counting
  could then only be faster. Draws answer the part where several are kept, each for no more on
  average than the budget allows, or than a cost that follows how many bits one gives where that is
  more; a single one kept is often luck, and is taken only where it took a small share of that, or
  where no larger budget is left to try.
- **A part whose relations make a tree is counted over it before anything else is tried.** Whether
  they do is read off the relations, and what the count costs follows them and not how many numbers
  the values may be. It may take a share of the budget, which leaves the other ways theirs.
- **Any other part is counted and checked in turns, each within little work and then within
  geometrically more.** Either may cost any number of times what the other does, and nothing short
  of trying tells which: a handful of tied values can take a count hundreds of times the work that a
  few checked draws do, and values each pair of which is tied some way of its own can be counted at
  once and hardly ever drawn. So neither is given more than some times what the other has just
  failed within, and a new answer costs some times what the cheaper way needs (as CaDiCaL takes
  turns between its two ways of searching, by the work each does). Checking goes first, within less
  than a count is worth trying in. The few draws made to choose the relations keep none in many
  parts that checking answers well, so more are made before a turn of checking is given up. What
  later draws of the same question pay is bounded by that turn too, on average about what finding
  those that were kept took, where draws read off a count are nearly free. Failing both, the part is
  drawn over its bits.
- **Where no way of giving every solution an equal chance is within reach, a call gives a solution
  all the same and says so.** Counting solutions is harder than finding one, so there are
  constraints a call solves and cannot weigh, and a testbench is served better by values that meet
  every constraint than by a run that ends. A satisfiability solver begun afresh for the draw finds
  one solution, its choices of the drawn bits made by the object's generator (as CMSGen does; Golia
  et al., FMCAD 2021). Then values picked at random, as many together as can be counted, are drawn
  again beside the others, many times over (blocked Gibbs sampling). Each step leaves equal chances
  equal, so the more of them the closer the draw comes, though values the others tie down entirely
  may never change. The warning names the call and is told once for each, and
  `+lyra+randomize+uniform` stops the run there instead.
- **Bits exist only inside an answer.** One that needs them is worked out over an and-inverter
  circuit of the question, which nothing outside sees, so a form only one method of solving wants
  never decides what a constraint means. A number is written there in the bits its possible values
  need, so what a relation costs follows how far apart its numbers may lie and never the width they
  are declared with. A bit the others give is not drawn. What the condition forces is followed
  through its gates, bits are chosen freely one at a time, those that depend on least first, and
  whatever the chosen ones give -- a gate's value, an operand of a sum from the sum and the other
  operand -- is computed from them, so each answer of the chosen bits is one answer of the whole and
  a uniform draw of the first is one of the second (Yuan et al., ICCAD 2002; Soos and Meel, ICCAD
  2022). A bit the set draws is computed only from bits it draws too, since a draw weighs the values
  of those bits however many ways the others complete them. The condition is then restated over the
  chosen bits from its own gates, so whatever it still asks of them is asked. What is left is split
  into its conjuncts and built as a decision diagram. The diagram is narrow where few gates are read
  across any one place in its input order, and no one rule finds such an order for every way
  constraints tie values together, so two are laid out and the one read across least at its widest
  is taken. Each comes of walks from the conjuncts in turn, the deeper operand first (Malik et al.,
  ICCAD 1988) and each conjunct's new inputs set among those of its own already placed (Fujii,
  Ootomo and Hori, ICCAD 1993), turned round where it is read across less that way, with what is
  read together then pulled together (FORCE; Aloul, Markov and Sakallah, GLSVLSI 2003); one takes
  next the conjunct with fewest inputs left to place, the other the one with the largest share of
  its inputs placed. The order is taken from the condition as stated, before bits are computed,
  because a conjunct reading a computed bit reads all it is computed from, and which bits a relation
  ties no longer shows. The conjuncts are joined in turn, each next the one reading fewest inputs
  none before it reads (a conjunction schedule; Moon, Hachtel and Somenzi, FMCAD 2000), which keeps
  the conjuncts about one element of an array together, and a conjunct that takes more than half of
  the nodes the budget still allows to be made is left out, so that no one conjunct takes what those
  after it need. The budget is of nodes made and not of nodes kept, since making them is what a
  diagram costs. A part several conjuncts share that takes that much, as a comparison of a product
  that guards two constraints of another value, is a variable of its own instead, summed out once
  the last of them is joined (a cutpoint; Kuehlmann and Krohm, DAC 1997). What reads it may then
  take half of what is left again, so what those conjuncts ask of everything else stays in the
  diagram. Where every conjunct is joined as it is, the diagram counts every completion and is drawn
  from exactly. Where one is not, a condition whose conjuncts fall into parts reading no bit in
  common is drawn part by part, as `v & 8'hF0` and `v & 8'h0F` tie no bit of `v` to another though
  both read all of it. Within a part, every value of the drawn bits the condition reads is listed by
  a satisfiability solver, each found ruled out before the next is asked for (as UniGen does where
  the solutions are few), and one is chosen by index where there are at most about a thousand. A
  value found often settles that there are more: followed back from the condition through the gates
  that make it hold, it leaves bits nothing needs, which can take any values together (as property
  directed reachability widens one state found to a set; Een, Mishchenko and Brayton, FMCAD 2011),
  and enough of those end the listing. Past that many, a value drawn from the diagram is kept only
  where the whole condition holds, which is uniform among the values it holds. That is checked by
  working the condition out where the draw gives every bit it reads, and by a search for the others
  where it does not.
- **One limit holds everything a call does.** Whether constraints have a solution, and how many, can
  take longer than any run lasts, so a call has so much work it may do, and one that has done it
  stops the simulation as a limit of the tool, its message naming the option that raises it. It
  never returns 0, which would say that no solution exists (LRM 18.6.3). The work is counted in
  steps and never timed, so a call stops at the same place on every machine (as Z3's `rlimit` and
  cvc5's `--rlimit` do). A question may plan on a part of what is left, each way of answering it on
  a share of that, and the last quarter of a call's work is planned on by none, so that giving up on
  equal chances for one group leaves the work to solve it and the others. What it takes to state a
  question over bits is work as well. A part of solving that could not be counted is not used: the
  satisfiability solver does no simplifying in the middle of a search, which it leaves out of what
  it reports. An answer kept from an earlier call spends what working it out did, so whether a call
  stops never depends on what was asked before it.
- **A `randc` variable takes the next value of a keyed permutation of its range**, or, where
  constraints reach it, a value among those they allow that the permutation has not yet taken; a new
  permutation begins when none is left, and when the constraints on it differ from the previous
  call's, both as the call states them before it chooses anything. A variable of an enumerated type
  the call chooses is required to equal one of its members, which the compiler states beside its
  declaration, and a `randc` one permutes the members' positions.
- **A distribution is a constraint first and a weighing second** (LRM 18.5.3). As a constraint, its
  subject is a value something of nonzero weight names wherever its guard holds, and that is stated
  among the others, hard or soft, so everything that asks what the constraints allow -- a cyclic
  variable, an array's growth, a soft constraint's turn, an earlier set of an ordering -- meets it
  like any other. As a weighing, it picks an item by weight among those the constraints leave some
  value of, when the set completing its subject is about to be drawn: after every variable an
  ordering puts before the subject has its value, and before the subject has one. The value is then
  drawn uniformly within the item, with the rest of its set. A soft distribution the answer does not
  keep weighs nothing, since a soft constraint that is dropped is as though it were not stated (LRM
  18.5.13).
- **Whether a distribution is asked for, its bounds and its weights are known before its item is
  picked**, since until then no item has a weight. One of these that is the same in every answer the
  constraints leave is known already, however its text is written, so a guard that always holds
  changes nothing. One that differs is given the share LRM 18.5.9 gives what no ordering names: it
  is what a draw of the set, uniform over the combinations the constraints allow, makes it. Only
  that number is held, never the variables it is computed from, which are drawn with their own set
  afterwards; so a guard that reads the subject still leaves the weights a subject to choose. Of the
  distributions weighed with one set, one whose numbers could take an item from another waits until
  that one is weighed, since an item gone before a distribution picks is one its weights no longer
  speak of. Whether they could is asked of what the constraints allow, never read off which
  variables the text names, so a condition on a variable, on a flag tied to it, and on a sum it
  cancels out of are weighed alike. One for which that cannot be told within the run's budget waits
  as though they could. Those that take none are settled by one draw. Where the numbers of each take
  an item from another, no order serves them all, and the first stated is settled alone. Whether a
  soft one is asked for takes in the disables naming it, so it reads what they read.
- **An ordering and a `disable soft` name a primary**: bits of the storage of its own a name
  reaches, lying in the variable the source declares, or an array's size -- the part the text names,
  never the whole variable it lies in, which would weigh the rest of it too (LRM 18.5.9) -- or, for
  a dynamic array or a queue of integral or real values, its size and each element it holds, however
  many the call makes it hold; or, for any other name of no such bits, every part of each variable
  it reaches: a whole array, each member of a structure. A variable is parted where the bits an
  ordering names end, and a part's height is the longest run of orderings from it to a part nothing
  is ordered after. A group is drawn in sets from its highest parts down, so a part no ordering
  names is chosen with the last set and one ordered before others as late as every ordering it is in
  allows. Whether an array holds a position is settled with its size, and so stands where the size
  does. The orderings a program writes, a size before its elements and what a computed value reads
  before what the constraint reading it chooses (above) are one order, across steps as within one,
  so a variable ordered before an argument is held no later than the argument is. An order that
  leads back to a part is an error of the call that has it in force, the one place which blocks are
  on is known (LRM 18.5.9, 18.5.11). A soft constraint is handed the primaries its own expression
  names, apart from the condition it is under, and a disable drops each of lower priority, a soft
  distribution included, that names a part of what the disable names, wherever the condition the
  disable is under holds (LRM 18.5.13.2). Priority is the order constraints are stated in, the later
  higher: within a class, as written, a soft distribution where it was written; and the objects
  random handles reach are stated before the object holding the handles, those of a later handle
  after an earlier's, and an object two handles reach where its higher ranks it (LRM 18.5.13.1). A
  part reached at a position the call chooses names, in a soft constraint, each part some position
  could reach, as rustc's borrow checker takes `a[i]` to overlap every element of `a`, and collected
  while the description is stated, since a handle on the way names an object only the running
  program knows. It fails an ordering or a disable naming it, since it is no one variable until the
  answer places it, unless something else has the position chosen in an earlier step. A position
  reading nothing but array sizes has them chosen in a step first, the sizes being drawn before the
  elements they hold (LRM 18.4), and one a function's argument reads, or one reading bits a listing
  leaves unchosen, is held by then, so what it reaches is ordered or disabled. An array's size is
  ordered before each element it holds, so ordering one of its elements before it leads back to that
  element. An ordering names what its primaries reach when the call solves, so one stated before the
  description declares the size it names orders that size all the same.

Two conditions decide the solver. A built program runs with nothing installed beside it, so the
runtime links its solvers -- CUDD and CaDiCaL, built from source by the repository's own build
files, so a program optimized together with the runtime compiles them too -- rather than piping a
description to a solver process. And whether an arbitrary condition has a solution at all is
NP-complete, and counting its solutions #P-complete, so no solver known meets LRM 18.5.9 for every
constraint within a bound, though a uniform draw need not count: a decision diagram meets it exactly
where it fits (Yuan et al., ICCAD 1999), and the tools that scale past it draw from a distribution
skewed by how the constraints are written (Kitchen, Berkeley 2010, section 1.2). Lyra draws
uniformly wherever a count of what fits and a check of the rest reach (a draw from a uniform
generator of a superset kept only where it lies in the set is uniform over the set; Ziat and Pepin,
arXiv 2611.34372, Prop. 2.4), and a draw from any other distribution is one the user is told of.
That an object's values depend on its own generator alone holds throughout, since no draw reads what
a solver learned from an earlier one.

## Forbidden shapes

- **A MIR node, or a runtime type, for a clocking block, a covergroup, a constraint or a random
  variable.** It fails the requirement that both backends translate one MIR without deciding
  anything: a backend meeting the node would decide how the construct is carried out.
- **A drive carried as a nonblocking assignment behind `repeat (n) @(clock)`.** It fails LRM 14.16's
  time of landing: the update would land in the NBA region of its thread's region set at the
  occurrence itself, where a drive lands in the Re-NBA region after its output's skew, and a drive
  of no cycles made in the time step of an occurrence matures at that one, which an event control
  reached after it has missed.
- **A runtime clocking type holding the occurrence count and the pending drives.** It fails the
  engine's additivity, which gains no per-construct branch ([scheduling.md](scheduling.md)), and it
  restates what an event and the wake order at one occurrence already decide.
- **What carries a clocking block out declared as part of the block -- the count, a skew's copy and
  its process, a task waiting out the skew.** It fails the requirement that how a skew is carried
  out moves nothing a referrer compiled against.
- **A pass's writes collapsed in the engine by telling the waits once the pass ends.** It fails the
  rule that a write tells what it changed as it is made, and would teach the engine which writes are
  a clocking block's.
- **The signal copied into the driving variable at the first drive of a pass, or the commit made in
  the next pass.** The first fails LRM 14.16.2 where another block's commit wrote a part later in
  the pass; the second lets what the pass woke in Reactive read the variable as though the drives
  had not landed.
- **A covergroup's class written in HIR, or at AST-to-HIR.** It fails the requirement that HIR
  states SystemVerilog: the class needs a reference member, an execution no process owns and
  statements added to another declaration's blocks, none of which SystemVerilog has.
- **Each bin compiled into a condition.** It fails LRM 19.5.1.2's bins computed from arguments and
  queues at `new`, which have no condition to compile.
- **The coverage library in the text of `std`, or in the runtime's C++.** The first fails the
  requirement that a design asking for no coverage compiles nothing of it; the second has the
  compiler and the runtime both lay out the option structures the program names as fields.
- **A covergroup's end event as a cleanup of the block's body.** It fails LRM 9.6.2: a cleanup runs
  on every way out, a `disable` included, and a normal-exit-only cleanup has no realization where a
  stopped frame is destroyed rather than unwound.
- **Sampling from a process woken in the Active region.** It fails LRM 19.3's "the instant the
  clocking event takes place": the triggering process has gone on, and occurrences before it waits
  again are merged.
- **A constructor told by a hidden argument which items count or whether it builds the most derived
  object.** It fails the requirement that what the object's type says is answered by the type, by
  dispatch (LRM 19.4.1).
- **The runtime walking a random array from its type's description.** It fails the requirement that
  an array's layout is stated once, by its type's own code, and names no part, so a write the solver
  made would be told as a change of the whole variable.
- **A constraint's own lowering of an operator, a conversion, a concatenation or an assignment
  pattern, beside the program's.** It fails LRM 18.3's requirement that an expression in a
  constraint means what it means elsewhere: two lowerings of one operator answer differently
  wherever they disagree about how an operand is sized, signed or evaluated, and nothing compares
  them.
- **Solving at compile time.** It fails LRM 18: what a constraint reads, which variables are chosen
  and which blocks are on are values of the running program.
- **An external solver process.** It fails the requirement that a built program runs with nothing
  installed beside it.
- **Values taken from a solver that has answered another question.** It fails LRM 18.14: the
  solver's choice depends on what it learned answering earlier questions, so one object's values
  would depend on what every other object asked.
- **A draw that is not uniform and does not say so.** It fails LRM 18.5.9, and the reader cannot
  know it: a testbench reading a draw that takes each bit's two sides equally often, say, sees
  values the standard makes rare as often as common ones.
- **A decision diagram whose variables the package reorders as it builds.** It fails a draw that
  follows from the problem and the generator alone: whether a condition fits the budget would come
  to depend on what the package did before.
- **A compiled table of each constraint read by an interpreter in the runtime.** It fails the
  requirement that each expression has one lowering: the table needs a second lowering of every
  expression a constraint may contain, where code calling the problem reuses the lowering of each.
