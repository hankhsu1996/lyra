# Scheduling

A lyra simulation runs as a set of executions coordinated by a stratified event scheduler. Each
SystemVerilog process -- `initial`, `always*`, a continuous assignment -- runs as a coroutine, or,
where its body stops only at the head of its loop, as a reaction the run evaluates. The scheduler
pulls executions from time-slot region queues and runs each; it runs until it stops, and lands on
whichever queue its own wait chose. Deferred effects (`<=` writes, `$strobe` prints) are not yields:
the execution makes a closure of its inputs in the run's storage for effects, keeps it in the region
it is due in, and continues running. The engine invokes those closures when their owning region
runs, in the order the statements making them ran, and where the slot to run in is not yet knowable,
an execution that finds it is handed over with the closure.

This doc covers the engine and what an execution waits for: the process model, what a wait watches
and what a write tells it, region structure, deferred work, how a run ends, what a run counts of its
own work, and the MIR boundary. What an activation is belongs to [activation.md](activation.md), the
order processes start in at time zero to [elaboration_lifecycle.md](elaboration_lifecycle.md), what
a net shows to [net_resolution.md](net_resolution.md), and what an assertion evaluates and when to
[assertions.md](assertions.md).

## Processes and tasks are coroutines, or reactions

The execution instance a process or task runs as -- its identity, completion outcome, ownership, and
cancellation -- is the activation, defined in `activation.md`. This doc owns the engine that parks
and resumes activations; `activation.md` owns what an activation is. The scheduler holds an
activation token (a payload-neutral handle) and never sees an activation's completion type.

A process body -- and a task body, which may consume time -- runs as a `Coroutine`. The scheduler
holds the activation token and resumes the body; a `co_await` in the body suspends it again. Process
state -- procedural locals, the implicit program counter -- lives in the coroutine frame, which the
engine does not introspect. A body that stops only at the head of its loop is not compiled as one:
it is a setup and a pass, plain bodies the run calls on the object they belong to, and it runs as a
reaction, a static process that is no activation -- a lasting identity and an evaluation the
scheduler queues, with no continuation, since each evaluation carries on from the start of its body
(`activation.md`). What the loop's stop waits on is recorded beside the parts where it follows from
what the body accesses, and the run builds that wait; any other the setup builds, so the setup is
also handed the reaction, and the pass is handed nothing else, since only the stop names the wait.
Neither part stops: the loop's stop is no statement of the pass, and the evaluation stops the
process at its wait once a part returns, as the loop would have at its head. A body with nothing to
run before its loop has no setup, and one that never stops is its setup alone. What a region's queue
holds is an execution of either kind, or work of the run's own that belongs to no procedure, such as
the drives the run carries taking the continuous drivers' turn at time zero, or the turn of the
processes that wait together for a clock (below), in one queue, so every kind keeps the order it was
placed in, but for the update of what an object's drives give, which is placed ahead of every other
kind, and the reactions a pass takes by rank (both below). The engine runs each through one entry --
a frame resumed, a reaction evaluated, the run's own work done -- except the evaluation nearly every
reaction makes, a call of its pass and nothing else, which the engine's loop makes itself, as a
kernel calls a process that never suspends directly and dispatches only those that do. What unwinds
out of such a pass ends that reaction, and the region goes on, as for any evaluation. Such a process
is still one (Annex P): its object, which `process::self()` returns and process control acts on, is
made the first time the language asks for it, and its generator is drawn as it is created (LRM
18.14.1). The runtime holds one thing as running at a time -- a thread of frames, a reaction's
evaluation, or code on no thread. The code running reads what is in force from it, and a stop parks
it.

Every wait is part of that state too. A body stops in exactly one way, at a wait it holds, through
the one entry every timing control shares, which is handed the frame stopping, as a C++ awaiter is
handed the coroutine suspending at it. A foreign task's call is one more such wait (LRM 35.5.1.1):
the call is made as the frame stops at it, on a stack of its own, and it waits for no occurrence. A
wait enrols on what it watches for its whole life, which is as short as its use allows: outside the
innermost loop around its stop for a wait on storage that stays the same every time the body reaches
the stop, so each pass stops at the one wait, and in a block of its own around the stop where no
loop repeats it. One only the stop can name -- a delay's amount, a fork's branches -- is built at
the stop, and so is one that reads a variable the body declares, which exists only from its
declaration on (LRM 6.21) and is reached in the frame that declared it. A `wait (cond)` whose
condition does nothing but read storage, or fail, watches the places its text names and is placed by
the same rule; only its loop's test, which the process runs, evaluates the condition. A wait on what
an evaluation reached -- any other `wait (cond)`, an event control whose expression the process
decides (below) -- is built empty where that rule places it, and each stop hands it what that
evaluation reached before parking, so a loop of such stops builds nothing per pass; what it watches
then stands from one stop to the next rather than for its whole life. A stop only marks the
activation as parked on it; an occurrence while one is parked wakes it, and any other occurrence
wakes nothing.

The stops of one loop for the same changes are stops at one wait, built once, ahead of the loop: the
frame stops at one place at a time, and each stop waits for what happens once it is reached (LRM
9.4.2), so nothing tells one of them from another. An event then costs what it costs where the loop
has one stop. The lowering shares a wait only where it reads off the text that two are for the same:
every event of each is told by a write alone, and they name the same parts of the same variables and
the same edges, in whatever order. An event control with anything to evaluate at the change, an
`iff` qualifier included, has a wait of its own. Two `wait (cond)` reading the same places share
one, since each tests its own condition once woken, and never one with an event control, which goes
on differently where the process is started again. The stops of another loop, of a task the loop
calls, and of a process it starts have waits of their own too, since each of those may wait while
this one does or outlive it.

A reaction's wait stands for its whole life and tells the reaction itself, which holds whether it is
blocked there, so the same rule is one test of its own state. A process that waits with others for a
clock is reached through them instead (below). That is the C++ and Rust shape of the same thing --
an awaitable is a local of the coroutine, declared where its inputs are known, and a stop only
awaits it. A wait is its construct's own awaiter, a class of the library's at a type of its own,
held by value where the body holds it, as a C++ awaiter is a temporary of the frame at its own type
and a Rust future a field of its task at its own; a frame keeps only as much as the constructs it
stops at take. A wait keeps its memberships in one block. One whose places are known where it is
built allocates the block there, exactly as many as the places, and stopping at it again allocates
nothing; one handed what an evaluation reached replaces the block only at a stop that watches more
places than it holds. The places an awaiter enrols on point at it, so a wait is formed where it is
held and never moves: a reaction's record or its setup says what its stop waits on, and the reaction
enrols itself there, holds the memberships for its whole life, though the one on a clock is off its
list while the process waits with others and one on an input is while no change of it matters (both
below), and ends them with itself. A wait on a standing state is reached by each change on the way
there and asked whether the state holds now: a `join` watches each branch's termination, which a
killed branch reaches as surely as one that ran out (LRM 9.3.2), `wait fork` the process's children
(LRM 9.6.1), an `await` its target's termination (LRM 9.7). A `wait_order` is told of each trigger
as it happens and counts there how far down its list the events have come (LRM 15.5.4): one process
may trigger several of them before the waiting one runs again, which would then find them all
triggered and no longer know in what order.

A procedure's timing control asks afresh at its next stop, since it waits only for what happens once
it is reached (LRM 9.4.2); a continuous assignment or a procedural continuous assignment is
sensitive whenever it executes, its own update included (LRM 4.9.1, 4.9.2), so a change made while
it executes is kept, and its next stop places it again in the Active region of its set. Such a
change may follow the evaluation's reading whoever makes it -- the process's own update, or what
that update sets off at the occurrence -- while one made while the process waits in a queue is read
by the evaluation that run makes. The wait an activation parks on keeps what reaches it while
nothing is parked there. A reaction is told instead and notes how it stood, and its next stop hands
the note to the wait, which decides then what the note calls for, as a task an async runtime wakes
while it runs is marked and rescheduled by its own poll. Stopping a process from outside takes it
off its wait and keeps the wait; starting it again asks the wait afresh -- an event control measures
from what its expression is worth then, a delay compares its deadline, a `wait_order` still at its
first event asks again whether that one has been triggered in the time step, and a `wait (cond)`
answers "satisfied" so that the body's own loop reads the condition, which is why a level wait is
built by a call of its own (LRM 9.7, `activation.md`).

A task is enabled with `co_await`: enabling a time-consuming task suspends the enabling process
until the task completes (LRM 13.3). The scheduler resumes the innermost suspended frame, and each
completed task transfers control back to its enabler, so suspension flows through the whole enable
chain without the engine tracking call depth.

A stackful thread per process fails the iteration-time target (`north_star.md` invariant 1): its
stack multiplies memory by orders of magnitude for any nontrivial design, where a coroutine frame
holds only the locals live across a suspension. A hand-rolled state machine fails `mir.md`'s
structured form: HIR-to-MIR lowering would thread resumption state through every statement that
might suspend.

A record the run keeps once for every process, or once for every place a process watches -- a
reaction, a membership -- is a cost of every design in proportion to its processes, so its size is
fixed where the record is declared, at exactly what it is. A change that makes one larger, or that
keeps a new record for every process, changes what every design holds, and says so and why in the
change that makes it. No operation pays for a record being small: a wake, an evaluation and a
nonblocking update each read only the facts they use, each one step from what they hold, and what
the record leaves out -- the whole of what a process runs in, which a report, a process it starts
and the counting build ask -- is worked out only by those readers, as a task runtime keeps what
every poll reads in the task's header and what only its creation and ending read apart. Which
procedure something works for, and how a report names it, is kept once by the run for as long as it
runs, a reaction being its own such record; a thread, a timer and a deferred effect each refer to it
by one word, since what a procedure deferred can outlive its threads (below). Starting, forking,
calling and deferring therefore make no record, and what a run keeps of its procedures follows the
design and not how long it runs. What these records cost a design is read off a run built to count
its own work, as the bytes the run holds (below), and a design of many clocked and latched processes
is held to a bound of bytes for each.

## What a wait watches, and what a write tells it

`storage.md` keeps three identities apart -- the storage a write lands in, the entity its update
event is raised on, and the expression a process waits on -- and owns what a write reports: which
entity it updates and what it compares (its invariants 12 and 13). This section owns the expression
a process waits on and how a write's report reaches the waits.

### An event control watches an expression

An event control waits for a change in the value of its expression from where the wait began (LRM
9.4.2). That value is no storage's, so the wait keeps it and compares, and nothing else keeps it. An
event list is a list of leaves, each with its own expression, its own last value, its own predicate
-- any change, or an edge of the least significant bit -- and its own gate. `or` ORs events rather
than operands (LRM 9.4.2.1), so `@(a or b)` fires on a change of `a` whether or not `a | b` moved;
`iff` binds to one leaf and is read only once that leaf's expression has moved, never watched (LRM
9.4.2.3). A leaf that keeps a last value advances it on every candidacy, fired or held back by its
gate, so it is never compared against a value the design has left behind; a leaf whose event the
write decides keeps none (below). A named event is a leaf over the object the event names where the
wait begins, compared by how many times it has been triggered (LRM 15.5.2), which is why an event
and a value change stand in one list and `wait (e.triggered)` needs nothing of its own. An event
that names no object is one nothing can trigger: triggering it does nothing, a wait on it waits as
long as the run lasts, and its `triggered` answers 0 (LRM 15.5.5.2). An edge operand is anything of
the standard's integral set (LRM 6.11.1).

What a leaf depends on is what its last evaluation reached, not what its text names. LRM 9.4.2
requires a change to an object's data member, an aggregate element or a dynamic array's size read by
a method to reevaluate the expression, and permits reevaluating for members the method never read.
So a class object is one event source for all of its properties, and a write publishes to the
innermost object its place dereferenced, or to the declared variable where it dereferenced none.
Each evaluation re-collects what the leaf depends on and compares against the last value like any
other: `p = q` satisfies `@(p.status)` exactly when the new object's `status` differs, which is the
clause's own example. A null handle reached is the program's error (LRM 8.4, 25.9). One source per
property is admissible wherever it pays and is never owed. A wait on a class handle or `chandle`
variable itself ends at a write naming a different object or pointer, null included, and a write
naming what the variable already names is no event (LRM 9.4.2); a wait on a property of the object
is another wait, on the object.

An implicit sensitivity -- an `always_comb` or `always_latch` body, an `@*`, a `wait (cond)`, a
continuous assignment, the evaluation of a procedural continuous assignment -- waits on no
expression. A change in the value of a part it reads runs it (LRM 9.2.2.2.1, 9.4.2, 9.4.2.2, 9.4.3,
10.3), so being reached by a write that says its part changed decides, and a part no write can say
that of is compared by the wait itself (below). `wait (cond)` is a loop that retests the condition
around such a wait, which is what makes a compound condition correct where a one-shot control on the
same reads would not be, and it reruns nothing a candidacy that changed nothing could show. An empty
list is legal and never wakes: a process whose list is empty runs once and waits for ever.

### What an implicit list holds

The list is what the text reads, each read as the longest static prefix of what it selects (LRM
11.5.3, 9.2.2.2.1), a select by a constant being static whatever kind of array or string it selects
from, less what the node itself brings into being -- an automatic it declares, a formal, an array
method's iterator, a pattern's binding -- none of which holds anything from outside it (LRM 6.21). A
static a wait's expression or an `@*` statement declares exists from time zero and stays; an
`always_comb` or `always_latch` leaves out every variable its block or a function it calls declares,
statics included, whichever text reads one (LRM 9.2.2.2.1): the block and each function it calls
state the statics they declare beside what they read, and the list takes the one out of the other
once all is stated. A wait calling the same function watches that function's statics as it watches
any state, since what it waits on is the function's value (LRM 9.4.3). Read from the text:

- **No path is ruled out by a value.** A branch a parameter or a generate index never takes is read
  all the same, since the clause lists what is read within the block. The requirement is that one
  body compiled for many constructions reads the same in each (`north_star.md` invariant 2); a
  branch's constant is supplied at construction. It costs wake-ups and never a value.
- **Reads keep the order the text makes them**, so two lowerings of one text compare equal and stay
  one body.
- **Each read keeps the names that reached it.** A name through an interface port reaches whatever
  each instance binds the port to (LRM 25.3), so it is watched through the port, as an expression
  through the port is read.
- **A read through a handle lists the variable holding the handle, never what it reaches.** What a
  handle holds is no value known once the design is elaborated, so the longest static prefix of a
  read through a virtual interface ends at the handle (LRM 11.5.3, 9.2.2.2.1). Assigning the handle
  wakes what lists it, and writing what it reaches does not. The standard has a class handle add
  nothing to an `always_comb`'s list (LRM 9.2.2.2.1) and an `@*` hear a write of a member read
  through one (LRM 9.4.2, 9.4.2.2), and neither is yet implemented
  ([language_conformance.md](language_conformance.md)).
- **An immediate assertion's action block adds nothing to an `always_comb`'s list, and what it names
  to an `@*`'s like any other statement.** The exception is the `always_comb` clause's (LRM
  9.2.2.2.1), and an `@*` lists what appears in its statement (LRM 9.4.2.2). A deferred action's
  arguments are evaluated as the statement runs and its call is made later (LRM 16.4), so an `@*`
  lists what the arguments name.
- **A query whose answer is its operand's current extent reads the operand** -- `$bits` of a
  dynamically sized value, `$size` of a queue (LRM 20.6.2, 20.7) -- and one the type fixes reads
  nothing, which the query's lowering decides where it folds the constant. A `foreach` reads its
  array the same way, for the indices of the dimensions it has a variable for (LRM 12.7.3), and an
  element only where its body names one.
- **A statement reads only the names it evaluates.** A `force` reads its right-hand side and not its
  target, and a `release` and a `deassign` read nothing (LRM 10.6). None of them writes its target
  either as the next rule means it, so a read of the variable elsewhere in the text stays
  ([language_conformance.md](language_conformance.md)). The target of a procedural `assign` is
  written.
- **An `always_comb` or `always_latch` leaves out what its block and the functions it calls write**
  (LRM 9.2.2.2.1), where the write's part is named exactly (below) and a read of that part is taken
  out whole or by bits. A read of all of a value, by its name or by a select of every position, is
  taken out where one write is of all of it, and stays where the writes are each of a part
  ([language_conformance.md](language_conformance.md)). An `@*` keeps them, since another process's
  write of what it both writes and reads changes what it computes (LRM 9.2.2.2.2).
- **A name the text only writes is in no list, but for the actual of an `output` formal in an
  `@*`.** The target of an `=` carries nothing in. Neither does an `output` actual, which receives
  the formal's value as the call returns (LRM 10.8, 13.3), and an `always_comb` and a wait, which
  list what is read, leave it out; an `@*` lists it, since the clause names what appears "in
  subroutine calls" among what it includes (LRM 9.4.2.2). The target of an assignment operator or an
  `++` / `--` reads the value it replaces (LRM 11.4.1, 11.4.2), and an `inout` or `ref` actual is
  read too, so each is listed ([language_conformance.md](language_conformance.md)).
- **An `@*` leaves out a variable its statement uses only to control its `for` loops.** Assigned
  before every read, it carries nothing in, so leaving it out changes how often the statement runs
  and never what it computes, and two statements looping over one shared variable settle instead of
  waking each other for ever. A control variable the statement names outside its loops stays.
- **A default is the callee's code, not the call's text.** An argument a call leaves to its default
  is evaluated where the subroutine is declared (LRM 13.5.3, [callable.md](callable.md) invariant
  12), so an `@*` and a continuous assignment, which read only the text they hold (LRM 9.4.2.2,
  10.3.2), read no default, and a wait hears one through the evaluation that reaches it.
- **What a body accesses is a summary of its definition, read without running it.** Each procedure,
  drive and function states once, as data its unit emits with its code, what its text reads,
  compares, declares static and writes, and the calls it makes; the run reads that summary against
  the object the body runs on, as a debugger reads a location expression against a frame. A call
  names its callee directly, or by its place among the functions the callee's scope publishes or an
  interface class requires, so a callee another instance realizes is found as a dispatch finds it.
  Each part is stated by the positions that number it, settled where the body is lowered by the rule
  its own selects are numbered by (LRM 7.4.5, 11.5.1), each a number or, where the objects built
  from one text each name their own -- through a genvar, a parameter of a shared body -- the member
  each object computes it into from its own values as it is constructed, which the walk and a wait
  read there. The one code a summary names is the observation of a part only a comparison of its
  value tells changed, which a list of what wakes a procedure watches, and only a body that compares
  a part has one. What a summary states depends on nothing but its text and what it runs on -- its
  object, or, for a function run on none, the instances its class belongs to (LRM 6.22) -- so it is
  read the first time the walk reaches it on that, and reached again -- through a cycle of calls or
  by a second path -- it states nothing more: collecting costs what the functions reached state,
  never how many paths reach them. Each default the call leaves is part of what the call reads and
  writes, so the summary of the body evaluating it is read the same way, whatever its formal's
  direction: it states what its text reads, the place an `output`, `inout` or `ref` default names,
  read or written as the call does, and the calls it makes. A task has no summary: its body
  suspends, and neither a wait's evaluation nor an implicit list follows a call into it (LRM 9.4.2,
  9.2.2.2.1). A DPI-C import is a function the list follows: its foreign body states nothing, and
  its defaults are its declaring scope's (LRM 35.5.4). A call on a class object or through a virtual
  interface adds only the arguments its caller wrote (LRM 9.2.2.2.1): the clause analyzes such a
  call as no function, so its body adds nothing and nothing it declares is left out, and its
  defaults, which the object evaluates, add nothing, as a task's and a construction's do not, a
  reading the standard does not settle ([language_conformance.md](language_conformance.md)). The
  list follows no handle, so it is collected once at time zero, each place listed once, and no unit
  reads another's body (`north_star.md` invariants 4 and 5).

### Who evaluates

A wait is decided by its process: a change to anything its last evaluation reached makes the process
a candidate, and it evaluates the expression and the qualifier once, compares, and waits again on
what that evaluation reached (LRM 4.5, 9.4.2, 9.4.2.3). Where the expression and qualifier read
nothing but storage elaboration bound, the change decides instead, evaluating them where it lands:
LRM 4.7 permits that schedule, and such an evaluation does nothing, fails in no way and depends on
no process, so nothing can tell it from the process evaluating. It saves resuming a process to learn
a change was no event -- every falling edge of `@(posedge clk)`. Where the expression is itself one
part of such storage, reading it cannot fail, and a write that changed the part can say so (below),
that write decides the event: any change, or an edge, which it reads from what the part's least
significant bit held before and after (Table 9-2). The leaf then compares nothing and holds at most
its qualifier, read once the event occurred, and a write that made no such edge does not visit it. A
leaf over any other value -- an expression over parts, or a part no write can say changed -- is a
candidate at any change there and compares its last value by Table 9-2 in the code compiled for the
wait. A leaf that compared for itself would go stale the moment a write skipped it: after `0 -> 1`
and a skipped `1 -> 0`, it would read `0 -> x` as `1 -> x`, a negedge, and miss the posedge. So
every write reaching such a bit says what it held, which is why a run written over an array a wait
watches inside keeps the array ([`storage.md`](storage.md) invariant 13). Which side a wait is on is
a question about the expression, answered as clang's `Expr::HasSideEffects` walks: a call, a write,
a read through a handle or a virtual interface, a property read, or what may fail as it is evaluated
-- a member of a tagged union, whose tag may name another, a conversion of a stream of bits, and one
of an array whose size the run decides to a fixed size -- makes the process decide. Evaluating any
other expression at the change fails LRM 4.5, which makes evaluation an event of the waiting
process: the writer would run the waiter's calls, writes and failures on its own stack, and a call
writing what it watches re-enters its own evaluation. An `expect` has its property evaluated for its
process while the process waits, so its wait evaluates the clock at the change even where that may
fail, and a failure ends that evaluation and the run, never the writer.

The one evaluation states what it reaches, because a second evaluation runs a function's effects
twice. Every function and class constructor takes one more parameter, the report of the evaluation
it runs in, and hands it to each call and construction it makes; an ordinary call hands none. Handed
one, a body states the cells its text reads as it is entered, from the summary of what it accesses
(above) -- whole, however it branches, which LRM 9.4.2's permission to reevaluate covers, and none
of its callees', since a callee that runs states its own -- and each object it reads a property on
and each interface variable it reads through a handle as it reaches it. A function is compiled from
its body in two forms, and in a third where a constant function call (LRM 13.4.3) may call it: the
one every call, dispatch slot and export reaches, which states nothing and, handed a report, defers
to the form that report asks for; the recording form; and the form a constant function call runs,
which acts on nothing but its value and is asked for by the report such a call hands, one into which
nothing is stated (`mir.md`). Only the first is reached by name, so the others have no name of their
own anywhere a call is resolved. Units compile apart, so what a callee reads can only be stated by
the callee as it runs (`north_star.md` invariants 4 and 5). Foreign code is reached only through the
exports it calls, and a parameter cannot cross the foreign boundary, so an export finds the
evaluation in progress from the running execution -- the one place the report is found rather than
handed. What no wait can watch fails the simulation at the wait that reached it, as the design's
run-time error, and leaves the function compiling as before.

A wait watches what it read and keeps none of it. Handles keep an object (LRM 8.29) and a wait is
none, so an object nothing else refers to ends, and its end tells the waits on its properties
nothing, since nobody can write what is gone. A handle's last value is a weak reference to the
object, so one made where an expired one lay is another value. An object a weak reference answered
is watched for its expiry, which changes what the reference answers (LRM 8.30.3); its waits are told
once the execution running at the expiry hands back control, in the slot it expired in, never during
the destruction, since a wake can run the design's code at once.

### What a write tells

A write raises one update, on the declared variable it reaches or on the innermost object its place
dereferenced, whatever depth it landed at ([`storage.md`](storage.md) invariant 12); which one is
resolved at run time where the place goes through a handle or a reference. The update says which
part it reached. A part of a variable is named by the path of steps that reach it -- a member of an
unpacked structure by its index, an element of an unpacked array by its ordinal (LRM 7.2, 7.4) --
ending at a range of bits inside a packed value and at a range of elements for a slice (LRM 7.4.1,
7.4.5). Two paths concern the same storage exactly where one is a prefix of the other. A path holds
a bounded number of steps; past the bound, at a select no step stands for (an associative array's
index, LRM 7.8), and from a queue or dynamic array a reference points into -- whose element is not
its position (LRM 13.5.2, 7.10.3) -- the path ends and is inexact, covering more than the source
wrote, so it misses no write and no wait; a procedure's own write is taken out of its list only
where its path is exact. No layer states where a part lies: HIR states the select the source wrote,
MIR a variable and its steps.

A variable keeps its waits on a tree shaped like its parts, each node made when a wait first needs
it. A range of bits or of elements is a part as much as a member is, so a node keeps, beside the
waits on all of its value, the waits on each range of its positions some wait reads, one set of
waits per range. A range of every position its type gives is all of the value, so a wait on
`a[31:0]` is one on a 32-bit `a` and needs no range kept. A write that changed something tells the
waits on the part it reached what it did there, the waits on what that part lies in which element or
member of theirs it went into, and the waits inside it whether their part changed; at each node it
visits the ranges holding a position it moved, and waits anywhere else are not visited. The
requirement is twofold: a process waiting on part of a variable is woken by a write exactly when the
write reached some of it, which an implicit sensitivity is owed because its list is stated part by
part (LRM 9.2.2.2.1); and a write costs what it wrote and the waits on what it wrote, never the
other waits on the same value. A range of one position, which nearly every such wait reads, is kept
by its position in a page of neighbouring positions that marks which of them a wait reads, so a
write goes from each marked position it moved to the next and asks nothing of the rest. Longer
ranges at a node are found as a split interval map finds them: the positions are cut into pieces at
both ends of every range, and from each moved position the write goes to its piece, tells the ranges
covering it, and goes on from the piece's end. A range read for the first time splits only the
pieces holding its two ends, so adding it costs the pieces it covers.

Most waits on a range are the reactions of a design's combinational logic, which a change of the
range queues with nothing asked and which stand there for the whole run. Once time has advanced, the
first change told at a node lays those out in one array, from positions to the reactions reading
them, and a change walks that, visiting no wait on the way, as a graph's edges are laid out in one
array once they are known. The array is by the word of storage, since that is what a change knows: a
word's bits before and after say at once which positions moved, and from each of those the walk goes
to the reactions reading that position alone, and to those reading a longer range it lies in. So a
change costs the words it reached, a test of each longer range over a word it moved, and the
reactions it reaches. Neighbouring words the same ranges cover whole are laid out once, so the array
follows the ranges read and never how many positions they cover. A reaction reading two of the
positions moved may be reached for each, which queues it once. Where every wait on less than the
whole variable is of this kind, telling a change of it runs nothing of the design before the waits
on all of it are told, so none of what guards a telling that may run a process is asked for. The
lists of waits stay the one statement of who waits. The array is made from them alone; a wait of
that kind that joins, or leaves while its reaction goes on, drops it, and the next change makes it
again. A reaction that has ended may stay in it, since reaching one queues nothing. Before time
advances the lists answer, since processes are still enrolling between one change and the next. A
wait that comes and goes, one for a process that is no reaction, and one told per interval stay in
lists of their own at the node, so a process that stops and waits again never drops it.

Where writing a part changes more than the part, the written path stops sooner than a watched one:
every member of a union is one storage (LRM 7.3), so a member's write reports the union, and a
character's write reports the string. A written path is therefore a prefix of every watched path it
can change, and the walk reaches every wait the write can affect.

Nearly every wait puts something in a queue whenever the whole variable changes, with nothing asked
-- a reaction, or the update of what an object's carried drives give -- so a place keeps those, all
placed into one queue, in a list of their own, whatever else observes it. A write that changes the
value walks that list, placing each that is not already queued and asking nothing, and where the
list is all the place has, it overwrites the value where it is, as an async runtime's change
notification compares and writes in place and notifies with no value. So an observer of a rarer kind
costs what telling it takes, and adds nothing to what each wait of the list costs.

**A whole write asks three questions, each of the one thing that answers it: whether something else
decides the value the variable shows, whether that value changes, and who is told that it did.** The
first comes first, because what a continuous driver gives beneath a takeover is kept, and shown once
released, though it equals what the variable shows (LRM 10.6.2), so a compare made before it would
lose the value ([`net_resolution.md`](net_resolution.md)). The order of the other two is a cost and
never a result. Beginning or ending a takeover never changes which waits are told, and a further
kind of observer changes nothing in a force, a release or a driver's write. _Serves LRM 4.3, whose
update event is a change of the value a variable shows, whichever source gave it._

**A place with nothing attached to it is its value and one word, and a write of it is a store.**
Whatever makes a write more than that -- a wait, a sampled read, a takeover -- is reached through
the word, so every write asks the word before anything else, however it reaches the place -- a whole
write, a write into a part in progress, a write through a reference -- and what is rare takes
nothing from a place without it. Where the word is zero the write is the steps to its part and the
store: it keeps nothing and tells nothing, as a borrow guard whose flag says no borrow is out is a
test and a store (Rust's `RefCell::borrow_mut`), and as LLVM tests `HasValueHandle` before it tells
any handle of a value. The low bits of the word say what the rest of it is, as Rust's `Once` and
`RwLock` keep their state in the low bits of the pointer to their waiters: the head of the list
above, or a record of everything attached; whether a takeover was ever begun, which a write asks
before it compares; and whether the place shows its own sampled value (`assertions.md`), which a
sampled read asks. The takeover's bit is set once and never cleared, since whether one overrides a
write now is the takeovers' own to answer, in one place. Where something is attached, who exactly is
told may lie elsewhere, and most writes of a large design give a variable the value it already
holds, so what reads less comes first: a value that lies in the variable at a bounded size is
compared, and an equal write ends having read the variable alone; a value held as words of a
run-time width, or laid out by its type, whose compare costs its size, is compared only once someone
is known to be told. A write that gives a value to a part of a watched variable compares the two
where the part lies, which costs what storing the value would, and an equal one ends there with no
write opened. One that changes the part, or that cannot say what the part will hold until it is
made, asks what observes the variable before it modifies the part, since what a sampled read or a
per-interval observer is answered from has to be kept first. Bits that change in an integral part
are read and stored in the words they lie in, and what is told of the change is what those words
held before and after, so a write of bits costs its words whatever the part's width. The test of the
word stands where the write is made, so each target has the library's answer to it written there
rather than called: the C++ backend by the library's own templates, the execution backend by the
library's entries, which an optimized build with the library's bodies in reach inlines.

The update stands first in the list, as it runs first, so the walk places it ahead in the queue,
then links the reactions it wakes onto the back one after another and closes the queue once, at its
end; a kernel's wait queue keeps its priority entries at the head for the same single walk. The
record -- that list, the tree of every other wait, the originals a per-interval observer is told
from, what a sampled read answers from, a variable's takeovers, and who uses the place and is still
to be told before it is acted on (below) -- is made the first time anything but the list is needed,
and kept for the place's life. Only one made for the last of these alone is not: the place leaves it
once they are told, so the writes after that cost what they did. A part keeps its waits apart by
what each waits for -- any change of the part, or a posedge, a negedge or either edge of its least
significant bit (LRM 9.4.2) -- as a signal keeps an event for each, and a change visits the waits
for an edge only where that bit made it. An edge wait is enrolled on the part its control names, and
the rule that it reads that part's least significant bit is applied once per part, as a change is
told to it. Where a select reaches below what it selects within, that bit lies outside the storage,
where no write moves it (LRM 11.5.1), so the wait is enrolled on none of the part, which is settled
with the part's other numbers. A write tells the list first and then part by part -- each part
holding the one written, that part, its ranges, the parts inside it -- one kind of wait after
another; where every wait on less than the whole is a reaction the change queues, it tells the
ranges first. So a change costs a constant at each part that holds waits and one for each wait it
visits: whether a wait for an edge is visited is a test of the one bit, and a part holding no wait
of its own is passed over.

**The order one change's waits are told in is promised in three things only, and nothing may rely on
more.** The standard leaves it to the tool (LRM 4.7), and an order across kinds would have every
change compare its waits for the sake of no reader. Executions stopped at one event control are told
in the order they stopped there, and the drives of one clocking block rely on that to land in order
([verification_constructs.md](verification_constructs.md)); the update of what an object's drives
give runs ahead of what the change wakes, since it is part of the change; and the turn of the
processes that wait together for a posedge, a negedge or either edge of a part (below) is told ahead
of the other waits for that edge of it, so they read what stood before any of those wrote. What has
to happen in the order of the source keeps that order itself, as an effect keeps its turn (below).

What the write compares, and where it can say only that a part may have changed, is
[`storage.md`](storage.md) invariant 13; a write of bits of a packed value tells each wait which of
its bits moved. An observer that answers for a value compares for itself, and so does an implicit
sensitivity on a part whose change no write can tell: one inside a value whose type states no parts
-- an element of a queue, a dynamic or an associative array, a character of a string, a member of a
union -- one further in than a path's bound (above), and whatever a `ref` formal names, whose actual
may lie in one (LRM 13.5.2). The leaf watches such a part as an event control watches an expression,
reading its select afresh at each candidacy as a read of the tool's own, which reports nothing a
read by the design would -- an entry an associative array does not hold raises no warning (LRM
7.8.6) -- so the process runs where the part's value changed and nowhere else (LRM 9.4.2, 11.5.3).
An `always_comb` or `always_latch` keeps its list for as long as it runs, so it watches that way
only a part of a cell of the design; a part of a variable a body declares, which ends with an
activation the list outlasts, wakes it by being reached.

So what a change is measured from has one holder per kind of observation: an observation of storage
asks the write, which holds what it replaced, and so does an event control whose expression is one
part a write can say changed; an observation of any other expression's value keeps that value
itself; a per-interval observer is told from the originals its interval keeps (below). The engine
keeps no earlier value of anything.

Where a wait on a place watches is asked of the type that stands for the place's storage, and every
place a wait or an access report names is handed to that one question however it was reached: a
variable's cell answers itself, a net what it shows its value through, and a reference the member it
was bound into, so a wait built on a port follows a force on it (LRM 10.6.2). A place that is no
variable, net or reference is storage nothing is told a write to.

### A build that coalesces combinational updates

Every write is told to every wait as it is made (LRM 4.3, 4.7), but for neighbouring writes no wait
can tell apart (below), and with one exception a build asks for: in a design built to coalesce
combinational updates, where an `always_comb` or `always_latch` writes what another reads, the
reader is triggered by the net change the writer's execution leaves of it (LRM 9.2.2.2). Each
execution of such a procedure is an interval, and one interval is open at a time. A write announces
the part it modifies immediately before it lands, with no code run between. Where an interval is
open and a per-interval observer watches the variable, the variable keeps that part's original,
unless it keeps one of a part holding it already, and the write is accumulated: a per-change
observer is told it as it lands, a per-interval observer only when the interval ends, from the
original against what the part then holds, so a value written and written back within one interval
wakes nothing. What is kept follows what the writes touched: a write of bits of a packed value keeps
the words those bits lie in, the words kept of one value forming one run from the first the interval
modified to the last, and a member of an unpacked union keeps the union every member reads; an array
whose size the run sets is kept whole before a write that can change its shape -- a write of an
associative array's entry, which may make it, or of a queue's element one past its last, which
appends it -- and an element it already holds is kept as any other part. A part a path names
inexactly -- past the bounded depth, or through a reference into an array whose size changes -- is
never kept itself; it is accumulated only where a part holding it is kept, and told as it lands
otherwise, its reader comparing the part's value as above. A class property's write, and any
occurrence that is no write of a variable, are told as they land.

The interval ends as the execution ends, and whenever such a reader begins or stops listening --
armed, stopped or started again, or moved by a force or a release while it waits -- so none is told
what changed before it listened, nor misses what changed while it did. It ends for every
per-interval observer at once, which is the dialect's stated limit: a reader beginning or stopping
to listen while another procedure's execution is under way cuts that execution's interval in two, so
a change the whole execution cancels can be told, and its reader run once more.

Such a reader is left out of the changes that cannot matter to it as any other process is (below),
and leaving a wait or taking one up again for that ends no interval. It leaves once its own
execution has ended, when no interval is open. A write of another's execution may bring it back to a
wait, and the variable has kept its originals since that execution began, whoever listened, so the
reader is told as the execution ends exactly what it would have been told had it never left. Cutting
the interval there would tell every other reader a value its writer may still take back. A name that
comes to be kept in a place of its own meanwhile (below) is there from what it showed, and filling
the place is no change, whatever the place held when a name was last kept in it.

### One membership primitive for every wait and queue

One membership primitive serves every target a wait or a queue enrols on -- a cell, an object, a
named event, a cancellation, a fork's parent, a process's termination, a region queue: an intrusive
ring the target closes through a link of its own that is no member, whose member unlinks itself
without naming the target, and whose fields mean what its target says. The ring is what lets a later
slot's queue join the current one in constant time. What decides whether a change is an event is one
object for each expression a wait watches, which every membership enrolled for it holds a share of,
never a copy of its own. A target that needs an operation the ring lacks is a reason to revisit the
ring; a second primitive beside it puts two kinds of membership in every list the scheduler walks.
An array made from such lists for a change to walk is no second primitive: nothing enrols in it, and
it is dropped once the lists it was made from differ.

## The engine is a mechanism, not a semantics holder

The engine does three things: it holds queues of runnable executions, it runs them, and it parks
each one on whichever queue the code it just ran asked for. It never inspects why an execution
stopped or what it waits for, and the one fact it reads of what an execution represents is whether
its next evaluation is a call of a reaction's pass alone, which the reaction keeps as what decides
it changes, and of such a reaction the rank the run gave it, which says where in a pass it runs as a
region says where in a slot. A coroutine frame is opaque to it, and so is what a reaction's pass
does.

Construct semantics live entirely in what an execution waits for. Each suspending construct builds
one of those for the body to stop at, and the one stop hands the wait what stops, which the wait
places where its construct carries on -- at once, on an occurrence, later in this time step in a
named region, or at a time -- through a small fixed set of construct-neutral scheduling verbs, as a
C++ awaiter's `await_suspend` is handed the suspending frame and a timed wait in SystemC notifies
its process's own timeout event. What comes back from the wait is only whether the execution
stopped, never where it goes, so a stop costs the one placement and no second dispatch over where
the wait placed it. What those verbs take is a **placement** -- which time slot, and which region of
it -- because that is what an LRM 4.4 event is: a time, a region, and the thing to do there. A stop
places its activation; a satisfied wait wakes it into the current slot, in the Active region of its
thread's region set (Reactive for a program's); a spawning construct may adopt a coroutine and place
it; and a construct may ask that the simulation stop. The verbs name _where and when_ a handle
becomes runnable again, never _why_. Distinct constructs -- a delay, an event wait, a task enable --
bottom out in the same verbs, and the engine cannot tell them apart.

Taking the placement as an argument rather than encoding it in the verb's name is what keeps the set
complete. A verb per combination covers points of that space and leaves the rest unreachable, and a
missing combination is invisible, because it is the absence of a name and nothing reports a name
nobody wrote. A nonblocking assignment carrying a delay wants the NBA region of a later slot; a set
that can say "a later slot" only about the Active region has nowhere to put it, and says so by being
silent.

This is the division a host event loop draws: the loop runs its queues and knows nothing of the
timers, I/O, or callbacks that fill them; the meaning lives in the APIs that enqueue, not in the
loop. The payoff is additivity. A suspending construct is added by writing what its execution waits
for, which schedules through the existing verbs; a process-spawning construct may also add one
construct-neutral verb (adopt a coroutine and schedule it). Either way the engine gains no
per-construct branch.

**Invariant:** the engine branches only on queue and region, never on the kind of construct an
execution came from, because what a construct means lives in what it waits for. A per-construct case
inside the engine's resume or dispatch path fails that additivity, and so does a note an execution
leaves for the scheduler to read in place of a placement. When a construct seems to require the
engine to ask "is this an X?", the neutral verb set is missing a primitive -- add the primitive, do
not teach the engine the construct. Which region set a thread runs in is not such a note: the
standard places a thread by it as it places one by time (LRM 24.3.1), so it is part of the
placement, chosen where the placement is and never read by the dispatch. Nor is where a satisfied
wait places an execution: in the Active region of its set, as every thread is; in the Observed
region, where a clocking event's process runs what its concurrent assertions evaluate at each tick
(LRM 4.4.2.5, 16.5); or at the occurrence itself, once every wait it reached has been asked and
before the execution that made it occur goes on, which is where Lyra takes a clocking block's
samples, as its event is processed (LRM 14.13), and how a covergroup is sampled on its event (LRM
19.3). It is held beside the region set, chosen where the execution is started and passed on to
nothing it starts, and read by the one verb that wakes; an asynchronous runtime holds the same
choice in the same place, as the dispatcher of a coroutine's context, one of which resumes a
coroutine in whatever resumed it. The executions an occurrence wakes there run, of those stopped at
one event control, in the order they stopped there, which stopping at it again never changes, and a
wait first made from inside the occurrence enrols behind every one already there, so they keep that
order across every occurrence they wait out; the placements they then make into one region of one
slot run in the order made. A clocking block's drives rely on exactly this to land, of those
maturing together, in the order they were made (LRM 14.16.2;
[verification_constructs.md](verification_constructs.md)). Running it only once the waits have all
been asked is what an event library does when it copies its listeners before calling them: no code
of the design runs while the list it was reached through is walked. What follows a place it does not
show -- a driver giving a net the whole of an object the net does not show, or the storage standing
for a place while a procedural continuous assignment covers part of it -- writes there too, before
any execution the occurrence woke: its write is an update of its own, so a wait the occurrence
reached judges the occurrence by what it left, an `iff` included (LRM 9.4.2.3), and everything run
at it reads what follows from it.

## Deferred work is a closure submit, not a suspension

When a process needs an effect to happen later -- a non-blocking write to a signal, a nonblocking
event trigger, a postponed `$strobe` print -- it does not yield. It snapshots its inputs into a
closure (see `mir.md` for the MIR-level shape) and submits the closure to a placement, then keeps
running. A submit takes the same placement a suspension does, which is what lets a nonblocking
assignment carrying a delay reach the NBA region of a later slot (LRM 4.4.2.4, 10.4.2) with no
second mechanism.

A deferred effect made by suspending the process fails LRM 10.4.2, which commits a nonblocking write
in the NBA region of its slot wherever the process is by then: a process doing `q <= d; #5; ...`
would be held at `#5` until the write committed.

**Forbidden:** routing deferred writes into per-signal queues. It fails LRM 4.6, which performs a
slot's nonblocking writes in the order they were made; every closure is submitted to one region
queue, so commit order is the region's, not a function of which signal a write targets.

### Neighbouring updates share one closure

**Nonblocking assignments standing next to each other in one statement list are performed by one
closure, in the order they are written, where each does nothing but read and put one update off**:
it carries no control, and neither its value nor its target calls, writes or may fail. What an
effect costs the run -- its storage, its place in the region, its end -- is the same whatever it
does, so a block writing thirteen fields of one element would otherwise pay it thirteen times, more
than the writes themselves cost. LLVM's OpenMP optimizer merges neighbouring parallel regions on the
same grounds: starting one is what costs, and nothing between two can tell.

Nothing observes the difference. Between two such statements nothing is written, called or waited
for, so putting the first update off after the second has read changes no value; and two closures
would run one straight after the other, since a process either wakes runs only once the region's
effects are done. Since nothing is written between them, what two of them read alike is one value,
and the closure keeps it once: the address of the element and the indexes naming it, for the
thirteen fields. A statement whose value would take what the closure keeps past a bound starts
another closure instead, so sharing never makes one too large for the storage the run keeps for its
effects, whose alternative, an allocation from the system for every effect, costs more than sharing
saves.

Every update is still an event (LRM 4.3), so the closure is submitted with how many it performs, and
a slot's limit on events counts what the source schedules.

### Neighbouring writes of one variable are told once

**Writes standing next to each other that change separate bits of one packed variable are told to
what waits on it as one change, wherever a change does nothing to any wait but put it in a queue.**
Each is an update event of its own (LRM 4.3), and telling each costs what waking does rather than
what writing does, so a register written field by field would cost its readers once for every field.
What is only queued looks at the variable after the last of them, and is queued once however often
it is reached, so it cannot tell one change from several.

Everything else may tell, so the variable is asked before the writes are made, and they are made one
at a time where it answers so: a covergroup samples between two of them (LRM 19.3), a wait for an
expression sees a value the last write takes back (LRM 9.4.2), and beneath an override the variable
does not read as what its driver wrote, which its release shows again (LRM 10.6.2). Who waits is
known only while the program runs, which is why the question is the running program's. Two writes
naming one bit are never told as one whoever waits, since the bit may change and change back, and a
wait for the variable is owed the first change. A loop that moves bits one pass at a time writes
them as one run on the same answer.

### How long an effect lives, and where it is made

**An effect lasts exactly as long as its region holds it, and is made where its region's keeper
says.** Every execution schedules an update of its own (LRM 4.9.4), from the statement until the
region runs it, and every effect a region holds -- the program's and the library's own alike -- ends
there. The region ends each once it has run or, never run, once the region's effects end. Each is
made in bytes the run keeps for its effects, which go back once it has ended, so what is held
follows how many effects are pending at once and never how many times they are due at, as SystemC's
kernel keeps its timed events on one free list. A pass owns what it runs alone; what is submitted
meanwhile goes to the region it is due in, never into the pass, whose own effect alone may hand it
more to run in that effect's place. A later slot's effects become the current slot's, and a region's
become those of a pass of it, by joining two orders, with nothing moved. An effect keeps the
procedure whose operation made it, a timer the one that owns it, and what is owed at the end of the
run the one that asked for it, and whatever runs one of these publishes that procedure for the
extent of what it runs, so a report made while no process runs names the instance a report of that
procedure names (LRM 20.10), a process that has ended included. Each keeps it as that one word,
since an effect is made on the nonblocking path. The scheduler keeps no place in the source: a
nonblocking update and a `$strobe` body are closures of the program, whose own calls hand theirs,
and an effect the library itself defers and that can report keeps its place in its own capture and
binds it when it runs.

### Effects land in the order their statements ran

**Updates that land together land in the order the statements making them ran, whatever decided when
each lands** (LRM 4.6, 10.4.2). A control only says which slot an update lands in (LRM 9.4.5), so
`a <= @(posedge clk) 1; a <= #5 2;` leaves 2 wherever the edge comes at the time the delay names,
and which of the two joined the region first says nothing. An effect therefore takes its turn where
it is made and keeps it, and a region runs its effects by turn, as the JDK's scheduled executor
gives each task a sequence number to break ties among those due at one time.

Nearly every effect joins its region in its turn already -- one due in the current slot joins as it
is made, and a later slot's effects became that slot's as they were made -- and only one due on an
event, which joins once the event comes, can join out of turn. So the count of turns moves on only
for an effect due on an event, every other takes the turn the count stands at, and effects of one
turn run in the order they joined. A region keeps the turn once for each run of effects that joined
one after another in it, so an effect holds nothing for its turn, and one that waits for nothing
pays a comparison with the run it joins. A pass that finds more than one run puts the runs in order,
so what the order costs, in time and in bytes, follows how many effects came due on events.

### A deferred body runs on no thread

**A deferred body that evaluates what the source wrote runs on no thread, in what it took where it
was made.** A `$strobe`'s arguments, a tick of a concurrent assertion in procedural code, the
settling of a clocking block's output at the end of a pass, and a covergroup sampled under `strobe`
run code of the design once their region runs them, with no process running, and that code asks what
a process's code asks: which generator it draws from, whether its thread may schedule past a
function's return, which calls it is in, which a `disable` finds it by, which foreign calls. The
standard names no thread for any of them, so each runs on no thread, as a static initializer does
(LRM 18.14.1): no initial or always procedure created it, it belongs to no program,
`process::self()` answers null and `disable fork` ends nothing. What it runs in -- the procedure,
the seeds and the region set an execution of no lineage started where it was made would take, and a
generator what made it hands over -- is taken there and captured by the body, as an asynchronous
runtime's callback captures the context it was scheduled in and runs inside it, and the body opens
by entering it until the effect running it returns. A nonblocking update applies values already
evaluated and takes none of this, so no effect grows.

What is handed over to run where no thread runs it -- this body, and the executions of no lineage
below, the wait of an update due on an event and a deferred or concurrent assertion's action --
draws from a generator made from the giver's state and how many it has handed over since it was last
seeded, without stepping it: handing work over is neither a draw nor a thread creation, so it moves
nothing the giver draws (LRM 18.14), and it depends on the giver alone, never on the order other
threads ran in (LRM 18.14.2).

### Once the Postponed region is reached

**Once the Postponed region is reached no earlier region of the slot runs again** (LRM 4.4.2.9), so
the Postponed region runs what is placed in it while it runs, a final deferred assertion's action
among it (LRM 16.4.1), and a placement into an earlier region of the slot is the design's error,
reported once the region has run. A violation report made there matures there -- it belongs to the
process that made it ([runtime_model.md](runtime_model.md)) -- since the slot has no Observed region
left and the active set can glitch no more; an observed deferred assertion reached there has no
Observed or Reactive region left and is refused at its statement. Once the simulation is over no
region runs at all, so a violation report or a final deferred assertion made in a final procedure
matures, and acts, as it is made, and an observed one is refused as in Postponed. How a deferred
report matures and is withdrawn is `assertions.md`'s.

### What an effect is and when it is due

**What an effect is and when it is due are two questions, and only the second decides the shape.**
The standard writes the second one the same way wherever it appears: a nonblocking assignment and a
nonblocking event trigger both name an optional delay-or-event control and both land in the NBA
region of the slot it names (LRM 9.4.5, 15.5.1). So the deferral is one envelope taking whatever the
effect is, and a construct that gains a deferred spelling adds no placement machinery of its own.
What the effect acts on is fixed where the statement stands, as a nonblocking assignment's target is
(LRM 10.4.2): a nonblocking trigger reads its event there and triggers the object that event named
then, whatever the variable names by the time the effect runs. One statement's whole effect goes in
one of these, however many places it writes -- a destructuring left-hand side (LRM 11.4.12) included
-- which is what makes a control it carries read once rather than once per write.

### An effect due on an event is waited out by an execution of no lineage

**Where the slot is not yet knowable, an execution waits it out and the effect is handed over with
it.** An effect due on an event (LRM 9.4.5, 15.5.1) has a region but no slot: which slot it lands in
is whichever one the event happens in, and nothing where the statement stands can say. The effect
itself is the same closure as under any other control, made where the statement stands, with what it
writes and where frozen there (LRM 10.4.2), and it takes its turn there. Beside it the statement
makes an execution whose whole body is the control, and hands both over in one submit; once the
execution has waited the control out, the effect joins the NBA region of the slot it finds itself
in, in its turn. The execution is run up to its wait as the statement is reached, before the process
carries on: the control is executed by the statement, so a change the process makes straight after
it is an event for the wait, and a run-time error evaluating the control before the wait begins is
the statement's, raised in the process. Once it waits, an error is its own. A repeat count
(`repeat (n) @(ev)`) is read once at the statement and is a loop around the wait. A `disable` that
reaches the process does not cancel a pending update -- LRM 9.6.2 leaves the outcome open, and this
is the answer an update carrying a delay already gives.

That execution belongs to no lineage. The standard makes no process of a pending update, so nothing
that names processes may find it: `wait fork` does not wait for it and `disable fork` does not reach
it (LRM 9.6.1, 9.6.3). **Forbidden:** giving such an execution a parent to reuse the spawning path,
which fails LRM 9.6.1 and 9.6.3 by putting the update under process control the standard never put
it under. A membership naming a closure rather than an activation fails the single membership
primitive above, since every consumer of a fired membership would branch on which it got.

An assertion's action is another execution of no lineage. Its placement is known -- Reactive, or
Postponed for a final deferred assertion -- and what runs there is a procedural statement (LRM 16.3,
16.4, 16.14.1). One that may wait is started as an execution rather than called, and run to its
first stop at once, since nothing in the region runs ahead of it. One that cannot -- a `$display`,
an `$error`, a function call -- is called to its end on the region's own stack, as a C++ function
runs on its caller's frame; whether a statement can stop is read off the front end's tree as it
becomes HIR, as clang marks a function a coroutine only where its body awaits. Such a call is still
a process of its own (LRM 9.7): `process::self()` names it and finds it finished afterwards, and a
function it calls may not schedule what outlives it (LRM 13.4.4). Its process is made only when
something asks for it, as a reaction's is, since nothing can reach it otherwise.

A covergroup sampled on its clocking event is a third (LRM 19.3): `new` starts it, the standard
makes no process of it, and each occurrence of its event runs it in place, once every wait the
occurrence reached has been asked and before the execution that made the event occur goes on.

### What a function may schedule past its return

**What a function schedules past its return is checked where the statement is written, against the
thread calling it.** A function may schedule what takes effect after it returns -- a nonblocking
assignment, a nonblocking event trigger or a clocking drive, under any control, and a
fork-join_none, the statements LRM 13.4.4 names -- only where the thread calling it was created by
an initial or always procedure, or a fork of one, and it is an error otherwise (LRM 13.4.4); the
final procedures' thread and code that runs on no thread are neither. Whether a statement runs
during a function call is fixed by where it is written, and which thread calls the function only by
the run. So the lowering states the question as an operation of its own ahead of each such
statement, once ahead of those whose updates one closure performs, in a body that runs as a function
call, and the runtime answers it from what created the running thread. The submit itself asks
nothing, because the same statement outside a function is never refused -- an assertion's action may
write `x <= 1` directly -- and one thread runs both, with no record of how deep in calls it is.

### An effect a later event can take back is a timer

**An effect a later event can take back is a timer, held by whoever owns it.** A continuous
assignment carrying a delay schedules each new value to propagate, and a different value computed
before it lands deschedules it (LRM 10.3.3). So that propagation is one event at most, which arming
again replaces: the owner holds a timer that is itself the queue node, linked into the region queue
of the slot it is due in and unlinked when replaced, as a stopped activation is withdrawn. A slot
left holding nothing is then passed over as any slot whose events were taken back is (LRM 4.5). This
is the timer of an event loop -- Linux's `mod_timer`, asio's `expires_after` -- rather than a
counter the generated body compares, because taking an event back is the engine's business and not
the program's. The timer is bound once to what firing does, which reads its owner rather than a
value captured per change, and the delay a value takes among rise, fall and turn-off delays (LRM
28.16, 10.3.3) is a function of the runtime, so a net's own delay can reach the same rule from
inside the net. Where a delay of some steps is due -- the Inactive region of its region set now for
none, that set's Active region at its deadline otherwise -- is one answer, shared with a process
stopped at a delay. The wait an expect statement stops at holds two more, which queue each tick of
its property into the Observed region of the time step it happened in and each change its disable
condition reads into the Active region, and which ending the wait takes back with it (LRM 16.17).

## Region structure

A time slot runs regions in LRM 4.4 order: Preponed, Pre-Active, Active, Inactive, Pre-NBA, NBA,
Post-NBA, Observed, Reactive, ReInactive, ReNBA, Pre-Postponed, Postponed. Of that clause's PLI
regions, these are the ones LRM Table 4-1 places a callback of foreign code in (LRM 4.10, 38.36.2;
[foreign_interface.md](foreign_interface.md)); the rest -- Pre-Observed, Post-Observed, Pre-Re-NBA,
Post-Re-NBA -- no callback names, so nothing is ever placed in them and they are not kept.

### How a slot runs its regions

Preponed and then Pre-Active run as a slot begins, each until it is empty and neither again (LRM
4.5); what is placed in Pre-Active while it runs runs there too. Postponed runs on exit until
nothing placed in it while it runs is left (LRM 16.4.1). Between them the slot repeats one step:
take the earliest region from Active through ReNBA that has anything pending -- or, once the
reactive set has begun and while it holds anything, the earliest of Reactive through ReNBA -- run
it, and look again; and once none of those holds anything, run Pre-Postponed, whose callbacks may
write and so start the step again. Running a region produces work that lands back in the slot -- an
NBA commit wakes a process into Active, a resumed process submits an NBA -- so the step repeats
until nothing between those bounds is left. A slot costs the regions it uses and a pass the work it
runs: a region is run only where the slot marks it as perhaps holding work, so a slot begins with
the active region set unless Preponed or Pre-Active is marked and is over once none of its regions
is, and a pass sets up only the kinds of work its region holds -- timers, deferred effects,
executions.

LRM 4.5 runs two kinds of region. Six of them -- Preponed, Pre-Active, Active, Reactive,
Pre-Postponed and Postponed -- it hands to `execute_region`, which runs each where it stands until
it is empty: an execution placed in one while it runs runs in the same pass, behind what the pass
began with, so a chain of continuous assignments each waking the next settles in one pass however
long it is. Every other region is moved into Active or Reactive as a whole, and what is placed in it
while that batch runs waits for the next move. A pass of such a region therefore runs the executions
it held as it began, as every pass takes its region's timers and deferred effects as it begins; that
is what puts a process resumed by a second `#0` behind the Active work its first one woke (LRM
4.4.2.3), and what makes a pass of Re-NBA one iteration of the loop through it, the iteration whose
drives LRM 14.16.2 settles as one.

Beyond whether its evaluation is a call of a reaction's pass alone, its rank, and whether that call
left anything to let go of, nothing is asked of an execution as the engine runs it. A slot counts
its events, and from the first of its last ones before the limit below -- or from the next execution
once the run has been asked to end -- each execution is checked until time moves on. A checked
execution meets the run's state, so none resumes once the run has stopped, and then the limit.

**A slot is stopped by how many events it has held, and never by the shape of them.** A slot runs
until it is empty (LRM 4.5), and one that never will be is a hang the standard carries on for ever
(LRM 9.2.2.1, 12.7.6). No tool can tell that slot from one with much left to do: two processes
handing each other a million items and two waking each other for ever go through the same regions in
the same order. So the limit is on the work, as rustc's and clang's limits on evaluating a constant
are on the steps taken: ten million events, some seconds of a user's time, unless the run's command
line says `+lyra+event+limit=<count>`, 0 setting none. An event is a process run or an update
scheduled (LRM 4.3), and each pass of a region counts as one, since foreign code alone can keep a
slot going with no process run. The updates count because they are what memory goes to: a clock of
no period piles them up, a `#0` always running ahead of them (LRM 4.4.2.3). What one execution
schedules is finite however much it is, so updates only bring the slot to its last ten thousand
process runs and passes, and a single loop clearing a large memory never has it stopped. Passing the
limit is a limit of the tool (under How a run ends), and the report says how to raise it, since the
design may be right.

Those last runs note which procedures ran, and the report names the ones that ran most. Under each
procedure it names, the report names what wakes it that a procedure named writes, placed at the
writer: read once the slot is given up, from the writes the definitions of the procedures named
state for the order of a pass (below) and the waits those writes reach, as rustc names each step of
a query cycle only once it has found one, from links it keeps anyway. A step is what the text
states, so a write on a branch the slot never took is named as well, and a write of a thread a
procedure started -- a fork's, a procedural continuous assignment's -- is that procedure's, ended or
not. A writer is named as waking itself only as a continuous process, which a change it makes as it
executes runs again (LRM 4.9.1), never as a procedure, whose timing control measures afresh from
such a change (LRM 9.4.2). A process is found waiting only where it waits as the slot is given up,
so a coroutine woken and not yet run is found nowhere. A write through a handle or by foreign code
wakes no one there, since no definition states it, and neither does a nonblocking one, whose update
lands in a region of its own and not in the pass that wrote it. A procedure is told apart there by
the identity the run gave it as it made it, which a thread it forks and an action its assertion
decides carry, so two procedures one macro use wrote at one position are counted as two, as a task
runtime numbers each task it spawns. A corner of the run is noticed by the one count of a slot's
events, which the corner sets where it arises, rather than by a test of every execution, as
SystemC's kernel stops at once by emptying its runnable queue rather than by asking each process it
pops.

```mermaid
flowchart TB
  P[Preponed, where marked] --> PA[Pre-Active, where marked] --> S
  subgraph S [the earliest with work runs, then the scan restarts; a begun reactive set drains first]
    direction LR
    A[Active] --> I[Inactive] --> PN[Pre-NBA] --> N[NBA] --> QN[Post-NBA] --> O[Observed] --> R[Reactive] --> RI[ReInactive] --> RN[ReNBA]
  end
  S --> PP[Pre-Postponed]
  PP -- what it placed --> S
  PP --> POST[Postponed]
```

That one step is LRM 4.5's loop. The reference algorithm writes it as two inner loops, one per
region set, each moving the earliest nonempty region of its own set into that set's first region and
running it again until the set is empty; running the batch a moved region held where it stands
reaches the same order, since what the batch places in its own set's first region runs next, where
it would have run behind the batch, and what it places anywhere else waits as it would have. So work
the reactive set schedules into the active set waits until the reactive set has drained, which is
when LRM 24.3.2 has a design process woken by a program run.

Two consequences carry the weight. A process woken by a blocking write runs while the active set
drains, before the NBA region commits the nonblocking writes issued beside it -- deferring it past
NBA is the classic wrong answer, because the process then reads values that in the standard's order
it cannot yet see. And a process woken by an NBA commit belongs to the slot whose NBA woke it, so it
runs before that slot's Observed region rather than being pushed to the next time slot.

The reactive group (Reactive, ReInactive, ReNBA) is reached only when the active group has drained.
It holds program-block statements, checker code, the action blocks of concurrent assertions, and the
action a matured observed deferred assertion runs (LRM 16.4.1). A `#1step` sample (LRM 14.13,
16.5.1) is taken in the Postponed region of a slot the sampled place changed in, which LRM 4.4.2.1
makes the same as taking it in the next slot's Preponed region, so no sample is placed in Preponed.

`#0` delays land in **Inactive**, not Active. A user writing `#0` is asking the engine to let other
already-pending active work finish first, then come back at this same simulation time. Pushing
`#0`-suspended processes to the back of Active would let them re-enter ahead of work that arrived
earlier, defeating the intent.

### The order a pass takes reactions in

LRM 4.7 lets a pass of Active or Reactive take its executions in any order, and the order decides
what a change costs: a reaction that reads both the changed value and what another woken reaction
computes from it, run first, reads the old input and runs again once the new one lands. So a pass
runs a reaction that it can wake more than once after every reaction writing what it reads, unless
the two wake each other, and every other execution keeps the order it was placed in and runs before
every ranked one.

Each static process states what it writes as it runs as a hint the run takes as the process is
registered, before any process runs and once every reference the process reaches through is bound:
its definition carries the summary of what it accesses (above), which the run reads against the
process's object for what the text writes -- a blocking write's target, the actual of an `output` or
`inout` formal -- and, for each call the process makes, what the callee's summary says it writes. A
continuous assignment or a port's drive with no delay states its target. Every process states it,
whether it runs as a reaction, a reaction that runs once, or an activation that waits anywhere but
at the head of its loop, since a process the run never ranks can still wake one it does. A `final`
states nothing, since it runs as the simulation ends and nothing scheduled runs after it (LRM
9.2.3), and neither does a drive with a delay, whose writes a timer makes and no pass orders. What a
process that has ended stated orders nothing once the run ranks again (below), though a thread it
started may still write it, which then costs a reader of that a run more. A nonblocking write is
stated as one, only of a process an edge may leave out (below), and orders nothing, since its update
lands in the NBA region; a write whose path is inexact is stated as reaching somewhere inside the
part it names, which orders its readers. A write through a class handle or a virtual interface is
stated by nothing, since which storage it reaches is known only as the pass runs (LRM 11.5.3). Nor
is a write of a covergroup's options, which no wait watches (LRM 19.7): a wait on them is not yet
supported. A function whose accesses cannot be stated yet, one reading those options say, states
nothing either: it refuses a wait or an implicit list that asks what it reads, never a process
asking what it writes. Stating a process's writes runs nothing of it or of what it calls, since the
summaries are read and not run, so a default with an effect has it only when a call evaluates it
(LRM 13.5.3).

From those hints the run finds the waits each write reaches, and so which reactions each process
wakes, across the whole design. A hint names the storage as the writer's text names it, and the run
asks that storage which waits a write reaches only when it ranks, once every connection is made and
every net has settled what decides it. A variable answers with its own waits. A net answers under
every name of the physical nets the written positions are, each at its own positions, whichever of
those names the writer and the reader used (LRM 10.11, 23.3.3.7) -- a child's output port driven bit
by bit reaches a reader of the part of the parent's net it is joined to, and an alias reaches a
reader of the other name. The written positions are the bits written of an integral net, those of
them the net has (LRM 11.5.1), and every position of an aggregate one, whose type alone numbers its
positions while a write names elements (LRM 7.4.5) -- a reader more, never one fewer. Storage that
takes a place's value at each change of it -- what the targets of the drives the run carries are
kept in, where that is not the object itself -- is written whenever the place is while the active
region set executes, before anything that write woke runs, so a write of the place reaches that
storage's readers as well; outside that set it is written once the set runs.

A pass runs a reaction again where what it waits on changes after it ran. A pass begins with what
changed before it; a reaction no rank orders runs one step after what woke it, in the order it was
placed; and a ranked reaction runs once every lower rank has, so what it writes arrives then,
whatever came before it. The pass takes ranked reactions one at a time and runs what each wakes
before it takes the next, so what two ranked reactions write arrives apart even at one rank, unless
they are one strongly connected set. So every change has an arrival -- the last ranked set on its
way, and how many reactions it went through since -- and a reaction is ranked where what reaches it
arrives at two different times, or where a loop reaches it. Reactions that wake each other in a
strongly connected set share one rank, at the set's height over the sets that write into it, and a
reaction writing what it reads is such a set with its waits; a set may run again before the pass is
done, so what it writes arrives without end, and a reader of it is ranked too. A process that is not
a reaction is a writer there and is never ranked itself. It waits wherever its body has reached,
which no ranking between two slots sees, so its writes are taken to arrive at the start of the pass,
and a reaction one of its writes reaches in the middle of a pass runs again there. A reaction its
wake runs at the occurrence runs inside what woke it, each time, so it is never ranked and adds no
step: what it writes arrives when what woke it did. The same holds of the update of what an object's
drives give, which runs before any reaction the change queuing it woke. A place a reaction watches
that no stated write reaches is written by a nonblocking write landing before the pass, by a delayed
drive, or through a handle, and is taken to be written at the start of the pass too; only a write
through a handle can land in the middle of one, and where it lands is known only as the pass runs
(LRM 11.5.3). Taking a coroutine's write or a write through a handle as arriving apart from every
other change would rank every reaction it reaches beside another source -- every flop whose reset a
procedure drives through a virtual interface -- which costs each run of those a step to save a run
again only where the write lands mid-pass. So a flop whose clock and reset two procedures write is
reached by both at the start of a pass and never ranked, and a reaction reading a value and what a
chain of reactions computes from it is. A reaction a pass cannot run twice runs once a change
however it is taken, so a rank would cost it a step and save nothing; Incremental recomputes a node
with one child at once for the same reason, leaving it out of the heap that orders the rest by
height.

The run ranks afresh between two time slots if a process stated what it writes, a reaction's wait
was built or a reaction ended since it last ranked. Which storage a continuously driven name is kept
in (below) changes no rank, since what waits on the name is reached at the same point of the pass
wherever that is. Ranking walks every write stated, the lists of waits it reaches and the waits in
each, once each. A write of the whole of a storage -- a variable written whole, every position of a
net, which is any write of an aggregate net -- reaches one node standing for every list of waits
there, or the list itself where a variable has only one, walked once however many writes reach it,
so what ranking costs follows what the design states and never the writes times the waits. What
ranking holds meanwhile is a fixed number of bytes for each process, each write stated, each list of
waits and each wait in one, and only the ranks outlast it. A reaction's wait is built by its first
evaluation, which at time zero spreads over several passes as one evaluation wakes the next; so time
zero runs every execution in the order it was placed, and the design is ranked once after it rather
than once for each of its passes. An activation that has ended is left out the next time the run
ranks, and until then what it stated costs at most a rank that need not be. A wait that enrols
afresh on what each evaluation reaches (LRM 9.4.2) is ranked by what it watched when the reactions
were last ranked, so a place it reaches only later costs a run more.

The order is read as an execution is placed: a region's queue holds one list for what has no rank
and one for each rank, a placed execution goes to the back of its own, and the pass takes from the
first list while it holds anything and then from that of the lowest rank holding any. Linux's O(1)
scheduler (`enqueue_task`) and Jane Street's Incremental (`Recompute_heap.add`), which also takes
the lowest height first, read a priority as a task is queued in the same way. So a ranked reaction
is queued once and taken once, as any other is, and each way into a queue is one operation of the
queue: a wake, a wait placing its own reaction again, and the move of a region's events as a whole
(LRM 4.5), which joins the two regions' lists rank by rank and places no event again. The rank is
held on the execution itself, and the run ranks only between two slots, so no rank changes while
what holds it waits in a pass. Where nothing is ranked the order costs one test of each execution
placed. Which ranks hold a reaction is kept as one bit per rank, as a priority run queue keeps it,
and a reaction taken off from outside leaves its rank's list as it leaves any queue. What waits
under a rank is in the queue like everything else there, so a foreign question of which times hold
work counts it (LRM 37.81), and a pass left early leaves it where the next one finds it.

The order is no meaning of any construct: a write nothing stated costs a reaction a run again, and
an edge that need not be one costs a rank, never a value (`north_star.md` invariant 3). The order is
three separate steps: the compiled program states what each process writes, the run ranks from those
hints, afresh between two slots where they changed, and a region's queue keeps each rank apart. The
build can leave out the first, and the run the other two together. A program built with
`--process-hints=none` states nothing, so the run ranks nothing; a run given
`+lyra+optimize=-OrderWakeups` keeps no hint, ranks nothing and takes every execution in the order
it was queued. Either way the run takes an order LRM 4.7 allows, so a design whose answer that order
does not decide answers the same, which is how a run shows what the order saves. A design whose
answer it does decide is racing, and may answer differently, as it may under any two orders the
standard allows.

`+lyra+optimize=` names what the run does to cost less, each as `+Name` to turn on or `-Name` to
turn off, separated by commas, or `none` to turn off every one; each is on unless turned off.
`OrderWakeups` is the order above, and `SkipIdleProcesses` what an edge leaves out (below). A name
the run does not know is warned of and ignored, since a program may outlive the work its runtime
offers. The build takes switches of the same form for what it offers, `--process-hints` for what
each process states (`Writes`; `Reads`, which only what an edge leaves out needs; and `Demanded`,
which only what a change leaves out does) and `--mir-enable-passes` for MIR's optional rewrites, and
refuses a name it does not know, since the build is the one that knows them. A scheduled run of the
whole corpus builds with both at `none`, so the run has nothing to rank and leaves nothing out, and
holds every case of the standard to the answer the gate's run gives.

### What an edge of a clock leaves out

An edge of a clock costs what changed in what the processes on it use, and not how many processes
there are. In a large design nearly every register holds what it held, so running each process at
each edge is nearly all of what the run does, and nearly none of it changes anything.

A process that only reads storage and schedules nonblocking updates does the same thing again where
nothing it uses was acted on since it last ran: it reads what it read, so it schedules what it
scheduled, onto targets holding that already (LRM 4.3, 10.4.2). What it uses is what it reads and
what it writes, since an update repeats only while its target stands. To act on a place is to change
its value or to end an override of it: a released variable keeps the forced value only until the
next assignment (LRM 10.6.1, 10.6.2), so a release is news to whoever assigns it though no value
moves. An edge therefore runs the processes something they use was acted on for, and leaves the rest
idle.

Leaving a run out has to be the same as running it at that edge, and an edge and its updates are
regions apart (LRM 4.4.2). What comes between them, a `#0` write, foreign code in the Pre-NBA region
or a later update, may change what the idle process read, or its target, which the update left out
would have written over. So the run is not given up at the edge but owed until its updates would
have landed. An edge that leaves a process idle also leaves a marker among the nonblocking updates,
and an act on a place is told, before it takes effect, to every process using it. An idle one then
runs, reading what it would have read at the edge, and its updates land where the marker is, ahead
of everything scheduled after the edge (LRM 4.6). Once the updates reach the marker, nothing is owed
for the edge. The old state is used just before it is lost, as copy-on-write does.

The edge itself only queues: the processes waiting for it are one execution in the queue, placed
once however many edges come before its turn, as a woken process is, and its turn decides who runs.
It is told ahead of the clock's other waits for the same edge, so its processes are queued no later
than what those run; a wait for any change of the clock may be told before it. Where a process of
the turn raises an error that ends the run, none of the others runs after it, as in the region's own
loop.

Three layers take part. The compiler states, of each body, what it reads and writes, and whether
running it does nothing else -- no output, no random draw, no time read, nothing the standard has
the tool report each time, as a read of an associative array at a missing entry (LRM 7.8.6), no call
whose own body does not say the same -- as LLVM's `memory` attribute is each function's own
statement, read by its callers. The backends carry that as data. The run decides from it, and from
which objects the names have come to mean, which processes wait together, once each waits where it
always will: those whose body does nothing else and writes nothing as it runs, waiting for one edge
of a clock they do not use. An asynchronous reset the body reads stays a wait of the process's own
beside that, since a change of it is an act on what the process uses. Every other process waits by
itself and runs at every edge, and saying nothing means the same as saying it does more. So does
each of two processes that schedule updates of one part: which of them lands last is a race (LRM
4.7), and its winner is not to turn on whose data moved. A process waits by itself again while a
name it uses comes to mean another object, and once something holds it as a process.

What this costs follows what the text states and what the run changes. The run keeps a record for
each such process and one for each variable it uses. A variable is marked only while a process using
it is still to be told, so a write after the one that told it costs what it would with no such
process, as a page whose writes are tracked is protected only until its first write. An act tells
together the processes waiting for one edge that use the place, and tells them once until one of
them has run again. That edge then runs every one of them, so telling grows with the runs it brings
back and with nothing else. An edge visits the processes that are not idle. A process that uses a
place uses all of it, so a change of a part it does not read runs it, and so does a write that is
made before it is known to change anything ([`storage.md`](storage.md) invariant 13), which costs a
run and changes no answer.

Telling costs more than a small run does, and is of no use to a process every edge runs. So a
process that edge after edge finds acted on is run at the next few with nothing told, and then told
again: one run after the second such edge, then three, then seven each time, until an edge finds it
idle. It runs at most about twice as often as it has to, a steady one is told once in eight runs,
and one that is mostly idle is always told. A network driver does the same under load, with its
interrupts masked while it polls.

`+lyra+optimize=-SkipIdleProcesses` runs every process at every edge, which is how a run shows what
is saved. Either way the run takes an order LRM 4.7 allows, so a design whose answer that order does
not decide answers the same, and one that is racing may answer differently.

### What a change of an input leaves out

A process is run for a change of an input only where the change can alter what the process leaves
behind. `assign gated = clk & held` leaves 0 whatever the clock does while `held` is 0, and
`always_latch if (!clk) held = en` leaves `held` alone while it is what `en` gives. A design is full
of such processes on a clock that every gate reads, and each run of one changes nothing.

What a run leaves behind is what it assigned. Where each assignment would find its value already
there, running the body again gives the same until something the result rests on moves, and what it
rests on follows from what the operators mean at the values there are: an operand of `&` holding 0
in every bit settles the answer whatever the other holds (LRM 11.4.8), a `?:` rests on its condition
and the arm taken, and an `if` with no `else` whose branch ran rests on the branch alone, since
without the branch its assignments would be left out and they change nothing. So the compiler
writes, beside the body, a second function that is the body with no assignment: it compares where
the body would assign, and answers which of the inputs the result rests on, or every one where some
assignment would find another value. It is the demanded-bits question of a compiler's optimizer,
asked at the values of the moment instead of over all of them. A unit writes it from its own text. A
body that does more than assign, or in which nothing can leave a read out, has none, and the unit
states the first reason it met in its place.

A parameter, a local parameter and the index of a generate block keep the value they are built with
(LRM 6.20, 27.4), so a process never waits on one. What each settles is still asked in the instance,
since one text stands for instances that differ in it: `clk & ENABLED` rests on the clock where
`ENABLED` is 1 and on no input at all where it is 0. A process resting on no input, once each has
run it for nothing, waits only to be told of a change of what it writes.

The run leaves its wait on an input that ran the process for nothing and is not in the answer. That
holds while what the process assigned stands, so while it is away from an input it is told of every
change that reaches a part it writes, whoever makes the change -- another process, a handle, a
debugger, a force or its release -- and then waits for every input again. No proof that a part has
one writer is asked for. A driver's contribution to a net is its own, so a net needs nothing told.
Only a wait on the whole of a variable is left, since the readers of parts are laid out as a set,
and only by a process a change queues in the Active region, so what a program holds waits for every
input throughout.

Where an input it left has changed as well, whether the process runs then is whether it would still
have been queued had it never left. A run is owed for a change until the process's turn comes, and
its turn has come where it began a run after the change, or where the Active region has been empty
since, by when everything queued there had run (LRM 4.5). So where a program, a clocking block or
one foreign call changes the input and the output before the process's turn, the process writes over
the output, and what is written after the process had its turn stands. A variable whose wait was
left keeps when it last changed, the run keeps when the Active region was last empty, and each
process that is away when its last run began, all as counts of the changes told. A variable no
process left keeps nothing. For a reader told by the interval, what counts as a change is what would
have been told to it, so a variable such a reader waited on keeps that time as well, beside the
originals.

A process that writes a default and then another value over it changes the variable twice in each
run, and an edge of it can be waited on. Such a run is not for nothing, so the process is run at
every change of what it reads, whichever way the design is built.

Being told of all of a variable covers each part of it, and costs a write of the variable nothing,
where being told of a part has every write find which positions moved. But where processes each
write a part, as gates give one bit each of a vector, the write of one would then bring back all the
others, and what a clock costs would follow how many gates there are rather than how many are open.
So a process is told of all of a variable at first. Once a change another execution made has reached
it that way, it is told of the parts it writes of that variable alone, for the rest of the run. This
decides cost and never an answer. A process may wait by one name for a variable it writes by
another, as through a `ref` port, and a change that brings it back is then one of an input it left,
so it runs, unless it made the change itself. A name may come to mean another object meanwhile, as a
port does while it is forced. It holds there what it held before, and when the input last changed is
carried to that object, whose being given the value first is no change of the name, so nothing is
missed and nothing made up. The wait is taken up again on what the name means by then. Working out
the order processes run in reads what each waits on, so every process waits for every input again
first.

Waiting for every input is always right, so when to ask is a question of cost alone. Asking costs
about a run of the body, whose size it follows, so a process is asked once it has run several times
in a row for nothing, and where that left no input, again only after twice as many. It is asked in
two runs in a row, since a clock holds another value at the next. While it is away, each run that
changes nothing costs the asking as well, and has to come that much less often than such runs did
before. The runs saved are never seen, so the two are compared as rates, against the changes the
whole design made meanwhile. Where being away does not pay, the process waits for every input again,
and the doubling goes on. So what is spent on asking is bounded by what was being wasted, for any
body.

A program built with `--process-hints=-Demanded` states no such function, and each process waits for
every input throughout, which is how a run shows what is saved. Both answer the same wherever the
standard settles the answer. Where two processes race to write one variable (LRM 4.7), a run left
out counts as made by the time the Active region is next empty, so a write that comes later stands
and one that comes before it is written over.

### Processes that rest on the same inputs run as one

A module states one piece of logic as many small processes, and one change of an input then wakes
each of them, queues it, and wakes the next by what it wrote. `assign x = a & b` and
`assign y = x | a` both have to run whenever `a` or `b` changes, in that order, and nothing else can
make either of them run. So the compiler has them run as one process, whose pass runs theirs one
after another and which waits on `a` and `b` alone. LRM 4.7 allows that order as it allows any.

What a process rests on is each value it reads that no other process of its object writes, and for
one that another does write, what that process rests on. Processes of one object join where they
rest on exactly the same values, a value being the part of a variable a process reads and never the
whole variable. Two costs follow from that rule and are why it is the rule. A change runs no process
that did not have to run for it, so an array each of whose elements a process of its own reads still
costs one run for a write of one element, however many elements there are. And a path that leaves
the joined process and comes back enters it by a value all of them rest on, so the processes by
themselves already had that loop, and joining makes none.

The joined process runs where not everything one of them reads has changed, so only a process of
which nobody could tell takes part: it accesses storage and does nothing else, and running it again
with nothing changed leaves what is there. A process on a loop, one that reads a value only partly
written by the others, an `always @*`, which waits before it first runs (LRM 9.4.2.2), one that
writes a static property of a class (LRM 8.9), which no scope declares, and one a `bind` directive
writes apart for each object (LRM 23.11) keep running by themselves. So does one that rests on more
than a few hundred values, since following a chain of processes that each add one would cost the
square of its length. LLVM bounds the dependences it collects for the same reason (`MaxDependences`
in `LoopAccessAnalysis.cpp`), as here giving up only an optimization. For the rest, one that keeps
running by itself is outside the object.

**On an object where somebody else decides a value that one of them writes, they run apart, from
before that value changes and for the rest of the run.** A force, a write by a debugger or a foreign
call, a second driver of a net, or an execution that runs at the occurrence of a change could each
come between two of them, and what follows must read what that one left. No unit can rule them out
from its own text, since any of them may come from another unit or from a foreign library. So the
compiled program holds each process as it runs by itself beside the joined one, and the run puts
those in the joined one's place, each queued where that one was queued. Doing it once, and not
undoing it afterwards, keeps what it costs bounded by the size of the object. Everybody who only
reads a value finds it as the processes by themselves would have left it, since the joined process
never stops part way.

What a statement of the design may take over is known before any unit is compiled, since the front
end holds the text of them all. So the targets of every `force` and every procedural `assign` (LRM
10.6) are collected once for the design, and each scope lists which of the variables and nets it
declares are among them, whether or not a reader by name finds them. Before any process runs, the
run takes apart what writes such a one, under whatever name of its storage. A process writing what
no scope declares therefore joins none. The list is one for every object of a module, so a `force`
into one of them has the processes writing that value run apart in all: a `force` itself then has
nothing to ask, and a module is compiled once for all its objects. A link-time optimizer keeps the
same kind of fact in its summary, whether any module of the program may write a global
(`MaybeReadOnly` in LLVM's ThinLTO). What is left for the run to notice as it happens is foreign
code putting a value, and an execution that comes to run at a change.

**So do they on an object where a value one of them writes is, under another name, an input the
joined process waits for.** Two names are one storage where net ports or an alias join two nets (LRM
23.3.3.7, 10.11) or two `ref` ports name one variable (LRM 23.3.3.2), which is settled only as the
design is built. Written by one of them, such an input has to run the others again, and a process
does not wake itself. So once every process is created and before any runs, the run follows what
each joined process writes to the waits it reaches, and takes apart one that reaches its own. A
compiler that merges the iterations of a loop does the same where it cannot tell two pointers apart:
it emits both forms and a check that picks one (LLVM's `LoopVersioning`).

Asked which inputs its result rests on (above), a joined process answers what the result of any of
them does. Each is asked in the order they run, and its answer is kept until one of the inputs in it
changes, as rustc keeps the result of a query while everything it was worked out from stands
(`try_mark_previous_green`). One whose result rests on a value another of them writes rests on what
that one's result rests on, since the value stays what it is while those do. Keeping the answers is
what lets a clock gate leave its clock: the latch rests on its enable alone while the clock is low,
the gate on the latch alone while the clock is high, and no moment has both.

A program built with `--mir-enable-passes=-MergeProcesses` runs every process by itself, which is
how a run shows what is saved.

### Which region set a thread runs in

A thread runs in one region set for its whole life: the one the thread that started it runs in, as a
coroutine inherits its context from the scope it is launched in and from its parent, and whatever
code it calls, since a subroutine runs in its caller's thread (LRM 24.3.1, 24.5). A process runs in
the set named by the class of the instance whose code it evaluates. The design's code runs in the
active set and a program's in the reactive one (LRM 24.3.2). That instance is the one whose text
creates the process, except for the drive across a child's output port. The instantiation creates
that drive and it evaluates the child's code (LRM 4.9.6), so the instantiating scope launches it as
the child's without needing to know whether the child is a program. Its generator is still split
from the instantiating scope's seeds (LRM 18.14.1). A placement a thread asks for in the terms of
its own work names a region of its own set -- where a wake or a delay resumes it, where a `#0` does,
where its nonblocking updates land -- and the two sets are each other's dual region for region. A
placement whose region the standard names itself names that region, whatever set the thread runs in:
a deferred assertion's report matures in Observed and acts in Reactive (LRM 16.4.1), a synchronous
drive lands in the Re-NBA region of the slot its skew names (LRM 14.16), and an input of a clocking
block skewed by `#0` is sampled in Observed (LRM 14.4). A placement the compiler chooses for a
construct's own order names its region the same way: the copy a clocking input skewed by a delay
keeps of its signal, and that input's sample at an event, are both placed in the Active region of
their slot, so the sample runs behind every update of the copy for that slot whichever set the
thread runs in ([verification_constructs.md](verification_constructs.md)). One placement names no
region at all but the end of the pass of the region running now: what a pass did is settled there as
one, after everything the pass held and before what it placed, as a clocking block puts onto an
output's variable only the last value the pass's drives gave it (LRM 14.16.2). At time zero each set
starts its processes in the same turns (`elaboration_lifecycle.md`, Activate), the reactive set's
once the active set's have settled; an execution of a scope woken inside each occurrence of what it
waits for, which is no procedure, starts in the turn of the procedures waiting for a change.

A continuous drive the run carries ([`net_resolution.md`](net_resolution.md) invariant 10,
[`reference_resolution.md`](reference_resolution.md) invariant 6) gives its target the value the
object holds when the object's update runs, and a change of the object overwritten before then does
not reach the target. An object has one update for all such drives of it, an execution of its own,
queued in the Active region by each change of the object and run once however many changes come
first, so a value the object held only within one execution, or a change made outside the active
set, reaches the targets only once that update runs (LRM 4.5, 4.8, 4.9.1). A writer that runs again
later in the time slot queues the update again.

**Giving the targets is part of the object's change.** The updates due run as soon as the execution
writing the object stops, in the order they came due and with those they bring about, before any
process the change woke. The standard leaves that order open (LRM 4.7), and this one is what makes
where a name is kept invisible: what waits on the object and what waits on any of its names are
woken together whether the name shares the object's storage, shares another value or holds its own,
so a process waiting on both runs once a change, and reads every name at the value that woke it. A
reactive system runs its derived values before its effects for the same reason. A loop of drives
that settles nowhere is found as any loop in a time slot is, by how many events the slot has held.

Once the simulation is over no region runs again (LRM 9.2.3), so an update queued by a final
procedure's write never runs. What a program instance evaluates updates in the reactive set, so it
is never carried.

Every net and variable a continuous assignment drives is an object with a value of its own, and
keeping several in one place is a saving on top that no other part of the engine knows of. A `ref`
port's name is no such object: it stands for the connected variable (LRM 23.3.3.2), which its own
unit reads knowing nothing of the drive, so an assignment to the name is evaluated and writes that
variable, and is never carried. **Two names are kept in one place exactly while nothing but their
drives writes them and nothing acts in the middle of their change; a name for which that ends costs
itself, and not the names it was kept with.** While it holds, the names take the same value at the
same point, so no observer tells which of them it reads. Three things end it: a procedural
continuous assignment in force (LRM 10.6.2), a write from foreign code (LRM 38.34), and a waiter run
at the occurrence -- a covergroup's sampling event (LRM 19.3), a value-change callback (LRM 38.36.1)
-- which would see another name changed before the drive giving it had run. Whatever is about to do
one of these has the name kept in its own value first, which takes what the name showed, with no
event; after that each means on this object what it means on any.

The names one object is given to are kept in the object's own storage where the object is itself a
name one design driver alone writes and nothing acts on. That driver writes once per evaluation and
only a change, so each change it makes is one the update would also give, and nothing runs. A
variable that a computed continuous assignment drives is not taken for one, since that assignment
may write only part of it and another writer the rest (LRM 6.5), and the run does not know which.
Otherwise the names are kept in one value that belongs to the object's drives and to none of the
names, as a watch channel keeps the value its receivers read, so no name leaving it moves another.
The update gives each name kept apart, those apart from the start in the order their drives are
written and each later one behind them as it came to be apart, and then that one value. A change of
an object therefore costs one write for each name something acts on and at most one for all the
rest, however many there are.

A name that leaves takes the waits enrolled through it along, found by walking the waits at the
place it leaves, once however many names leave together. A wait does not say which others share its
name, since a list per name would cost every wait of every design a word pair to save that walk in
the few names something acts on.

A name goes back at the end of an update, the one point where what it shows and what the others show
are written together. It goes once an update of an earlier slot left the two equal and nothing has
acted on it since, since then they are equal now and were equal as the slot began, and neither a
read nor a sampled read can tell them apart (LRM 16.5.1). Each return doubles how many updates the
next one waits for, as a page merger skips a page it tried in vain for longer each time, so a name
acted on again and again moves a number of times logarithmic in the changes it sees. Some names
never go back: one several drivers or a program's drive write, one a reference is held to past the
statement binding it, and one of each ring of drives, whose names would otherwise leave none holding
a value.

### The current slot and the later ones

LRM 4.4 gives every event one time, the current one or a later one, and the engine's event queue
holds the two apart. Nearly every event -- a wake, a nonblocking write with no delay -- lands in the
current slot, which lasts the whole run and is reached without looking anything up, so whatever
places what an occurrence wakes may keep the queue it places in. Time moves only to the earliest
later slot that holds something (LRM 4.5): a slot whose every event was taken back -- the delay of a
process stopped or killed before its time came -- is passed over, and the time it named never
becomes the time. Moving there hands that slot's events to the current slot, empty by then, region
by region, in the order they were placed, each region's a list joined to a list. The later slot,
empty then, is kept to be the slot of the next time named, as an allocator's recycler keeps freed
nodes, so a clock that names a new time on every edge makes no slot and allocates nothing. This is
how SystemC's kernel and an async runtime such as Tokio hold what runs now apart from their timed
events.

The later slots are found by their time, and a clock names a new time on every edge while a timeout
names one it most often never reaches, so finding a time's slot, reaching the earliest and letting
one go each cost the bits of a time rather than the number of times held. The times are a crit-bit
tree -- a PATRICIA trie over a time's bits -- whose every branch splits its times on the highest bit
in which they differ, so the leftmost leaf is the earliest time and the leaves from left to right
are the times in order. The earliest later time is held apart from the tree, where one named earlier
than every time the tree holds is kept, as a heap keeps its least element at the root and Linux's
timer queue its next expiry: a clock names the time of its next edge, the earliest of all then, so a
step reaches it and lets it go touching no branch. Taking an event back unlinks it from its queue
without telling the slot, which keeps it a constant-time unlink, so a later slot left holding
nothing stays until it is looked at again: as time reaches it, or as time moves on once the later
slots held have doubled since the last look, which lets go of every one left empty -- as the Go
runtime clears the timers it has deleted only once they make up a share of its heap. As time moves
on, the later slots held are then fewer than twice the most that held events at any one look, or
than a few dozen, however many events were taken back, and the looking costs a constant amount for
each time named, so a timeout raced against the work it guards and taken back on every transaction,
as UVM's is, holds no more the longer the run goes.

What a slot asks most is which of its regions holds anything, the earliest of a range of them, so a
slot keeps one bit per region saying it may, set by whatever is placed there, as a timer wheel keeps
which of its slots are occupied. Finding that region, and moving a later slot's events into the
current one, then costs the regions that hold work rather than the regions there are; a bit left
standing for a region that turned out empty costs one look, so taking a queued execution off --
which knows no slot -- does nothing to it. Only the engine forgets such a bit: as a pass of the
region begins and takes or runs all it holds, and as it chooses the next region between two passes,
where no statement is part way through placing anything; whatever else asks only reads. What a pass
holds is still the slot's (LRM 37.81), the executions a region run where it stands has not yet
reached among them, so whoever asks what the slot holds asks the pass as well as the bits.

## How a run ends

Every ending is a composition of three operations, and nothing else ends a run:

```text
a report     severity, the file and line the call is written at, the hierarchical name of the scope
             it is made in, and the simulation time (LRM 20.10). Ends nothing.
a stop       the run is over, and whether it was asked as $finish or $stop (LRM 20.2).
a departure  this execution leaves, and no region may claim it (nonlocal_control_flow.md).

$info / $warning / $error   report
$fatal                      report, stop, departure
$finish / $stop             stop, departure
$exit                       a departure of every thread of the calling thread's program; from a
                            thread of no program a warning and nothing else (LRM 24.7)
the last program ending     stop, while the simulation runs (LRM 24.3)
a run-time error            report, and stop and departure where its severity is fatal
a limit of the tool         report, a stop that ends no simulation, departure
```

A report and a stop are separate operations, and `$fatal` is both, as LRM 20.10's "implicit call to
`$finish`" writes it. A task that ends the run departs from the execution that called it and never
parks it: no statement after the call may run (LRM 20.2), and the call is legal in a function (LRM
13.4), which cannot suspend; the stop and the departure are one call, since nothing may run between
them. The stop verb records that the run is over, and no process resumes after that: the record is
read where a process would be entered, so whatever is still parked in the in-progress slot is
drained without running a statement. A process that ended the run reports `KILLED` afterwards (LRM
9.7), its execution having departed rather than run out its body, and nothing of the design runs in
it again, a subroutine foreign code calls into later included: an exported function answers the zero
of its result, and an exported task an imported task called never returns to foreign code, while one
reached from anything else answers as an exported function does. A foreign frame beneath such an
execution is told nothing (LRM 35.9 binds a foreign call to the disable protocol only where a
`disable` targets it, and the run does not go on past its own end).

`$stop` ends the run as `$finish` does, since a tool with no interactive mode cannot resume a
suspended run, and the Table 20-1 diagnostic is the whole of what separates the two; it exits zero,
since LRM 20.2 places it beside `$finish` rather than among the severity tasks. The diagnostic a
stop prints is fixed by its level and printed where the task executes, because level 1 prints the
call's location and time, facts of that moment; level 2 adds what the run's own process has cost by
then, its processor time and the most memory it has held, and nothing of the compiler that may have
started it. The diagnostic states what the tool did and carries no severity.

### A run-time error of the design

A run-time error of the design is a report Lyra writes for the design, at a severity it chooses per
condition, and is not a separate ending. Where the standard defines no value for the evaluation to
go on with, the severity is fatal, so the error asks for the ending `$fatal` asks for, and the same
tail runs. It becomes a departure at the first landing that takes it (`nonlocal_control_flow.md`).
An error raised while variable initializers run or processes are created is a run-time error, since
both are simulation at time zero (LRM 4); one raised while the design is built or its references
resolved precedes the simulation, and no `final` procedure exists to run.

### What runs once the run is over

Deferred effects already submitted for the in-progress slot do still run, so a nonblocking write
issued before the request commits and a `final` procedure can read it. LRM 20.2 says only that
`$finish` makes the simulator exit and does not say how much of the in-progress slot still happens,
so this is a choice rather than a requirement -- which is why the corpus does not hold a case for
it.

The `final` procedures then run in registration order, because a `final` procedure occurs at the end
of simulation time (LRM 9.2.3), which a run reaches by being asked to end, by a run-time error of
the design ending it, and equally by running out of work. They are not processes of their own but
function calls one thread makes in turn, as C's `exit` calls what `atexit` was handed on the thread
that called it: each unit registers a call of its procedure on its instance, and the run makes the
thread once the simulation has ended, so `process::self()` answers that thread in every one of them
and its generator carries on from one to the next. Each call runs in its own procedure's scope,
place and seeds, and is a landing of its own. No initial or always procedure created that thread, so
process control may not act on it (LRM 9.7) and nothing it runs may schedule what takes effect after
the call returns (LRM 13.4.4). A `$finish` a `final` executes -- directly, through `$fatal`, or by a
run-time error of the design -- ends the simulation immediately, so the ones still registered do not
run. Before them, an assertion attempt still in flight is settled by what the finished trace says of
it (`assertions.md`); after them, what the design asked to have done once the simulation is over --
writing the coverage database a covergroup asks for (LRM 19.9) -- is a call held from wherever it
was asked for and run, as `atexit` holds a function.

### An ending the language does not define

Of the endings the run reaches itself, the one that runs none of them is the tool being unable to
carry the run on -- an internal error of Lyra's, an exception nothing handles, or a limit of the
tool: an operation the design asks that Lyra does not yet carry out, a bound of its own such as a
constraint solver's memory, or a time slot that meets the limit on its events, which the standard
would carry on for ever. None is an ending the language defines (LRM 9.2.3 runs a `final` procedure
at an explicit or implicit `$finish`): a `final` procedure is design code, and the state it would
read is known to be wrong or never reached; so is what writes the coverage database. The run reports
the failure and exits failing, and a limit of the tool met inside a `final` procedure, or while what
the design asked for at its end is done, stops what is left of them. A request of the design's to
end, made after the tool has stopped the run, does not turn that ending into the design's. What the
engine owes either way -- the immediate cover report (LRM 16.3), what the design wrote delivered to
where it wrote it (`runtime_distribution.md`), the exit status -- is owed because the run is over,
not because of how it ended. A request for memory the host refuses ends the program where it asked,
delivering what the design wrote and nothing else, since anything run after it may ask again.

### The last program ending

A program ends its own threads, and the last program to end ends the run (LRM 24.3). Once every
initial procedure of a program has ended, whatever they started that is still running is ended with
them; once that has happened to every program, the run ends as `$finish` ends it, printing nothing
because no call was made. A simulation that has already ended has nothing left for that to end, so a
`final` procedure that ends the last program leaves the other `final` procedures to run (LRM 9.2.3).
`$exit` ends the program the calling thread originates in, that thread with it, and from any other
thread does nothing but warn (LRM 24.7). The program's continuous assignments are not its threads,
so neither ending reaches them.

## What a run counts of its own work

A program built with `--runtime-statistics` counts each kind of its own work as it does it, from the
program's start: time slots; for each region, its passes, the executions it ran -- activations
resumed and reactions evaluated -- those run again in the same execution of a region (LRM 4.5's
`execute_region`: one begins with a pass of a region other than the one last executed, or with a
move of another region's events into it, and the region's own passes after that continue it), those
it ran by rank, the deferred effects it ran, each of which may perform the updates of several
statements, and the timers it fired; the executions run at an occurrence; the changes told, the
memberships they reached, those of them of a wait inside a process's text that the process was not
stopped at, and the executions woken; how many times a process that waits with others for a clock
ran, the turn that runs them being one execution of its region; how many reactions the last ranking
ranked, and how many waits and lists of waits every ranking visited; how many procedures beside its
reactions the run keeps a record of; and how many names' contributions the resolutions of physical
nets folded, and how many names the updates of nets wrote into (LRM 23.3.3.7).

It also charges the run's time and memory to whoever the work is for, so a person can see which part
of a design the run went to without a sampler, which cannot charge the wakes a write starts to the
procedure that wrote. The owner is a procedure while one of its executions runs, a deferred effect
or timer it made runs, an action its assertion decided runs, or a final procedure is called; a scope
while it is built -- from its placing to its handing over to its parent -- or while one of its
phases runs, and while what a declaration's initializer started there runs, which no procedure runs;
a `randomize()` while a call it makes is under way, whichever of the others reached it; and the run
itself otherwise, from the program's start. A procedure is the one the run made (LRM 9.2), so two
instances of one `always` are two owners, and is named as the run made it; an action it decides runs
as it. Time is read as the owner changes, as a scheduler charges a task's time at each switch, so
each owner's time is its own however executions nest; an allocation is charged to the owner in force
as it is made, through the counting build's own allocation functions, so it is what each allocated,
not what it holds. A scope's own object is allocated before its construction begins, and so is
charged to its parent, or for the root to the run. For each procedure the run also counts its
executions run and woken. Processes that run as one (above) are each a procedure still: the one
calls the pass of each in turn, charged to that one, and what happens to the one, a wake or a wait
it leaves, is counted for each. How many run so, and how often they were run apart and why, is
counted too. A write that changed nothing is not counted: that is decided in the design's own code,
which asks the library nothing, and its cost is already the writer's time.

It counts as well what says why a procedure ran. Of a procedure that waits at one place of its text,
each place of the design it waits on there is counted by the wakes that came through it, a wake
being charged to the wait that reached the procedure; one that stops at waits inside its text has no
such list. What it has is a count of the times a change reached one of its waits while it was not
stopped there: each wait ahead of a loop stays where it was built, so a change visits it wherever
the process is. Such a visit is charged to the writer's time, and this count is how it is traced to
the process waiting elsewhere. A run is counted as telling nothing where it told no change to
anything waiting and scheduled no update or timer, so a change of a variable nothing waits on is
among those, and what another procedure does that the change had run at once is that procedure's. Of
a procedure asked which inputs its result rests on, it counts the askings, how often one had it stop
waiting on some input, and how often it waited on every one again, by what had it do so. Of one
never asked it keeps the reason, the unit's where the unit states no such function, and the run's
own where only the built design says it. So a procedure that runs at every change of a clock is
explained by one run, where comparing it with a build that states no such function would say only
that nothing changed.

A `randomize()` is the place the source writes one, since what a call costs is up to the constraints
stated there, and one class drawn with other constraints added (LRM 18.7) is another cost. What a
call takes is from its start to its end, the functions its constraints call and the object's
`pre_randomize` and `post_randomize` included, except what a call made inside it takes, which is
that one's. Beside the time and memory the run counts the calls made there and those that found no
answer; how many bits a call had open at once at the most, which is how large what was asked is; how
many times they stated their constraints, more than once a call where what is chosen first, a size
or what a function is handed, has to be known before the rest is stated (LRM 18.5.7.1, 18.5.11); and
what solving took, the diagrams built, the SAT solvers built and the questions put to them, which is
what tells a call that is slow for its size from one that asks much. All the work of finding is
counted together too, counted where it was done and not where a kept answer served again, since a
call may find much that no draw is made from: picking an item of a distribution asks which of them
the rest still allows, and asks it again of what each pick leaves. What a call ran out of work on
was never found, and is not in it. What it drew is counted by kind, for each set of values drawn
together: how many of them are of each width, and how many of each operation the constraints on them
are, a constant operand told from others. Of each kind it counts the draws, those that could not
give every solution its chance, the most work that finding what to draw from took, which any number
of draws may share, and the work of the draws themselves. A kind holds no name and no constant of
the design's, so it may be shown where the design may not. It is entered before its solutions are
looked for, so one whose call ran out of work is there too.

It also counts the bytes the run holds: every block its allocation functions hand out and take back,
at the size the C library made it, so the count is the same on every run of one build. It keeps what
was held as the last ranking ended, the most held while a ranking ran, and the most held at any
other moment, as a heap profiler keeps a heap's live and peak bytes; the counting keeps its own
records off the heap it counts. Each is a count from the program's start, so what a design holds for
one more of something is read as the difference between two runs.

Run with `+lyra+stats=<file>`, it writes all of it as it ends, as a JSON object whose `work` maps
each kind to its count, the shape of the compiler's own `--stats-file`; `held` holds the bytes held;
`run`, `procedures`, `randomize_calls` and `scopes` hold what each owner used. A `randomize()` is
named by its file, line and column. A procedure is named by its scope, by what the source writes it
as, and by the place that is written.

**What the source states once, the file states once, and of each instance it states only what that
instance did.** The path of a scope, the text of a procedure and the inputs a text waits on are
tables, and a procedure is a row of counts that names its entry in each by position, as debug
information names a file and a line table its strings. So the file and the time to write it follow
the text and add one row for an instance, and no row is held to be written. An input that lies in
the instance the procedure's text belongs to is named from the nearest scope around the procedure
that holds it, a generate block or the instance itself, and by how many scopes out that is, and so
is the same in every instance; what an instance reaches elsewhere, up the design or through a port
onto one element of an array, is stated in full. Counting follows the same rule: what a run or a
wake is counted under is reached by the number the run gave the procedure, and nothing is made or
cleared for it.

One construct of one instance may run as several procedures, as what an assertion tests between
ticks is watched by one and its statement run by another; each has a row, and those rows name the
same text, since it is the text a reader looks for. What a clocking event has evaluated at its ticks
-- the assertions of the scope under it and the histories of its sampled value functions (LRM 16.5,
16.9.3) -- is one procedure and one row, named by the event, and a statement one of those assertions
runs is the assertion's. A text says whether it runs to evaluate assertions, as that one and an
assertion's own do, a deferred immediate assertion standing outside procedural code included (LRM
16.4.3), because nothing waits on evaluating one, so a run of it that tells nothing is not one the
design could have avoided; the statements its outcome runs are marked with it. An assertion a
procedure holds is that procedure's work. What it is written as is the construct, in the standard's
words -- an `always_ff` procedure, a continuous assignment, an `and` gate, a clocking block, an
`assert property` -- and the name the source gives it, a gate's or a clocking block's or the label
of an assertion (LRM 16.14, 39.3.2), empty where it gives none. A procedure the tool keeps for text
that writes none is named by that text: the drive across a port connection, placed at the expression
it connects or at the port's name or `.*` standing for one (LRM 23.3.2), and what
`unconnected_drive` pulls an unconnected input to (LRM 22.9). Each description is a constant of the
unit, shared by every instance and by every procedure written the same, and a procedure holds only
its address. A place a procedure waits on is named by the declaration its text reads, a port by its
own name whatever it is connected to, and by nothing where no declaration names it.
`tools/trace/report.py` reads and compares either file. A file it cannot write fails the run as the
tool's failure.

Only a program built to count carries any counting, because a count is work on every event
([building_a_program.md](building_a_program.md)), and nothing the engine decides reads any of it.

## What a deferred closure may refer to

**Every reference a closure holds is valid for every run of the closure that can use it, and the
compiler establishes this for every closure alike.** No construct carries a check of its own, so a
construct that gains a deferred form is covered from the start.

Three questions are kept apart, because each has its own owner and none answers another:

- Whether the program may refer to a variable there at all is the language's, and the front end
  answers it. LRM 6.21 and 13.3.2 forbid a nonblocking or continuous assignment to an automatic, and
  tracing one with a system task such as `$monitor`, which the front end reads as covering `$strobe`
  too; LRM 9.3.2 forbids a `ref` argument inside a `join_any` or `join_none` branch. A tolerant
  reading the front end can be asked for (`--compat all`) lets the last through as a warning, and
  Lyra then refuses the name where it reads it, since the branch can outlive the storage the
  argument reaches ([language_conformance.md](language_conformance.md)).
- What the closure sees when it runs -- the value at the statement, or the variable as it is then --
  is the construct's, and the standard states it construct by construct. A nonblocking assignment
  fixes its value and its target at the statement (LRM 10.4.2); `$strobe` evaluates its arguments
  when it prints (LRM 21.2.2); a deferred assertion's report takes its arguments at the failure (LRM
  16.4); a procedural concurrent assertion takes its automatics and its constant casts when it is
  queued, and keeps them for the attempt it starts (LRM 16.14.6.1); a fork branch shares the
  enclosing variables (LRM 6.21).
- Whether the storage a reference names still exists when it is used is the compiler's. This section
  is about that one.

How long a closure can run, measured against the body that made it, is one of three, and the runtime
entry it is handed to states which, beside the kind it asks of the closure
(`compiler_generated_storage.md` invariant 10), as a Rust callee bounds a callable parameter by a
kind and a lifetime, the lifetime being none past the call for `sort_by`, the scope's for a scoped
thread and `'static` for `spawn`. Where the closure is erased, the type it is handed over at carries
its kind and its signature and no lifetime:

| How it is handed on                         | Examples                                                                                                                     | What its references must reach                                                                                                                                                               |
| ------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| lent for a call                             | an exported task's body, which the call foreign code makes runs to its end                                                   | anything alive across the call                                                                                                                                                               |
| held while what the entry answers is held   | an event control's watch, an `iff` condition, a foreign task's body, the write-back a reference seen as another type carries | anything alive while the frame that made it holds that answer -- the wait it stops at, the reference it hands on -- because what holds the closure ends with the answer, however a wait ends |
| detached: able to run after its scope ended | a deferred effect, a delayed assignment's timer, an assertion's action, a branch                                             | static storage, a variable whose storage the closure keeps alive through a handle it owns, or an object it holds a share of -- followed through every closure it was captured through        |

A fork branch that `join` waits for is the second kind; one under `join_any` or `join_none` is the
third. The second kind relies on the runtime: what keeps such a closure is owned by the answer the
frame holds -- a waiting closure by the wait the execution's frame holds (`activation.md`
invariant 4) -- so stopping the execution from outside ends it with the wait, and nothing the
runtime keeps can call into a frame that is gone.

**Storage is extended only where the language requires a reference to outlive its scope.** Of every
detached closure, only a fork branch refers to an enclosing automatic: every other one is held by
the language to a value it took or to static storage. So the automatic variables a detached branch
names -- a subroutine's formal arguments among them -- are held in a cell of their own that the
declaring scope and each such branch keep alive, and every reference to the variable reaches that
one cell. Extending a variable's storage changes nothing else about it: not when anything is
evaluated, not when an `output` or `inout` argument is copied back to the caller, which happens when
the task completes (LRM 13.3), and not when a closure that refers to it is cancelled.

## MIR boundary: a place model, not storage layout

MIR carries a place model in the shape of Rust MIR and LLVM IR: a borrowed pointer type, `DerefExpr`
(pointer -> place) and its dual `AddressOfExpr` (place -> pointer), a reference type for `ref`
formals and alias captures, a pointer cast, and a null pointer literal. `self` is a borrowed
pointer. What MIR does not carry is storage _layout_ -- offsets, byte sizes, alignment -- which
belongs to LIR; the engine, not MIR, owns where storage lives.

The deferred-write pattern -- "this place, written later" for an NBA commit, a postponed strobe, a
callback -- is expressed as a closure whose capture list holds what names the place for as long as
the closure can run. Whether a captured field is a snapshot or an alias is the field's _type_: a
value-typed field is a snapshot, a borrowed pointer or a reference-typed field aliases the live
storage (LRM 6.21). A nonblocking assignment never targets an automatic (LRM 10.4.2), so the storage
it writes lives the whole run, as the table above requires of a detached closure; what reaches that
storage may not, since a `ref static` argument is a reference an automatic subroutine's frame holds
(LRM 13.5.2). So the closure captures the reference itself where the target is reached through one
-- a `ref static` argument, a `ref` port -- as a moving closure in Rust captures the pointer it
would dereference, the target's address where it is a variable, and the object whose property it
writes: the handle's value where the source reaches the object through one, and the closure's own
receiver where the property is of the object the method runs on, as a Java lambda naming a field
captures `this`. Either way the closure holds a share of the object, so the object lives until the
update lands however soon its last handle is dropped (LRM 8.29). The write it makes when it lands is
the one an assignment written there makes, so it wakes whatever waits on the place, and a force or a
procedural continuous assignment holding the place holds it against the update too (LRM 10.6).

MIR states waiting as a source language writes it, with no decomposition, and two constructs as two
nodes: awaiting an execution, which ends when another body completes and hands back what it
completed with (LRM 13.3), and stopping at a wait some construct built, which places the execution
where its construct says it carries on (LRM 9.4). Each acts on the frame evaluating it, as a C++
awaiter is handed the coroutine suspending at it: the C++ backend writes `co_await` of the execution
or of the wait, which the awaiting frame's promise hands to an awaiter of the library's, and the
execution backend calls the library's entries for the same steps, handed the frame's promise. The
decomposition into a call, a branch on its answer and a suspend edge is MIR-to-LIR's (`lir.md`).

A value-change wait is ordinary calls: one builds the wait over the whole trigger set, the stop
every timing control shares takes it, and starting a stopped process waits on it again. A trigger --
the place watched, the bit projection read, what decides an event -- is a runtime value the IR
constructs and forwards without inspecting, and the edge an event control was written with is one
enumeration the compiler and the runtime share. The set goes in one call, because what waits is one
execution: between per-leaf calls the wait would stand for none of the control. Building reads
nothing of the engine, since memberships live on what is watched and the wait in the frame, so only
the stop reaches the engine, as every runtime effect does, and it is handed the frame stopping,
which is the one reaching it; nothing finds that frame among what the runtime has running. MIR has
no node for an event control, a trigger, a sampled read or a takeover: a node invented for a runtime
library's shape fails `mir.md`'s test that a mechanical backend translates every node without
deciding anything.
