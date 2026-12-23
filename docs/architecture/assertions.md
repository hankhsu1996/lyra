# Assertions

The compiler does not yet carry out the whole of the concurrent assertion model below. Lowering
refuses by name `cover sequence` and the end of a sequence read as a value (`triggered` and
`matched`, LRM 16.13.5, 16.13.6). The rules below bind each of them regardless.

Every construct the compiler carries answers where it stands, except the ones this doc is about. A
deferred assertion acts later in the time step it was reached in, and may be withdrawn before it
does. A concurrent assertion starts a new evaluation at every tick of its clock, each spanning an
unbounded number of later ticks, any number of them in flight at once, all reading values as of a
moment no reader chose. And the assertion control tasks reach statements and executions anywhere in
the hierarchy while they run. So the questions here are what an evaluation in progress is, what
holds it between ticks, what advances it, what withdraws it, and what a control reaches.

This doc covers the immediate assertions, simple and deferred (LRM 16.3, 16.4); the violation
reports of `unique`, `unique0` and `priority` (LRM 12.4.2.1), which share the deferred report's
path; the concurrent assertions, declarative and procedural (LRM 16.5 through 16.16), and the
`expect` statement (LRM 16.17); the sampled values they and the sampled value functions read (LRM
16.5.1, 16.9.3); and the assertion control tasks (LRM 20.11). The regions all of this lands in, and
the executions of no lineage an action runs as, are [scheduling.md](scheduling.md)'s. A clocking
block reads the same sampled values for its `#1step` inputs and supplies a default clock (LRM 14.12,
14.13), and is otherwise not this doc's subject.

## Sampled values, and the clock they are sampled against

A sampled value function and a concurrent assertion read a value as of the Preponed region of a
clocking event (LRM 16.5.1), before anything in that time step ran, so the value has to have been
taken before its reader existed and kept until it asks; `$past` keeps several.

**A sampled value belongs to the variable or the net.** LRM 16.5.1 defines the sampled value of a
variable as its value in the Preponed region and that of an expression recursively over its
operands, a call being made on the sampled values of its arguments. A net is sampled the same way,
its default sampled value being its type's default (LRM 6.8, Table 6-7). Three things answer with
their current value instead -- an automatic variable, an assertion local variable and a `const'`
cast -- and the exceptions are stated on the variable or the cast, so an expression mixing them is
composed over each part's own answer: `$past(b[i])` is the past `b` at the current `i`.

**It is kept as a copy the next changing slot brings up to date.** Armed storage keeps, from the
moment it is armed, a copy of its whole value and the time slot that copy answers for. The first
change of the storage in a slot brings the copy up to what the storage held as the slot began, by
copying each part the last changing slot changed, and records the part about to change; every later
change in the slot only records its part. A sampled read answers from the copy where the copy
answers for the current slot, and from the storage itself otherwise, since nothing changed it since
the slot began. A part is named by the steps that reach it, whether a select written at the read or
the path a reference was formed by, so `$sampled(mem[i])` and a port connected to `mem[2]` each
answer their own element, found in the copy where it lies there. A net keeps the same way wherever
what it shows changes: a driver's value shown, positions resolution lays, an override. A
continuously driven name whose value comes to be kept elsewhere within a slot (`scheduling.md`)
takes its Preponed answer with it: the place it goes to is armed and answers for the slot what the
place it left did, so a sampled read reads whatever the name names now and asks nothing of where it
was. A sampled name is kept in its own value through time zero, where its default is its own and
that of the object driving it may be another.

Arming goes through the name the reading scope reads, in Activate, after Initialize has run the
declaration assignments the default is defined by (`elaboration_lifecycle.md`). A sampled read of a
`ref static` formal is refused, since the standard does not settle whether it reads the variable a
call passes or an automatic (`language_conformance.md`). At time zero the whole slot answers the
default sampled value, which is the value the declaration assigns for a static variable and the
type's default for a net. A place nothing samples, and a slot a sampled place does not change in,
cost nothing; a slot that changes one costs a record per part it changes, however often it changes
each, and, at its first change, a copy of each part the last changing slot recorded, so the cost
follows the parts changed and not the size of the place. The copy is a second value of each armed
place, made once; where the place holds a handle the copy holds a reference, so an object the place
let go of lives until the next slot that changes the place. A sampled read compares one time and,
where the slot changed the place, finds the part as far into the copy as it lies into the place. A
pass over Preponed that snapshots every armed place fails the bound the engine is built on, since
that work follows the slots that pass rather than the changes made.

**A property of an object is kept by the object, as its classes require.** No scope holds a
property, so no scope arms one. Each class keeps the properties its own bodies take `$sampled` of in
the object they run on, declared or inherited, and an object asks every class of its lineage to keep
its own, so it keeps, from the moment it is made, the value of each such property before the first
write to the object in each time slot. Which properties a class keeps is a fact of its bodies and
not of its declaration, as a static variable of a function is: a unit naming or extending the class
depends on what it declares, and a body that starts or stops sampling a property changes nothing
that unit compiles. An object did not exist in the Preponed region of the slot that made it, so
there it answers with what each property held before its constructor ran, the type's default; that
is also a property's default sampled value, since a property is no static variable (LRM 16.5.1). A
value at a past tick of a property is kept by nothing, since the front end refuses `$past` and a
value change function of a non-static property or method however it is named
(`language_conformance.md`). An object of a class that samples nothing pays nothing, and one that
does keeps a copy of each sampled property from the moment it is made and writes the property over
it at the first write of each slot that writes the object.

**A clocking event is an event control.** What a sampled value function or an assertion samples
against is the trigger set any value-change wait builds, translated as an `@(...)` is. Where the
source writes no clock, LRM 16.9.3 orders the rules that infer one. The procedure's rule (LRM
16.14.6) is answered by the front end's analysis of the procedure, which this compiler reads and
does not restate; the rest -- clock flow through a property (LRM 16.13.3), an action block's leading
clock, the default clocking outside a procedure (LRM 14.12), a property declared in a clocking block
(LRM 16.16) -- the front end checks and does not record, so they are applied where the assertion is
lowered, over clocking events the front end built. Where no rule yields a clock the construct is
refused with the diagnostic the standard requires, never sampled against a guess.

**A history is kept by the process of its clocking event.** A history has to record every tick
whether or not anything was waiting when it happened, which an observation armed by a reader does
not. So what each sampled value function keeps is recorded by the process the instance its body
belongs to has for the function's clock (Where it runs, below), which at each tick records the
sampled value of each piece. The value is the same wherever in the step it is taken, since it is the
one the step began with. `$past(e, k)` reads the kth strictly prior tick (LRM 16.9.3), and a tick is
prior to the time steps after its own, whichever region asks. So a history knows the time step its
newest entry was recorded in, and a read in that same step passes over it. Every reader of the step
then agrees, whether it ran before the process or after it, in the Observed region, the Reactive one
or the Postponed one.

**What is kept is each piece of the operand that has a past.** `$past(e)` is `e` evaluated where the
call stands as of the tick it names: every static variable it reads as of that tick, every
automatic, constant cast and value a procedural assertion saved as it is now. So a value per tick is
kept for each largest piece of `e` that reads a sampled variable and nothing read as now, and makes
no call: operators and selects compute the same over a tick's values whenever they run, while a call
may answer from the state of the run, so it is made where `e` is read, on its arguments' past values
(LRM 16.5.1). `$past(mem[addr])` with a static `addr` keeps one element per tick, `$past(mem[i])`
with an automatic `i` keeps `mem`, `$past(const'(x))` keeps nothing. A piece read inside another
sampled value function of the operand is kept as that function's history holds it, at each tick of
the outer function's clock, so functions nest across clocks with every history of a fixed depth.

Each history is static storage of the body the function is written in, or of the scope where it
stands among the scope's own expressions, so it lives where that body's statics live, which the
process recording it reaches. Its depth is the tick count, an elaboration-time constant, and it is
installed full of each piece's default sampled value, which LRM 16.9.3 requires before the kth prior
tick exists, so it has no empty case and no counter. A read names the entry where the history keeps
it, so `$past(mem[i])` reaches one element of the kept `mem`. A clocking block input is read, by
every sampled read, as the value its block samples at the event (LRM 16.5.1, 14.13), computed as the
block computes it rather than read from the input's variable, which the block writes later in the
same step. Which input a name denotes there is decided where the name is resolved, since a read for
the sampled value denotes the block's sample and any other read the variable. An input sampling by
`#1step` samples its signal's sampled value, so a sampled read from any other scope, by a
hierarchical name or through a virtual interface, resolves to that signal and is kept as any
variable is; one whose signal is an expression rather than a variable or net of the block's scope is
not yet carried out from another scope. Where the value is a handle the history keeps references, so
sampling extends an object's life by at most the declared depth per history: `$past` has to answer
with a handle a member can be reached through (LRM 8.4).

A design that samples nothing pays nothing. No place keeps a sampled value, and no process records
one.

## Concurrent assertions

### An attempt begins where the clock ticks and the enabling condition holds

Annex F.5.3.1 defines a concurrent assertion over a trace `w` and an enabling condition `b`: it
holds iff for every tick `i` where `b` holds, the property holds or is disabled on the suffix from
`i`. `b` is 1 for a declarative assertion, and for a procedural one it is "derived from the
conditions causing a queued evaluation attempt" (LRM 16.14.6). That is the only respect in which the
two placements differ, and so there is one start rule.

A declarative assertion is the same statement standing in an `always` procedure (LRM 16.14.5),
reached at every tick, so the tick of its clock is where its attempt begins. A procedural
assertion's `b` is whether control reached the statement, which is no function of the trace, so it
is observed rather than evaluated, through the queue LRM 16.14.6 describes. That queue is the
deferred report's (below): the entry is submitted into the region's own list where the statement is
reached, records the sources that can withdraw it -- the assertion's own label block, the outermost
scope of the enclosing procedure, and the creating process's execution pass, whose flush points LRM
16.14.6.2 names -- and acts only if all of them still stand. What a matured entry does is start an
attempt rather than issue a report. **Where an assertion sits in HIR follows from this, not from the
grammar:** an enabling condition that is a position in the control flow is recorded by being at that
position, so a procedural assertion is a statement; one whose `b` is 1 is a declaration of its
scope. Neither has an evaluation path the other lacks.

The values LRM 16.14.6.1 requires saved belong to the attempt: it reads them for the whole of its
evaluation, later ticks and its action block included. So the entry captures them where the
statement is reached, as a lambda's by-value captures are taken, and its attempt holds them: an
automatic variable of the procedure as the value it holds -- a read and a `const ref` argument both
name that value, and a write to one is refused by the front end -- and a constant cast as the value
it makes. A static variable is read as its sampled value, and the sampled value of a constant cast
is its argument's current value (LRM 16.5.1). A static assertion and an `expect` save nothing.

Whether a matured attempt begins now or waits is answered against the time step, by the storage that
holds the attempts, which alone knows whether the step has ticked. At a tick the storage opens every
matured attempt and steps each; an attempt maturing after the tick in the same step is stepped then,
alone; one matured before the tick, or in a step with none, waits on the matured assertion queue
(LRM 16.14.6). A matured instance is past every flush point and every `disable` and is no attempt
yet, so a disable condition coming true between ticks preempts only the attempts in flight (LRM
16.12, 16.14.6.4). It begins only where checking is on when its tick comes (LRM 20.11), and a tick
where the disable condition holds discards it.

### Three levels, and what may be pooled

A sequence is a regular expression over letters, each letter the sampled values of the design's
Boolean expressions at one tick (LRM 16.7, F.5.2). What is in flight has three levels, each carrying
the one below, because Annex F writes the joins between them with different quantifiers:

- **An evaluation of a sequence is a set of threads.** A thread is where one partial match stands:
  the part of the sequence it is at, the count of each repetition it stands inside, and its own
  values of the local variables the property declares (LRM 16.10). A match is existential (F.5.2),
  so two threads with one future merge into one. That future is where a thread stands and the values
  a later Boolean, match item or consequent can still read. So two threads at one part merge where
  they agree on those values, whatever each holds in a variable nothing reads again. Which variables
  a read can still see from each part is computed when the property is compiled, as a compiler
  computes which variables are live. A repetition's count is dropped when a thread leaves the
  repetition, since nothing after it reads the count. A counted delay or repetition holds a range of
  counts as one thread, and two ranges join where the counts missing between them are fewer than the
  window holds, so the joined range reaches the window at exactly the ticks one of them would, and
  `##[1:N]` is one thread whatever N. Threads are kept by where they stand, so a thread arriving is
  compared only with the few standing at the same place.
- **An attempt is a tree of property instances.** It starts with one, answering for the whole
  property. Every match of an implication's antecedent adds an instance of the consequent at the
  tick of the match, and `always`, `eventually`, `nexttime` and `until` add an instance of an
  operand at each tick they range over. These operators quantify over their instances (F.5.3.1), and
  a conjunction is not preserved by a union: in `a ##[1:2] d |-> b` one attempt may run two
  instances of `b` a tick apart, and pooled, the survivor's match would hide the dead one's failure.
  So no two instances are pooled. `|=>` is `(R ##1 1) |->`, and the followed-by operators, `if`,
  `case`, `reject_on` and `until_with` are what F.3.4.3 derives them as. The operands of a negation,
  conjunction, disjunction, `implies` or `iff` start together and live as long as what they compose.
  A selection reads what it selects by once, at its start, and is then the one arm it starts.
- **An assertion holds its attempts.** One begins at every tick, each resolves on its own and runs
  its own action (LRM 16.14.3 counts attempts and successes apart), so merging two loses a report
  the standard requires.

`intersect`, sequence `and` and `first_match` start their operands as threads of their own and act
on what those threads match: `intersect` passes on each pair of matches at one tick, `and` each pair
of a match of one operand with a match of the other at or before it, at the later one's tick (LRM
16.9.5), and `first_match` the matches of the first tick there are any. Written where a property
stands, an `and` or `or` of two sequences of one clock is still the sequence operator: read as a
property, each operand would be a sequential property, which may not admit an empty match (LRM
16.12.2), and wherever that reading is legal the two agree. Where the two read at different clocks
it is the property operator, since no sequence operator but `##0` and `##1` joins them (LRM 16.13.1,
16.13.2). An `and` keeps each operand's earlier matches, one of each that a later read cannot tell
apart, and an operand admitting an empty match has matched as the thread arrived. F.3.4.2 defines
`and` over `intersect` with each operand written twice, so a nested `and` compiled from that form
doubles at every level; run as its own operator, each operand runs once. `within` and `throughout`
are their F.3.4.2 forms over `intersect`. A thread's local variables follow F.5.5: each operand of
`or` goes on with its own values, and a pair joined by `intersect` or `and` goes on with the left
one's, taking each variable the right one assigned. A match item runs at the end of the match it is
attached to, in the order written (LRM 16.10, 16.11); a subroutine call among them evaluates what it
is passed by value there, and is made in the Reactive region of that time step as an execution of
its own, as an action block's statement is. An instance that declares local variables starts on its
own copy of them: its formals that are local variables first, every actual read before any formal is
set, then its declaration assignments. A recursive instance (LRM 16.12.17) is such an instance of
the property it repeats, so a recursion counting down a local formal holds one instance per step
that is still unsettled, and an instance whose answer is one operand's passes that operand's on.

In the engine, advancing is one function at every level: an evaluation's threads go on according to
the letter of the step, the same for every evaluation of every attempt. A single merged set per
assertion, advanced like a state register, fails both joins above; only a property that has neither
can be run that way, which is what an obligation is (below).

### A property of several clocks

**A part of a property begins at a time step, and reads at the first tick of its own clock from
there.** F.5.1 defines a Boolean under a clock that way, so where one part hands over to the next
names a step and no clock: `##0`, `|->`, `#-#`, `if` and `case` go on at the step what precedes them
ended, and `##1`, `|=>` and `#=#` at the next (LRM 16.13.1, 16.13.2, F.3.4.3.3). A change of clock
is therefore no construct of its own, only a hand-over whose far side waits for another clock, and
with one clock nothing waits. What reads or counts at ticks -- a Boolean, a delay, a counted
Boolean, an operator ranging over ticks, a synchronous abort -- states its clock; what joins or
branches states none, and an asynchronous abort belongs to none. An operator that moves through time
counts the clock that flows into it, whatever its operand's is, and begins at that clock's first
tick (F.5.1.2). A local variable a property declares is set at the first tick of the clock the
property begins with, once for each where it begins with several (LRM 16.13.7).

**A time step is evaluated once every clock ticking in it has been heard.** Which of two processes
wakes first is not fixed (LRM 4.7), and an abort under one clock can decide what a Boolean under
another would, so evaluating at each clock as it is heard would answer by that order. The clocks
heard in one pass of the Observed region are evaluated together as the pass ends. A clock heard in a
later pass of the same step is read at that step by what still waits for it; what the earlier pass
settled stays settled, since its action may have run in the Reactive region between them. An event
occurring twice in one step leaves the behavior undefined (LRM 16.5), so nothing is spent on telling
that step from two.

**A step no clock ticks at is evaluated only where something can be read there.** With one clock the
step after a tick is the next tick, since a clocking event equal to the one in force changes nothing
(LRM 16.13.1). With several, a part handed over to the next step begins there whatever ticks, and
three things can tell: an asynchronous abort, whose condition is read at every time step from the
one it begins at (LRM 16.12.14); a condition of one that changed; and the end of the run, which asks
what has begun. So a property with such an abort is evaluated at the next step the run has where a
part is due there, and at the end of the run one more step is taken where time moved past the last.
No time step is made for it. An asynchronous abort is read in the Observed region with everything
else at its step, under one clock too, so of two aborts holding at one step the outer decides.

What a property of several clocks costs follows from this: a call in the process of each clock it
reads at, and at each step one of them ticks, the attempts in flight. A clock written over by
another before anything reads at it is none of them.

### What an evaluation answers, and when an attempt reports

A finite trace admits four answers (F.5.3.2): holds strongly, holds, pending, fails. They are
ordered, and the two ends are settled: no continuation can satisfy what fails or fail what holds
strongly. The two between are what the trace as it stands says, read as F.5.3.1 reads a finished
trace. Negation reverses the order; a conjunction is the least of two answers and a disjunction the
greatest; `implies`, `iff`, `if` and the followed-by operators are what F.3.4.3 derives them as. A
sequence answers holds strongly once it matched. Before that, the question is whether a match still
comes when the trace goes on with letters every Boolean holds at. F.5.3.1 defines a weak sequence
this way. Where a match comes, a weak sequence holds and a strong one is pending. Where none comes,
both fail. A partial match still running does not answer this. `intersect` needs both operands to
end at one tick, and two sides that each still run may never do so. The engine works out once per
property whether a partial match at each part of a sequence reaches its end on such letters. Inside
an `intersect`, it also runs a copy of what the `intersect` holds on such letters to see whether the
two sides ever join. Such a letter satisfies a Boolean and its negation alike (F.5), so there a goto
or nonconsecutive repetition both counts the tick and lets it pass, and the two sides can still meet
at any length the trace leaves open. An `and` can still match where every side not yet matched can,
and some side can match again. The answer ends no partial match. One that cannot end goes on running
beside those that can, because a match item runs when its own subsequence matches (LRM 16.11). So in
`(s1 intersect s2) or s3`, what `s1` attaches runs even where the `intersect` never matches. A
property whose answer is settled ends with every partial match it holds, the attempt's own included,
since LRM 16.12.2 reads a sequence property as its `first_match`. An implication answers the least
of its instances' answers, counting those already settled and gone, and of its antecedent's own. The
antecedent answers holds while it can still match in that sense, and holds strongly once it cannot.
`always` answers the least of its instances' answers and `eventually` the greatest, and a tick of
the range not yet reached counts as holds for a weak one and as pending for a strong one; `until`
answers the least of its left operand's instances up to the first tick its right operand holds, and
while none has, what its strength says of the trace as it stands. An abort answers holds, or fails,
at the first tick its condition holds while its operand is unsettled, and its operand's answer
otherwise; an asynchronous one tests its condition at each time step, ticks or none (LRM 16.12.14).

**Strength belongs to each sequence; the statement only gives the default.** LRM 16.12.2 reads a
bare sequence as `weak` in an `assert` or `assume` and `strong` in a `cover`; `strong(s)` and
`weak(s)` say it outright, and `not` keeps each sequence's strength while exchanging what it demands
(LRM 16.12.3). Strength is stated per sequence where the property is translated into HIR, and
decides only what that sequence answers before it has matched.

An attempt reports once its answer is settled and not before, since every combination keeps the two
ends of the order: it fails at the first tick its answer is fails and holds at the first tick it
holds strongly (LRM 16.14.3). Combining operands' answers can settle an attempt a tick later than
the earliest tick no continuation could change it, never earlier. A run that ends with an attempt in
flight is the one case no tick resolves: its answer as it stands is the neutral verdict on the
finished trace (F.5.3.1), which is the clause's own reading of `not a ##1 b` when the clock stops
after `a` (LRM 16.12.3). So it succeeded where its answer is at least holds and failed otherwise,
for every statement, and the statements its answer selects run once the run has stopped and before
the `final` procedures, which read what they wrote, since no time step is left to hold a Reactive
region. An attempt whose tick shares a time step with the `$finish` that ends the run reports
nothing at that tick, whichever of the two the step runs first (LRM 16.5, 20.2).

Each answer carries whether the evaluation was nonvacuous, computed beside it operator by operator
by LRM 16.14.8's rule: a sequence is, a negation is where its operand is, a conjunction, a
disjunction and `iff` are where either operand is, `implies` is where its left operand holds and
both are, and an implication is where one of its instances is. So `implies` and `iff`, which answer
as other operators do and differ in vacuity, are terms of their own. Whether an operand holds is
read on the trace so far, as every answer is: a weak left operand of `implies` still able to match
holds where a strong one does not. An immediate assertion has no vacuous success.

### Where it runs

**A scope has one process per clocking event, which runs everything the event has evaluated.** It
waits on the event, and each tick wakes it in the Observed region of that time step (LRM 4.4.2.5,
16.5), where it runs in turn what each assertion of the scope under that event evaluates and takes
what each sampled value function under it keeps. None of these waits, and LRM 4.7 fixes no order
among them, so one wake serves them all, as a person writing the checks by hand would put them in
one `always`; a process for each fails on cost, since the wake and the walk to the process then cost
several times a simple check. What one assertion evaluates is a function of its own where it is
code, so the process stays as long as its list and no function grows with the number of assertions.

**Which events are equal is stated in HIR.** LRM 16.13.1 speaks of clocking events being equal, and
the front end answers it for two events it can compare, so the translation into HIR numbers the
events of a scope, equal ones alike, and a lowering compares numbers and never expressions. Two
events it cannot show equal keep a number each, which costs a wake and answers the same. A name an
instance reaches through a port may be one clock in one instance and two in another, so events are
compared as the unit's text names them and never as one instance resolves them. Events of different
scopes are not joined: a generate block is constructed as a scope of its own, as many times as the
run makes it (`north_star.md`).

At the clock the property begins with (LRM 16.16.1), the attempts matured and a static assertion's
own begin, and at every clock it reads the live ones advance. The statement the answer of each that
resolved selects, where it selects one, runs in the Reactive region (LRM 16.14.1), as an execution
of no lineage, since two attempts resolving together owe two actions side by side: started where the
statement may wait, called to its end where it cannot (`scheduling.md`). The statement runs as the
procedure whose execution decided it -- the clocking event's process, or for a procedural assertion
the procedure that queued the attempt -- and draws from the generator that execution handed over
where the attempt settled, as a deferred assertion's action does (LRM 18.14). Where the source
writes a `disable iff` or an asynchronous abort on a property an attempt of which can outlive its
tick, one more process waits on what those conditions read and has them tested between ticks (LRM
16.12, 16.12.14). An answer that selects none -- a success with no pass statement, or an outcome the
assertion control turned off -- places nothing there, and the statements of one assertion's attempts
resolving at one tick are run by one entry in the region, in the order their attempts resolved.
Where a satisfied wait places the process is chosen where the process is registered, as a clocking
block's sampling is placed at the occurrence, so the engine learns nothing of what an assertion is.
Waking it in the Active region fails LRM 16.5: the values a design writes in Active and NBA are what
the region order settles before an assertion looks, and handing the tick on from there to Observed
costs a second context and a kept effect on every tick, for nothing the standard asks. An attempt as
a coroutine fails the merge the three levels rest on: two partial matches have to be compared to be
merged, and a suspended frame cannot be.

**The property is compiled to a program at HIR-to-MIR, and what runs it each tick is chosen by the
program's shape.** HIR holds the sequence and property tree as LRM 16.7 and 16.12 write it, which is
what the user wrote (`hir.md`). Every range bound and repetition count is an elaboration-time
constant (LRM 16.7), so the lowering compiles the tree to a program as a regular-expression library
compiles a pattern: the parts of each sequence and property and how they connect, every bound a
number in it. The design carries the program as a constant. A named sequence or property instance
enters its declaration instantiated, the body with the actuals substituted (F.4.1), as a call of a
template enters its specialization; a recursive one enters again the instantiation it stands within,
so that one is a part of the program entered from more than one place. So what a build writes for an
assertion follows its text and none of its bounds.

What a tick costs is held to what a person writing the same check by hand would pay, so the program
is run in one of three ways, each the one such a person would write for its shape, the first two for
a property of one clock:

- **A one-tick property**, which settles at the tick it begins -- one with no temporal operator,
  such as `a |-> b` -- is a check written as code, as a deferred immediate assertion's is, reading
  each Boolean only where the answer still depends on it, so the property's connectives carry
  vacuity as LRM 16.14.8 says. A static assertion's is a function the clocking event's process
  calls: whether its control allows checking, whether its disable condition holds, the property, and
  the statement the answer selects. Nothing of an attempt is left after that, so it has no storage
  for attempts and nothing watches its disable condition. A procedural assertion's attempt is queued
  before it is evaluated, so it is held until its tick, and its closure answers the tick's outcome.
- **An obligation** -- a trigger Boolean, or none, then a delay window `##[m:n]` or `##[m:$]`, then
  a target Boolean, with no local variable and no match item -- is a queue of the ticks it was
  triggered at, each with what its control allowed as it began (LRM 20.11). Every entry waits the
  same window, so the oldest is always the next to fail and the entries inside the window are a run
  at the front: a tick reads the target only where the front is inside its window, and settles as
  many entries as it reports. This is the fixed-timeout timer queue. It runs a static assertion's
  attempts, which share one closure; a procedural assertion's attempts each hold what they saved,
  which their action may read, so they run as the third way.
- **Every other property** is run by one engine in the library, compiled once into the runtime,
  which states what each operator means (Annex F) for every assertion, by the three levels above.

Which way runs a program is a function of the program alone, asked by the lowering to choose what an
assertion keeps and what code answers it, and by the library to choose how to run it, as a calling
convention is computed by caller and callee from one signature, so nothing crosses between them for
it. The first two are written as code because the code is no larger than the Booleans it reads; a
matcher generated for every property is several hundred statements beside the text, paid by every
assertion of a design that states them by the thousand, so the general case stays in the library.

**The design's expressions stay generated code, and the attempts are runtime storage.** The program
names each Boolean and each action -- a match item, a declaration assignment, the setting of a
formal, a join -- by number, and never reads a value of the design. Each attempt asks a closure, the
attempt's code bound to the values it was made with, one type per statement and any number of values
of it; it answers the engine's questions about one numbered Boolean or action on one thread's
values, and whatever else reads what an attempt saved -- a test of the disable condition, the
statement its answer selects -- is a call of it. A Boolean that reads neither a local variable nor a
value the attempt saved is asked once per tick for every attempt of the assertion. A thread's local
variables live in the closure, which keeps each variable's value per context number the engine hands
it. A Boolean or an action takes from that context only the variables it reads. An action then keeps
only the ones it reads or sets, as a lambda captures only what its body names. The cost of each
follows the variables it names, not how many the property declares. The engine counts who holds each
number and asks for a copy before a write to one another holder shares. What a tick has visited
holds a share, because the values a thread arrives with decide the merge before its action runs, so
an action always writes a copy. The program states, for each part, the variables a later read can
see from there. The engine names that set when it asks the closure whether two contexts are one, and
the closure compares those variables alone. How many attempts are live and how many threads each
carries is storage belonging to whatever replicates the statement, as its control does. That storage
keeps what a settled attempt leaves for the next one, as a regular-expression engine keeps its
working state between searches: the attempt's evaluation, every list inside it, and the block its
closure lay in. So once as many of an assertion's attempts have been in flight together as ever will
be, it allocates nothing per tick, but for the values of a property's local variables, which an
attempt holds for as long as it must remember them. An attempt begins in the evaluation the last
settled one left and takes its first tick there, and is kept in flight only where that tick leaves
it unsettled. A static assertion saves nothing, so all its attempts read the design through one
closure, made where the storage is filled as the design activates. What a tick works through and
leaves empty belongs to the thread running ticks, not to any evaluation: it is lent to each tick, as
a regular-expression engine's pool lends a search its cache, so an attempt that is waiting keeps
none of it. A MIR node for a sequence, a property or an attempt fails `mir.md`'s mechanical
translation, and an engine reading the design's expressions would be an interpreter inside a
compiler. MIR gains one library type, the member holding an assertion's attempts, and LIR nothing.

**The disable condition reads current values, not sampled ones** (LRM 16.12), tested from the start
of the attempt in the Observed region through its end inclusive. A disabled evaluation is a third
outcome, neither success nor failure, and runs no action statement (LRM 16.14.1). Each attempt is
tested on its own, but one that reads no value an attempt saved has one answer for all of them at a
moment, so it is asked once per test and that answer is read for every attempt in flight.

### The expect statement

`expect` is a wait (LRM 16.17): the process reaching it starts a single attempt at the next tick,
blocks until the attempt succeeds or fails, and goes on once the Observed region the property
completed in is over. The property may read the process's automatics and `ref` formals as of the
Observed region, every tick of its clocks is evaluated in the Observed region of its time step --
for a program's process too, which is woken only in Reactive -- and the property stops being
evaluated when the process stops waiting. So the wait is what watches the clocks and the disable
condition while the process is parked: a tick is handed to the Observed region of now and a change
the disable condition reads to the Active region, each through a queue node the wait holds, running
code of the waiting body bound to its frame. The wait is a local of that frame, so ending the scope
takes the queued work with it. The evaluation the wait holds -- the prepared property, the attempt's
state, the block its closure is made in -- belongs to the statement, which keeps one per process
waiting at it at once: a reach takes a free one and builds one only where none is, and the wait
gives it back as it ends, its attempt ended and its contexts returned, so a statement reached in a
loop allocates nothing once its first reach has. The process is woken once, by the answer, into the
region its own set runs woken work in; a disabled attempt answers nothing and wakes nothing. Waking
the process at each tick to step the attempt fails LRM 16.5 for a program's process, which would run
after the Observed region it is evaluated in. A clocking event only the waiting process could decide
has nothing to watch it and is refused. A sequence standing as the property is read strongly
(F.3.4.3.1).

## Deferred reports

A deferred immediate assertion (LRM 16.4), a violation report of `unique`, `unique0` or `priority`
(LRM 12.4.2.1), and a procedural concurrent assertion's pending entry (LRM 16.14.6) are each placed
where the statement is reached and act later in the time step. What the standard requires of them:

- Evaluation is where the statement is processed; the report or action is later in the same step. An
  observed (`#0`) report matures in Observed and acts in Reactive; a final one matures and acts in
  Postponed (LRM 16.4.1).
- Maturity is one-way: a matured report can no longer be flushed (LRM 16.4.1).
- Flush points differ by clause: a process resuming after an event control or wait, an `always_comb`
  or `always_latch` resumed by a dependency, and a `disable` of the process's outermost scope for a
  deferred assertion (LRM 16.4.2); the first two alone for a violation report (LRM 12.4.2.1).
  Disabling a task or a non-outermost scope flushes nothing.
- `disable` of an assertion's label cancels that assertion's pending reports (LRM 16.4.4), a label
  making a named block (LRM 16.3).
- A report's identity is an assertion paired with the process that executed it, so one assertion in
  a function holds pending reports in several processes, each flushed on its own process's terms
  (LRM 16.4.5); a deferred assertion outside procedural code is treated as in an `always_comb` (LRM
  16.4.3).
- The observed form is not glitch-free: a matured report can be followed in the same step by a
  further execution reaching the opposite result. The final form is, because no earlier region of
  the slot runs after Postponed (LRM 16.4.1, 16.4.2, 4.4.2.9).
- Only the action call is deferred: the subroutine's arguments are evaluated on each failure, so
  their side effects survive a flush (LRM 16.4.1).

**A qualifier is lowered as the assertions it states, never as a qualifier kind.** `unique` asserts
uniqueness and totality, `unique0` uniqueness, `priority` totality, and a catch-all -- an `else` or
a `default` -- discharges totality ([language_conformance.md](language_conformance.md) holds the
`default` ruling). Each live assertion is decided by itself and makes its own report, naming the
assertion in the standard's words. Totality is the statement reaching its fall-through, so it needs
no arm's predicate; uniqueness needs every arm's, and LRM 12.4.2 and 12.5.3 evaluate every arm for
`unique` and `unique0` regardless. A statement left with no live assertion is lowered as the
unqualified statement is and stops at the first match, so a qualifier never changes what its
statement evaluates beyond what the standard asks. A qualifier kind carried past HIR-to-MIR fails
`mir.md`'s mechanical translation: each consumer would rederive which assertions it makes, and the
`default` ruling would be answered once per consumer.

So a pending report's placement belongs to an ordered, append-only structure, while its validity is
revocable at two granularities by events that structure knows nothing of, until a commit point after
which neither applies. That is the second of the two answers the field has to such a tension --
validate at the commit point, as optimistic concurrency control and a fencing token do -- rather
than notifying holders, as `std::stop_token` does.

**A report stays where the engine put it, and withdrawal is a refusal to act.** It is submitted into
its region's own deferred-effect list where the statement is reached, and nothing takes it out, so
no registry of processes holding reports exists to keep in step with queuing, flushing and
termination. A container per process, searched at maturity, fails that: the engine would walk every
process or keep a registry, for an inspectability nothing requires.

**A report records each source that can withdraw it, as it stands when the report is made, and acts
only if every one still stands.** The assertion's own label block and the outermost scope of the
enclosing procedure are recorded as a `disable` target's cancellation source and the generation
captured from it, so a `disable` withdraws a report through the one act it already performs,
advancing its target's generation, and no second cancellation mechanism stands beside it. The
process's execution pass is a token the reports hold and a flush point marks withdrawn. A flush
point that finds no report holding the pass leaves it standing for the next pass, so a process whose
reports all mature between its flush points makes one token, not one per pass. The process going
away withdraws nothing, since termination is no flush point and a report queued in a body's last
pass still matures. The generation of the statement's assertion control is a fourth source, which a
Kill advances (below). What a report records is per construct, which is how one queue serves two
clauses: a deferred assertion records all of them, a violation report its process pass and its
control. One validity token per process alone fails LRM 16.4.4, since it cannot tell one assertion's
reports from another's. A cancellation source that notifies its dependents fails twice: it has to
find them, and it is one-shot, where a scope a `disable` ended is live again when next entered.

**Maturity is the commit point.** In the maturing region the report tests its sources once; if all
hold it is committed to its acting region and the record dropped, after which neither a `disable`
nor a re-execution reaches it. The observed form's residual glitch is reproduced, not removed:
removing it would answer differently from the standard.

**The action is a body of its own, built where the statement is and run once it is due.** The action
is one subroutine call, and the subroutine may be a task, so what a report carries is a body run at
maturity as an execution of no lineage in the region it acts in (`scheduling.md`). A body that can
stop is started as a process with a frame of its own; one that cannot is called to its end, made
where the assertion's control keeps it in the effects of the region it matures in. It takes the
scope of what reached the statement and a generator that one hands over. Each argument the call
reads as a value is evaluated at the statement and carried in, as a C++ lambda's init-capture is,
and one it designates -- a `ref` or `const ref` actual -- is designated in the body when the call
runs; arguments are evaluated on every outcome that selects the action, so a flush discards the call
and keeps their effects. The default report is the same shape with no call, and a deferred `cover`
holds back the hit it records with its statement, so a withdrawn report credits nothing. MIR states
the deferred action and where it matures, as a callable and a call, and nothing of sources,
generations or queues.

## Assertion control

The control tasks select what they act on by hierarchy, name, type and directive (LRM 20.11, Tables
20-6 and 20-7): a list of scopes or assertions, `levels` below each named instance counted as
`$dumpvars` counts them (LRM 21.7.1.2), a statement label naming its assertion. `directive_type` is
checked only for assertions; `$asserton`, `$assertoff` and `$assertkill` are `$assertcontrol` with a
fixed mask, so `$assertoff` reaches no violation report and `$assertcontrol(4)` reaches every one.
Off stops new attempts and new reports and leaves those executing, their actions and queued reports
alone; Kill also aborts the attempts executing and flushes reports not yet matured, then stops
checking until On; On, Off and Kill do not reach an `expect`. The action controls choose what an
outcome runs, the default `$error` included, for assertions and `expect` and not for violation
reports, and an assertion already executing is unaffected (LRM 16.14.8 tells vacuous and nonvacuous
success apart). Lock keeps what it locks from every change until Unlock.

**Every statement the tasks select owns a control, as static storage of the statement.** It is
declared by the scope the statement stands in, as a static variable is, and lives where that
statement's other static storage lives: one per instance of the declaring scope, one per replication
of the class where a class method declares it ([`lifetime.md`](lifetime.md)), and one for the
program where a package subroutine does. A statement a loop or a reentrant task runs many times is
one control, as LRM clause 39 gives each assertion one handle with the tasks' own enable, disable,
reset and lock callbacks. One state per type and directive for the whole run fails LRM 20.11's
naming of an instance, a block or an assertion; a control per scope inherited by its statements
fails Lock, which would have to say which of an inherited state and an override it protects.

**Being that handle, a control also holds what its statement is and what it observed.** It is
described with where the statement is written, which LRM 39.3.2 lists among an assertion's static
information, and an immediate cover records each evaluation, and whether it succeeded, on its
control (LRM 16.3, 40.5.2). So a coverage goal is an immediate cover statement in each instance
holding it, or in a class or the program -- each specialization of a parameterized class its own --
and two statements are two goals wherever they are written, a macro writing several at one place
among them. At the end of the run every immediate cover's control is reported in the order the
controls were registered, one never reached as evaluated no times; a line names its goal by where it
is written and the instance holding it, and numbers the goals one holder has at one place. A goal
told apart by where it is written fails both ways: a macro writes several statements at one place,
and the same statement in two instances is two goals (LRM 39.3.1).

**A control is registered as the design is resolved, at every scope above it.** It is recorded at
the instance holding it and at each scope above, with how many instance levels below each it stands,
and within each named block and task it stands in; one no instance holds -- a class's or a package's
-- is recorded with none. A task naming an instance or a generate block takes what was recorded
there fewer than `levels` below; naming nothing, the same at each top and every control no instance
holds; naming a block or a task, what was recorded within it. A name standing for several scopes --
an array of instances, a loop generate construct's blocks found as the task runs (LRM 23.3.2, 27.4)
-- is each of them. A scope where no controlled statement can stand selects nothing, and a list
whose every name selects nothing is not a call naming no list. Registration precedes every
initializer. An initializer anywhere in the design may call a task, the standard orders no
initializer before another (LRM 10.5), and what the task selects is fixed by elaboration (LRM 3.12),
so the task reaches every statement it names whatever order the instances are brought up in.
Applying a control twice leaves what once does. So a task costs the controls under the scopes it
names, and registering costs each control the depth it stands at. Walking the hierarchy from the
named scopes on each call fails that bound for a testbench toggling assertions around every test,
over scopes that mostly hold none. A statement can run before the design's storage is brought up --
a function a parameter is computed with runs while the design is built -- and a control is usable
from the moment its storage exists.

**What an execution may do is read once, where it begins, and kept.** An immediate assertion reads
it as the statement is reached, a deferred one decides there which action it queues, a concurrent
attempt records it as it opens, an `expect` as its wait begins. This one rule is LRM 20.11's
"executing is not affected" for every statement alike. A deferred assertion reached while checking
is off queues nothing, and a violation report raised then is dropped as it is made. An immediate
assertion reached while checking is off evaluates nothing of itself, its expression included, so a
call written there is not made. LRM 20.11 says only that Off stops the checking, and a disabled
assertion's expression goes unevaluated in C, under `NDEBUG`, in Java and in Rust's `debug_assert!`,
which is why a testbench is told never to put work it needs in an assertion.

**A build that checks no assertions is the run with every statement `$assertoff` selects turned off
before time zero and kept off, as no Unlock reaches.** Such a statement is lowered as one that does
nothing, with no control and no attempt, so it costs the run nothing; the blocks it opens are scopes
of the design all the same, nested as written, and what they declare is declared as the checked
build declares it, so a static variable in an action exists from time zero, starts at its initial
value and is read by name from anywhere. A `disable` naming such a block reaches a block nothing
runs in, and a control task naming one selects no statement. An expect and the violation reports of
`unique` and `priority`, which `$assertoff` does not select, are kept, and what an `always_comb`
wakes on is still read off its whole text (LRM 9.2.2.2.1). A checker instance is not one of these
statements: what it holds besides its assertions runs whatever the controls say (LRM 17). A form
this build lowers no part of names the build as the way past a refusal of it, and no other does.

**Kill reaches what has begun by two means, chosen by who holds the work.** The control holds its
assertion's attempts, so a Kill discards them where they are. A report the region holds is not the
control's to find: it records the control's generation as it is queued, a Kill advances it, and the
report acts at maturity only while it still stands, as every other withdrawal of one does. A Kill
that searched the region's lists for its reports fails the deferred report's placement above, since
those lists know nothing of assertions. On does not bring either back.

**Every layer above the runtime holds what it holds for any other static cell and call.** HIR
declares each controlled statement in its scope with the type and directive a task selects it by and
where it is written, and writes each name of a task's list as what it names -- an object, the
objects of an array, the blocks of a loop, the extent of a block or subroutine. HIR-to-MIR gives the
control a cell, describes it as its storage is constructed, registers it as the design is resolved,
reads it where an execution begins, records an immediate cover's evaluation on it, and lowers a task
to one runtime call per scope it names. The tables' meanings, Lock, which controls a task reaches,
the generation and the cover report are the runtime's. A design that calls no task pays one cell and
one registration per controlled statement, and one read where each execution begins. A control type
Table 20-5 does not give selects nothing, and the call is ignored with a warning.
