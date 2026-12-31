# Language Conformance

What source text Lyra accepts, who decides it, and how a text nobody is sure about gets ruled on.

Three of the rulings below are not yet what Lyra does, and they bind Lyra regardless. The front end
Lyra pins accepts a string or a class handle as a member of an untagged union, a `$timeformat` given
some of its arguments, and an `$inferred_clock` where no clock is in force. Lyra then refuses each
where it reads the front end's representation, while the rule places that refusal in the front end.

## The rule

**Lyra targets IEEE 1800-2023 and delegates language analysis to a chosen version of its front end.
By default it takes the front end's range of accepted text and the severity of its diagnostics, and
lowering does not judge again whether the source is legal. Lyra carries out what the front end's
analyzed representation means. Where neither the standard nor that representation's contract says
what an accepted text does, Lyra chooses the simplest behaviour. An error of analysis is corrected
in the front end, and an error of execution or a missing capability is corrected in Lyra.**

### A text the standard forbids or does not settle

**A text the standard forbids that the front end accepts, and whose meaning no rule of the standard
for the nearest text it allows supplies, is the front end's to refuse, and is refused in the version
of it Lyra pins.** A missing diagnostic is an error of analysis like any other, and a check of it in
Lyra would be the second set of rules this page rules out; where the front end already checks the
neighbouring texts, the check belongs beside them. A forbidden text whose meaning the nearest
allowed text does supply is carried out as the front end analyzed it, and one the front end accepts
because other tools read it so is a compatibility choice its options decide (consequence 6).

**A text the standard does not settle, whose meaning no rule supplies, is refused too, under the
stricter reading.** The front end is not wrong to accept it, and giving it a meaning would be
designing semantics the standard declined to give, which every tool would answer differently. The
reading is taken in the front end where the front end's own check is the one every use of the text
passes through -- what a reference may name, for one -- since a check kept in Lyra would have to
list the uses and would miss the next. Otherwise Lyra refuses it where it reads the front end's
representation, before any lowering, as an error saying in words what the language does not allow.
Either way the ruling is recorded below. Where what forbids a text or leaves it unsettled is a value
of the running program -- which constraint blocks are on, which variables a call chooses (18.8,
18.9) -- no check before the run can see it, and the runtime refuses it where that value is known,
as an error placed at the call.

### Who is responsible for what

The responsibilities are split three ways.

| Layer                | Responsibility                                                                                                 |
| -------------------- | -------------------------------------------------------------------------------------------------------------- |
| Language policy      | The IEEE version, the front end version, the default options, and the compatibility modes a caller may select. |
| Front end            | Parsing, type checking, constant evaluation, language diagnostics, and the analyzed representation.            |
| Lowering and runtime | What the analyzed representation means when run, and a report for what is not yet carried out.                 |

**That the front end accepts a text means the text passed language analysis.** It does not mean Lyra
can yet carry it out, and it does not mean the front end has defined everything it does when run.

**The hand-off is the analyzed representation and its contract.** The contract is the nodes, their
types, the constants the front end evaluated, and the meaning the front end commits to for them. The
shape a tree happens to take is not part of it. Lowering keeps every decision the front end made,
even for a text the standard leaves undefined, and decides only what the front end left open.

The goal is that a text the standard allows is accepted and does what the standard says. A case that
fails it is a defect, either the front end's (fixed in the version Lyra pins, and reported upstream)
or Lyra's (a bug, or a gap reported as one).

### Why Lyra adds no rules of its own

Lyra adds no rule of its own accepting a text because a design runs on some other simulator. Tools
that take a text the standard forbids do not agree on which texts or on what they mean, so a rule
added for one tool copies that tool's choice, and the design then means what that tool decided.

Lyra takes the front end's defaults because language analysis then has one implementation. A second
set of rules beside it, as a table of diagnostics to raise and lower or as checks in lowering, would
drift from the first, and every difference between them would be a disagreement never argued where
it could be settled.

### Consequences

1. **The default options are the front end's, with two kinds of exception.** Where the standard
   leaves a choice to the tool, the front end is not wrong whichever way it went, so nothing can be
   corrected upstream, and the policy makes the choice itself (see _Given a meaning, but a tool may
   refuse it_ below). A limit the standard lets a tool set is such a choice, and Lyra leaves it
   where the front end sets it: a packed type may be limited to no fewer than 65,536 bits (6.9.1,
   7.4.1), the front end's limit is 2^24 - 1 bits, and Lyra sets none of its own below it, since no
   cost in Lyra follows a declared width. In the text of a release a project takes as published, and
   in the text Lyra supplies itself, nothing the front end or Lyra classes as a warning is shown or
   stops the build, even where the front end's reading of the standard makes it an error, since
   nobody building the project can change that text ([project_model.md](project_model.md)). No other
   default is overridden, in either direction.
2. **One class of forbidden text the front end refuses is run when a caller asks for it, as a
   compatibility extension.** Its boundary is stated in advance and drawn by the standard rather
   than by any tool's answer: the text is in common use, the meaning Lyra gives it is stated here
   and built from the standard's rules for the nearest text it allows, and no allowed text says the
   same (see _Forbidden, run as an extension when asked_ below). It stays an error by default.
3. **Lowering does not judge again whether the source is legal.** It carries out what the front end
   analyzed and never inspects the form the source wrote it in. The one refusal of Lyra's own, of a
   text the standard gives no meaning, is made before lowering, where the front end's representation
   is read, or by the runtime where only the run decides it. A reader sees one of five outcomes, and
   Lyra says which.

   | Situation                                                                                         | Reported as                                                                                                           |
   | ------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------- |
   | The front end refuses the source                                                                  | The front end's diagnostic. Lowering does not run.                                                                    |
   | The front end accepts a text the standard gives no meaning, ruled on below                        | An error where it was written, or at the call where only the run decides it, saying what the language does not allow. |
   | The front end accepts it and builds nothing to carry out (a tolerant reading, or nothing relaxed) | A refusal where it was written, saying the text has no behaviour to carry out.                                        |
   | The front end accepts it and Lyra does not yet carry it out                                       | A gap, naming the construct.                                                                                          |
   | The representation breaks the hand-off contract                                                   | A compiler error, never a statement about the source.                                                                 |

4. **An accepted text with no defined meaning gets the simplest behaviour, stated where it is
   carried out.** Where the standard gives a text no meaning and the front end's contract does not
   supply one, what Lyra does with it is an execution policy, and the comment beside the code that
   carries it out is its record. It becomes a ruling below only where the choice changes what the
   program computes, and a ruling never records the front end's behaviour in full.
5. **What goes upstream is decided by evidence, not by severity.** A suspected analysis error, a
   missing diagnostic, or a meaning that contradicts the standard is fixed in the version Lyra pins
   and reported with the clause and a reduction. A text the front end accepts deliberately as an
   extension is not a defect for being nonstandard, and neither is a meaning its author keeps
   against the clause once the conforming one is offered: the version Lyra pins would otherwise
   carry a change upstream will not take at every move to a release, so Lyra carries out that
   meaning, and the ruling below says where it departs. For a text the standard does not settle,
   Lyra's position in that discussion is the stricter reading.
6. **A caller, or the declaration of the design being built, may select a named compatibility mode
   or front end option** (`--compat`, or an option for a single reading, such as
   `--allow-hierarchical-const`). Lyra applies the corresponding analysis rules and stands behind
   the mode as it does the default. It does not promise to behave the same as any other simulator.
7. **A build may select a dialect of execution where the standard leaves the schedule to the tool
   and a common style relies on one choice of it.** It is an option of Lyra's own lowering, never of
   analysis, and it changes what a program computes, so it is chosen where a library is compiled,
   stated in what the compiler lowers, and off by default; the default keeps the standard's reading.
   There is one: `--coalesce-comb-updates`, under which an `always_comb` or `always_latch` is
   triggered by the net change another's execution leaves rather than by each update it makes
   ([scheduling.md](scheduling.md)). A design that does not settle under the default is told of it
   by a note.

### A form left a gap on purpose

Two features the standard defines apart can combine into a form whose cost is out of proportion to
either. Lyra carries such a form out when its meaning is clear, when it follows from what Lyra
already builds for each feature, and when what it costs falls only on designs that write it.

It stays a gap, refused as not yet supported, when carrying it out needs an analysis across units
that nothing else needs, makes designs that do not write it pay, or needs a record with no bound.
The refusal is made at the narrowest combination, and the meaning Lyra would give the form is ruled
on below all the same, so the gap is one of building and not of reading. That a form is rare is not
on its own a reason to leave it a gap. That it is rare and needs a large mechanism is one.

## Ruling on a disputed text

A design stops, or a text is refused that its author expected to work, and somebody has to say whose
defect it is. The steps are in this order because each one has overturned a ruling made without it.

1. **Reduce it** to a few lines that show the construct alone.
2. **Read the clause that defines the construct** and quote the sentence.
3. **Search for the clause that would make the other side right** before saying anyone is wrong. Two
   clauses can each read as the whole answer (see _One module described twice_ below).
4. **Check the reduction writes what the design writes.** A reduction that reaches a name through an
   instance, where the design reaches it through an interface port, rules on another construct.
5. **Rule**: the design is wrong, the front end is wrong, Lyra is wrong, the standard does not
   settle it, or the text is forbidden and run as an extension when asked.

The ruling is argued from the standard's text and from nothing else. What an open-source tool does
with the reduction may be noted beside it, as a reason the text went unnoticed or as a second reader
of the clause, and its source can be read for the clause it relies on. It is never the reason for a
ruling, since a tool that accepts says only that it accepts. Where the text admits two readings,
what the clauses say decides first, then which reading agrees with the definitions they rest on,
then what the committee has said of it. A reading that is easier for Lyra to build is no evidence
for it.

A design that is wrong is its author's to correct, and whoever builds it without being able to edit
it asks for the reading it relies on by name (consequence 6). A front end that is wrong is fixed in
the version Lyra pins and reported upstream. Neither is answered by changing what Lyra accepts.

### When a forbidden text is run as an extension

A forbidden text is not always worth refusing outright. Where all three of these hold, the author is
not reported to, and the text is run when a caller asks for it, as an extension of the standard
whose meaning is Lyra's:

1. **The text is in common use.** Shown from open sources: an open tool that takes it, the front end
   listing it among the texts it relaxes for other tools.
2. **The meaning Lyra gives it is built from the standard's rules for the nearest text it allows,
   and stated in the ruling.** The standard gives a forbidden text no meaning, so tools that take it
   may answer differently, and the ruling says which answer Lyra gives and from which rules. Where
   no allowed text is near enough to lend its rules without an answer nobody wrote down, the text
   has no meaning to run.
3. **No text the standard allows says the same without rewriting the design.** Where an allowed form
   says it, the author is told of that form, as with any forbidden text.

Each is argued in the ruling from the standard's text and open sources, and a ruling that cannot
show all three leaves the text an ordinary forbidden one.

## The rulings

Each text below was met in a real design or in Lyra's own tests and was disputed: some tool takes
it, or some tool refuses it, against what one would expect, or two readings of the clause give it
different meanings.

### Forbidden, and refused by the front end

#### A based literal whose digits start with an underscore

```systemverilog
logic [7:0] a = 8'h_ff;
```

A.8.7: `hex_value ::= hex_digit { _ | hex_digit }`, and the other radices alike. The digits begin
with a digit. 5.7.1 says the same of a number: "The underscore character (`_`) shall be legal
anywhere in a number except as the first character." Write `8'hff`.

#### A macro's quote written outside a macro definition

```systemverilog
`define WORD banana
initial $display(`"`WORD`");
```

22.5.1: "The `` `define `` macro text can also include `` `" ``, `` `\`" ``, and ` `` `." The three
are part of a macro's text, and outside a definition none of them is a token of the language, so the
text is outside the grammar, as the text above is. No allowed text lends it a meaning to run as an
extension, since a text the grammar does not derive has no nearest allowed form. The front end
refuses it, saying a macro operator may only be used within a macro definition. Write a macro that
quotes its argument, and call it:

```systemverilog
`define STRINGIFY(x) `"x`"
initial $display(`STRINGIFY(`WORD));
```

#### A part-select whose bounds run against the declaration

```systemverilog
localparam int RomSize = 1;
logic [63:0] addr;
logic [$clog2(RomSize)-1:0] q;

q = addr[$clog2(RomSize)-1+3:3];   // addr[2:3] when RomSize is 1
```

11.5.1: "The first expression shall address a more significant bit than the second expression."

This is the text that shows why a tolerated reading cannot be borrowed. The standard says nothing of
what `addr[2:3]` selects from `[63:0]`, so a tool that takes it has to invent an answer; one open
simulator reads it as `addr[3:2]`. Write the select so that it is in order for every parameter
value.

#### A parameter set from `$bits` of a name reached through an instance

```systemverilog
module leaf;
  logic [11:0] data;
endmodule

module top;
  leaf u ();
  localparam int W = $bits(u.data);
endmodule
```

6.20.2: a value parameter "can only be set to an expression of literals, value parameters or local
parameters, genvars, enumerated names, or a constant function of these. ... Hierarchical names are
not allowed."

The neighbouring text that is allowed is `$bits` of a member reached through an interface port,
below. The same name through an instance in a declaration's width is not settled by the standard,
also below.

#### A hierarchical name through an unnamed generate block

```systemverilog
if (1) begin
  logic [3:0] held = 4'd6;
end
initial $display("%0d", genblk1.held);
```

27.6: "an unnamed generate block has no name that can be used in a hierarchical name". The name
`genblk1` exists for external interfaces to refer to the block. Name the block.

#### An expression of another type assigned to an enumerated variable with no cast

```systemverilog
typedef enum logic [3:0] { kTrue = 4'h6, kFalse = 4'h9 } mubi_t;

module leaf(input mubi_t en);
endmodule

module top;
  logic j;
  leaf u (.en(j));
endmodule
```

6.19.3: "assignment of arbitrary expressions to an enumerated variable requires an explicit cast",
and its example marks `C = I` illegal.

This is the forbidden text with the best case for an exception, since a tool that takes it has one
obvious meaning to give it. It is an error all the same, because an allowed text says the same with
nothing rewritten: `mubi_t'(j)`. A design that cannot be edited is built with
`--relax-enum-conversions`, which reads every such assignment as that cast.

#### A member of a union, or a part of one, passed by reference

```systemverilog
typedef struct { int x; int y; } s_t;
typedef union { int a; s_t s; } u_t;
u_t v;
task automatic set(ref int r); r = 3; endtask
initial begin
  set(v.a);    // a member of a union
  set(v.s.x);  // a member of a structure that is a union's member
end
```

13.5.2: "Only the following shall be legal to pass by reference: A variable, A class property, A
member of an unpacked structure, or An element of an unpacked array." A member of an unpacked union,
tagged or not, is not on the list. Forbidden. A structure's member or an array's element lying in a
union's member is on the list by its last select, and the clause does not say which governs; 7.3
makes a union "a single piece of storage that can be accessed using one of the named member data
types", with "no required representation" for an unpacked one, so what lies in a member has no
storage of its own while another member may be what the union holds. Not settled, and the front end
Lyra pins takes the stricter reading.

The front end refuses both wherever a reference is bound -- an argument, a formal's default, a `ref`
port's connection -- and where the scope randomize function is handed a variable (18.12), which it
writes where it lies. No allowed text lends either a meaning: a reference names storage of one type
for as long as it is held, and a union's storage is read as another type whenever another member
writes it (7.3.2), or ends and holds another member when a tagged union is assigned (11.9). Pass the
whole union, or pass the member to an `inout` formal, which copies it in and out (13.5) and runs.

#### A string or a class handle as a member of an untagged union

```systemverilog
typedef union { int count; string name; } u_t;
```

7.3.2: "Dynamic types and chandle types shall not be used in untagged unions, but may be used in
tagged unions." 6.16 says "Variables of type string are dynamic", and the glossary counts class
handles among the dynamic data types. Forbidden: an untagged union is one storage each member reads
as its own type (7.3), and a string's or a handle's value is no bits another member could read. The
front end refuses it where it checks a union's members, beside the chandle and the dynamically sized
array it refuses there. An `event` is named by neither sentence. 6.17 makes one a handle to a
synchronization object, whose value is no bits either, so it is not settled and refused with them.
Declare the union `tagged`, or hold the member beside the union.

#### `$timeformat` given some of its arguments

```systemverilog
initial $timeformat(-9, 2);   // no suffix and no width
```

Syntax 20-5 puts all four arguments in one optional group, so a call has the four or none.
Forbidden. 20.4.3 gives defaults in Table 20-3 for a design that calls the task with none, and says
nothing of an argument left out beside others, so no allowed text says whether the suffix here is
the default one or the one an earlier call set. Give all four.

#### `$inferred_clock` where no clocking event is in force

```systemverilog
property p(event c = $inferred_clock); @(c) a; endproperty
assert property (p);   // in a scope with no default clocking
```

16.14.7: "If there is no current resolved event expression when $inferred_clock is encountered then
an error shall be issued." Forbidden, and no clock could be put in its place. Declare a default
clocking, or pass the clock.

#### A write in an expression of a concurrent assertion

```systemverilog
int q[$];
assert property (@(posedge clk) q.pop_front() > 0);
```

16.6: "evaluation of an expression shall not have any side effects (e.g., the increment and
decrement operators are not allowed)", for the expressions that appear in concurrent assertions. A
method that removes an element from its queue is one, as an increment is. The front end refuses an
increment there, and a call with an output, inout or `ref` argument, which the same list of 16.6
forbids; the front end Lyra pins counts the queue a pop is called on as such an argument, so the pop
is refused by the same check. Read the element and remove it in a procedure instead.

#### A method of an implemented interface class named through its scope

```systemverilog
interface class I;
  pure virtual function int m();
endclass
class C implements I;
  virtual function int m(); return I::m(); endfunction
endclass
```

8.23 gives the class scope resolution operator "access to public or protected class members of a
superclass from within the derived classes", and 8.26.2 says "When an interface class is
implemented, nothing is inherited". An implemented interface class is not a superclass, so `I::m()`
names an instance member of a class the body does not derive from, which no clause grants and the
front end already refuses for any other such class. Lyra refuses it in the front end it pins. Call
`m()` to reach the implementation.

#### A whole array, or another value that is not a number, named by `solve ... before`

```systemverilog
class Delays;
  rand int min_delay;
  rand int mid_delay[2];
  constraint c { solve min_delay before mid_delay; }
endclass
```

18.5.9 restricts the variables an ordering names: "The variables shall be integral or real values",
and "array.size (with optional following parentheses) is allowed as a variable". An unpacked array,
a queue, an unpacked structure and a class handle are none of these, while the grammar's `select`
admits an element, so `mid_delay[0], mid_delay[1]` names what the text means. Forbidden. The front
end Lyra pins refuses it beside its rules that the variable be `rand` and not `randc`.

It is not run as an extension, except for a whole dynamic array or queue of integral or real values
(see _A whole dynamic array or queue named by `solve ... before`_ below). A tool that takes it has
one obvious answer for a fixed array or a structure, every element or member in turn, but an allowed
text says the same, so the author is told of that. A handle names an object rather than a value, and
an array of arrays, structures or handles would name elements an ordering may not, so neither has an
allowed text near enough to lend it an order. An associative array named this way has not been shown
in common use. `-Wno-error=solve-before-type` and `--compat all` make a warning, and a tolerant
reading lends such an item nothing to order, so Lyra then refuses it where it reads the constraint.
Name the elements or the members.

#### A `ref` argument named in a `join_any` or `join_none` branch

```systemverilog
task automatic t(ref int r);
  fork begin #1; r = 5; end join_none
endtask
task automatic caller(); int x; t(x); endtask
```

9.3.2: "Within a fork-join_any or fork-join_none block, it shall be illegal to refer to formal
arguments passed by reference other than in the initialization value expressions of variables
declared in a block_item_declaration of the fork, unless the argument is declared ref static."
Forbidden. 13.5.2 gives the reason, that "a variable passed by reference may be an automatic
variable", and 6.21 extends the scope enclosing a fork to the life of its branches, which keeps the
task's own variables and not its caller's.

It is not run as an extension, though the front end lists it among the texts it relaxes for other
tools. While the call runs, the argument names the actual. A branch its fork does not wait for can
run after the call has returned, when the actual may be an automatic of a caller that has returned
too, and no allowed text lends such a branch storage that has ended. Keeping the actual for the
branch would need the caller to know, where it binds the argument, that the callee lets a branch
keep it, and no declaration states that, so every argument passed by reference would pay for the
forbidden text. `-Wno-error=ref-arg-in-fork-join` and `--compat all` make a warning, and Lyra then
refuses the name where it reads it in such a branch, a fork nested in one included. Copy the
argument into a variable the fork declares, or declare it `ref static` where only static storage is
passed to it.

#### A nonblocking assignment reached by a constant function call

```systemverilog
function int f(int a);
  int l;
  l = 0;
  l <= a;
  return l;
endfunction
localparam int P = f(7);
```

13.4.3 holds a constant function to "The function shall not contain a statement that directly
schedules an event to execute after the function has returned." A nonblocking assignment is one: it
schedules the update of its target as a nonblocking assign update event (10.4.2), which runs after
the call has returned. Forbidden, and of what the function contains, so it holds of a call that
never reaches the statement too. The front end Lyra pins refuses a constant function call that
reaches it. It does not yet refuse one that does not, whose value is then what the statements that
ran make it. Write a blocking assignment.

#### A `with` range on a dynamically sized array in a nonblocking stream target

```systemverilog
int q[$];
initial {>> {q with [0 +: 2]}} <= 64'h1_2;
```

10.4.2: "It shall be illegal to make nonblocking assignments to automatic variables or to elements
of dynamically sized array variables." 11.4.14.4: "only the specified items are unpacked into the
designated array locations", so the assignment writes elements of `q`. Forbidden, and the front end
Lyra pins refuses it as it refuses `q[0] <= 1`. Write a blocking assignment.

#### A covergroup's options written whole where they hold an option only its definition may set

```systemverilog
covergroup cg;
  a: coverpoint x;
endgroup
cg g1 = new, g2 = new;
var type(cg::type_option) saved;
var type(cg::a::type_option) saved_a;
initial begin
  g1.option = g2.option;          // holds auto_bin_max, per_instance
  g1.a.option = g2.a.option;      // holds auto_bin_max, detect_overlap
  cg::type_option = saved;        // holds strobe, real_interval
  cg::a::type_option = saved_a;   // holds real_interval
end
```

19.7: "The per_instance and get_inst_coverage options can only be set in the covergroup definition.
The auto_bin_max, detect_overlap, and cross_retain_auto_bins options can only be set in the
covergroup or coverpoint definition." 19.7.1: "The strobe and real_interval type options can only be
set in the covergroup definition." A write of the whole structure sets every member it holds, those
included. Forbidden, and the front end Lyra pins refuses it naming the first such member. Write the
other members one at a time. A cross's `type_option` holds none of them (19.10) and is written
whole.

#### A method that changes its object, called on what is not a variable

```systemverilog
typedef int queue_t[$];
queue_t q;
wire [7:0] w [4];
localparam int P [3] = '{1, 2, 3};
initial begin
  queue_t'(q).sort();        // a cast
  w.reverse();               // a net array
  P.reverse();               // a parameter
end
```

The grammar takes any primary before the dot (A.8.2, and Syntax 7-5 writes `expression .`), which is
what makes `gq().size()` legal; what a method that changes its object may be called on is said by
each method. 6.16.2 says "The putc method assignment `str.putc(j, x)` is semantically equivalent to
`str[j] = x`", and 10.4 requires the left-hand side of a procedural assignment to be a variable.
6.16.11 to 6.16.15 store their result "into str". 7.10.4 states each queue method by the assignment
to "the queue variable" it matches, and 7.10.5 bounds "any operation that writes to a bounded queue
variable". A method that changes its object writes a variable, and a cast, a conditional, a net, a
parameter and a `const` variable are not one. Forbidden, and the front end Lyra pins refuses each as
it refuses an assignment to it. No allowed text lends a value a meaning, since a change to a value
that nothing holds is a write nothing can read. Assign the value to a variable and call the method
on that.

What a function call returns is a variable. 13.4.1: "a nonvoid function call may be used as an
implicit variable within an expression. This implicit variable shall be of the return type of the
function." 13.4.3 has "all built-in methods" called on one. So `first = pending().pop_front()` is
allowed: it answers the first element of the queue the call returned, and changes that queue, which
nothing else holds. The front end does not yet accept it. A property of the object a returned handle
reaches is a variable too (8.4), so `go().q.push_back(1)` changes the object.

#### A shallow copy of a `process`

```systemverilog
process p, q;
initial begin
  p = process::self();
  q = new p;
end
```

9.7: "Users cannot create objects of type process; attempts to call new shall not create a new
process and shall instead result in an error." A shallow copy is a `new` (8.12) and makes an object,
so it is such an attempt, and the front end Lyra pins refuses it as it refuses `p = new;`. No
reading gives the copy a meaning, since an object of type `process` stands for a process the
simulation runs, and a copy would stand for none. Keep the handle instead: `q = p;`.

#### A scan into a variable no conversion stores into

```systemverilog
typedef struct { int a; } pair;
pair p;
initial void'($sscanf("1", "%d", p));
```

21.3.4.3: the integer conversions "shall not be used with any unpacked aggregate data type". The
other conversions store a real number or text, and no rule converts either into an unpacked
structure, a union, a class handle, a chandle, or an array whose elements are not bytes, so no
format gives the call a meaning. The clause lets the integer conversions read into an enumerated
variable, but text only into "an unpacked array of byte", and an array whose elements are of an
enumerated type is none, however wide its base. Forbidden for the integer conversions and not
settled for the rest. 21.2.1.1, describing what `%u` and `%z` write, adds that "the count of data
items read by a %u or %z for an aggregate type is always either 1 or 0", which counts a read the
scan clause forbids; it states no way of reading one, and the clause that defines reading says
"shall not", so the read stays forbidden.

The front end Lyra pins refuses an output of such a type as an invalid argument, whatever its format
names, as it refuses one of `$value$plusargs`. Scan into a variable of an integral, floating-point
or string type, or into an unpacked array of bytes, and copy from there.

#### An interface instance a defparam or a bind changes inside, as a virtual interface's value

```systemverilog
interface inner #(parameter int W = 1);
  logic [W-1:0] data;
endinterface

interface outer;
  inner n ();
endinterface

module top;
  outer a (), b ();
  virtual outer v;
  defparam b.n.W = 4;
  initial begin
    v = a;
    v = b;
  end
endmodule
```

25.9: "It shall be illegal to assign an interface instance to a virtual interface if there is a
defparam to a parameter of that interface instance or interface hierarchy and that defparam
statement is declared outside the interface." So `v = b` is forbidden, and `v = a` is allowed. A
bind directive that puts an instance inside `b` (23.11) changes its hierarchy the same way, and no
clause says whether that is allowed.

The front end refuses both, and accepts them under `--allow-virtual-iface-with-override` and
`--compat all`. Under that option Lyra refuses the assignment where it is written, wherever the
change makes the instance build differently from the interface its type names: code reaching through
the handle is compiled once for the type, and `b` is not built as the type is. Lyra does not yet
carry this out. Another instance of the interface that no defparam or bind reaches into is assigned
as the standard allows, as `a` is above.

### Forbidden, run as an extension when asked

Refused by default and run when the caller asks for it by name, with the meaning stated here. The
author is not reported to.

#### A `force` on part of a variable, or on a whole unpacked one

```systemverilog
typedef struct packed { logic [8:0] next; logic we; } field_t;
typedef struct packed { logic reset_b; field_t [3:0] ctrl; } hwif_t;
hwif_t hwif;

always_comb hwif = '0;

for (genvar slot = 0; slot < 4; slot++) begin : g
  initial force hwif.ctrl[slot].we = 1'b1;
end

typedef struct { logic we; logic [7:0] next; } entry_t;
entry_t entries [4];
initial force entries[2].we = 1'b1;
initial force entries = '{4{'{we: 1'b1, next: 8'h00}}};
```

10.6.2: the target "can be a reference to a singular variable, a net, a constant bit-select of a
vector net, a constant part-select of a vector net, or a concatenation of these. It shall not be a
bit-select or a part-select of a variable". 7.2.1: a packed structure is "a mechanism for
subdividing a vector into subfields", so a member of `hwif` is bits of one vector variable. A member
of an unpacked structure and an element of an unpacked array are named nowhere in the list, which is
read as complete. A whole unpacked structure, union or array is not singular (6.4), so a variable of
one is not a target either, while a net of one is, since the list names a net with no such limit.
Forbidden.

All three conditions hold. The front end keeps the refusal of every one of these as one warning
raised to an error, in the set it relaxes because "some tools violate the standard", and an open
simulator takes the text, forcing bits of a variable, an element of an unpacked array and a whole
unpacked array alike. No allowed text says the same. Forcing a whole singular variable restates
every part the design drives, forcing each part of an unpacked variable is itself forbidden, and
forcing a net adds one to the design for the testbench's sake.

The meaning Lyra gives it is the standard's rules for forcing a whole variable, applied to each
forced position on its own, where a value's type numbers its positions part by part: an integral
value's bits, a structure's members and an array's elements one after another, and an untagged
union's the bits of its storage, every member a view of them from the first. A procedural assignment
does not change a forced position while the force is in effect, and changes the positions nobody
forced as it would without one. After the release a position keeps the forced value until the next
procedural assignment, unless a continuous assignment or an `assign` drives the variable, which is
then reestablished there and reevaluated. A variable that shows the whole object its one continuous
assignment gives it goes on showing that wherever nothing is forced. This is a choice, not a reading
the standard forces: the open simulator, which keeps the forced value of a whole variable as 10.6.2
says, takes the value `always_comb` last wrote after the release of a part. A force on a whole
unpacked variable holds every position its type numbers, and a queue, a dynamic array or an
associative array is one position held whole, as a string is, which 6.4 calls singular although it
can be indexed like an array. An `assign` or `deassign` on a whole unpacked variable stays an error,
as one on a select does. The front end relaxes a faulty target of `force` and `release` only, and
gives every faulty target of `assign` and `deassign` an error.

`-Wno-error=bad-procedural-force` asks for it, and so do `--compat all` and the root's declaration
of `bad-procedural-force = "warn"` under `[compile.warnings]`.

#### A virtual interface of an interface whose code names something outside it

```systemverilog
interface Ifc;
  function void g(); child_inst.f(); endfunction
endinterface

module M;
  Child child_inst ();
  Ifc ifc_inst ();
endmodule

class Driver;
  virtual Ifc vif;
endclass
```

25.9: "Although an interface may contain hierarchical references to objects outside its body or
ports that reference other interfaces, it shall be illegal to use an interface containing those
references in the declaration of a virtual interface." `child_inst` is found by the upward search of
23.8, outside the body of `Ifc`. Forbidden.

All three conditions hold. An open simulator takes the text where the name reads a variable, and the
committee's own discussion of the clause (SV-EC, 2011) found that most of the references it forbids
cause no problem. The nearest allowed text is a call made on the instance by its hierarchical name,
`m.ifc_inst.g()`, where `child_inst` is found by 23.8's search from where `ifc_inst` stands. No
allowed text says the same: handing `Ifc` what it reaches needs an interface port, which the same
sentence forbids, or a change to every caller.

The meaning Lyra gives it is that one: a call through the virtual interface reaches the instance the
handle holds (25.9), and a name in it is resolved from where that instance stands, as each instance
of a module resolves its own (23.8). Two instances held by one handle in turn may reach different
things, and an instance whose search finds nothing is refused where it stands, as it would be
without the virtual interface. The extension covers a name anywhere in the interface's code -- a
procedure, a task or a function (9.2, 13), a variable's initializer, a continuous assignment, what a
coverpoint of a stated type samples, a clocking event's `iff` qualifier (9.4.2.3) -- since each
instance runs its own. The operand of a clocking event naming outside the interface is not yet
implemented, in a virtual interface or out of one. A name in a declaration's type stays an error,
because it would make the instances of one interface under one set of parameters different types,
which 25.9 says they are not. A coverpoint of no stated type takes the self-determined type of what
it samples (19.5), so a name there is in its type. The other places a type could take one are ruled
on apart from this: a constant expression reaches a parameter only through a package, a class or a
generate block (A.8.4), a type reference names nothing hierarchically (6.23), and `$bits` of a name
reached through an instance is not settled in a declaration's width (below), where
`--allow-hierarchical-const` takes it.

`--allow-virtual-iface-hier-refs` asks for it, and so does `--compat all`.

#### A whole dynamic array or queue named by `solve ... before`

```systemverilog
class Transfer;
  rand bit [1:0] access_type;
  rand bit [7:0] data[];
  constraint c_size { data.size() inside {[1:16]}; }
  constraint c_order { solve access_type before data; }
endclass
```

18.5.9 allows an ordering to name integral or real variables and an array's size, as _A whole array,
or another value that is not a number_ above says, so an unpacked array named whole is forbidden.

All three conditions hold. The front end relaxes the refusal under `--compat all`, and tvip-axi, an
open AXI verification IP, orders a transfer's kind before its data this way eleven times. No allowed
text says the same. An ordering is a constraint block item and never stands inside `foreach`, so no
allowed text names each element of an array whose length the call chooses, and `data.size()` names
the size alone.

The meaning Lyra gives it is that of the nearest allowed text,
`solve access_type before data.size(), data[0], ..., data[n-1]`, where n is the size the call
chooses. The size and each element the array then holds are ordered as 18.5.9 orders the variables
it names, so the ordering means exactly what naming the size and every element would. The extension
covers a dynamic array or a queue whose elements are integral or real, however the name reaches it,
and one reached at a position the call chooses fails the call, as for any variable an ordering
names. An array whose elements are arrays, structures or handles stays refused, since the nearest
text would name what an ordering may not.

`-Wno-error=solve-before-type` asks for it, and so does `--compat all`.

### Forbidden, accepted by the front end

Run as the front end analyzed it, with whatever warning it gives, which is what tells the author.
Every command that reads the design prints that warning, `run` included, before any program starts,
wherever the text is the project's own rather than a release it takes as published
([project_model.md](project_model.md)).

#### A message as the first argument of `$fatal`

```systemverilog
$fatal("Randomize %s failed", name);
```

20.10: `$fatal [ ( finish_number [, list_of_arguments ] ) ]`, with `finish_number ::= 0 | 1 | 2`.
The message belongs in the list of arguments after the finish number. Forbidden.

The front end takes the first argument as the finish number, warns that it "must have value of 0, 1,
or 2" (`-Wfinish-num`), and takes the message from the second argument on. Lyra keeps both
decisions, so the string is not printed, and the simulation still ends with a failure. Write
`$fatal(1, "Randomize %s failed", name)`.

#### Case equality on a real operand

```systemverilog
real a, b;
if (a === b) ...
```

Table 11-1 gives `===` and `!==` the operands "Any except real and shortreal". Forbidden.

The front end accepts it with no diagnostic and evaluates it as `==`, and Lyra keeps that reading,
so `+0.0 === -0.0` is 1 and a NaN equals nothing. The choice changes what the program computes,
since a bit-by-bit match (12.5) would answer both the other way. A `case` on a real, which 12.5
allows, compares the same way: its rule that "each bit matches exactly with respect to the values 0,
1, x, and z" is over the values of integral bits, and 11.4.5 has a comparison with a real operand
"interpreted as a comparison between real values". So -0.0 takes the item 0.0. Write `==`.

#### A `-` before the width of an integer or string conversion

```systemverilog
$display("[%-6d][%-4s][%-6h]", 5, "a", 8'h1);
```

21.2.1.1 gives the real conversions of Table 21-2 "the full formatting capabilities available in the
C language", and with them C's `-`, and it says "It shall be an error if an undefined format
specifier appears in a string literal argument". 21.2.1.2 gives every other conversion only "a
non-negative decimal integer constant" as its field width, which no `-` can begin. Forbidden.

The front end accepts it with no diagnostic on every conversion that takes a width, and its own
tests left-justify a decimal field. What it means there the standard does not say, and the choice
changes the text the program writes, so Lyra rules on it: a field's spaces go on the right, and the
leading zeros of a hexadecimal, octal or binary field stay on its left. Spaces are padding, while
each digit of those radices stands for bits of the value, which is why 21.2.1.2 says "In other
radices, leading zeros are always displayed". 21.2.1.3 says "Decimal numerals always appear
right-justified in a fixed-width field", which states where a decimal field puts its numeral when no
`-` is written; a `-` asks otherwise, and moving spaces loses nothing of the value, so Lyra follows
the front end there. The example writes `[5     ][a   ][000001]`. A string the front end formats
while it elaborates the design reads the same, so the two never disagree.

#### A concatenation as the seed of `$random`

```systemverilog
logic [15:0] a, b;
r = $random({a, b});
```

20.14.1: "The seed argument shall be an integral variable." A concatenation of variables is not one.
Forbidden.

The front end accepts it with no diagnostic. The nearest text the standard allows is the same
concatenation as the seed of a distribution function: 20.14.2 makes that seed an `inout` argument
and says only that it "should be an integral variable". So the draw reads the variables as one value
and writes the advanced seed back across them, and gives the numbers it gives from one variable
holding that value. Write the seed as one variable.

#### An input port of a 2-state or non-integral type with no port kind

```systemverilog
module leaf(input int count, input real level, input string name);
endmodule
```

23.2.2.3: "If the port kind is omitted: For input and inout ports, the port shall default to a net
of default net type." 6.7.1: "A valid data type for a net shall be one of the following: a) A
4-state integral type ... b) A fixed-size unpacked array or unpacked structure or union, where each
element has a valid data type for a net." `int` is 2-state and `real` and `string` are not integral,
so each port above is a net of a type no net may have. Forbidden. The clause's own examples write
the variable port `input var integer x`.

The text is in common use, and the front end accepts it with no diagnostic, as 23.2.2.3 has it: each
such port is a net of the default net type and of the type written, the check of 6.7.1 left out.
What that net does the standard does not say, and the choice changes what the program computes, so
Lyra rules on it from the nearest texts it allows. The net types' truth tables are over bits (6.6.1,
6.6.3), so a net of a 2-state integral type folds its drivers as a wire does and takes an x or z the
fold makes as 0 (6.11.2): nothing driving it reads 0, and two drivers disagreeing on a bit give 0
there. A structure, union or array folds the same way bit by bit where every bit it has is a bit of
an integral value, a 2-state part taking an x or z as 0. A real, a string, a class handle, or an
aggregate holding one of those has no bits a table reads and so no fold, which makes it what a net
of a user-defined nettype with no resolution function is (6.6.7): its one driver decides it, nothing
driving it leaves its type's default, the net type it was declared with contributes nothing, as a
nettype has no contribution of its own, and a second driver is the design's error, reported where
that driver is written. Where one connection is all that drives such a port, every reading gives the
value it is connected to. Write `input var int count`, which every reading takes as that variable.

#### A static variable initialized in a procedural block with no `static`

```systemverilog
always @(posedge clk) begin
  int count = 0;
  count++;
end
```

6.21: "an explicit static keyword shall be required when an initialization value is specified as
part of a static variable's declaration to indicate the user's intent of executing that
initialization only once at the beginning of simulation." Forbidden. The clause's `top_illegal`
example marks it "should not compile", and examples are informative (1.10).

The text is in common use, and its meaning is not in question. The standard itself says what such a
variable is, static, its initializer applied once before any process starts (6.21, 6.8). The rule
exists so that an author who meant a fresh value on each entry, as `automatic` gives, is not
silently given the other. The front end warns of every such declaration (`-Wexplicit-static`), and
keeps it a warning on purpose. Its author answered that most tools take the text and much code
assumes it legal, and that a user who wants the refusal asks for `-Werror=explicit-static` (slang
#1110). Lyra takes the variable as static. Write `static` or `automatic`.

#### `this` in a class property's initializer

```systemverilog
class C;
  int a = 1;
  int b = this.a;
endclass
```

8.11: "The this keyword shall only be used as type(this) (see 6.23) or within non-static class
methods, constraints, inlined constraint methods, or covergroups embedded within classes (see 19.4);
otherwise, an error shall be issued." 8.7 has the constructor initialize the properties, but an
initializer is written in no method, and `this` "refers to the object that was used to invoke the
subroutine that this is used within". Forbidden.

The front end accepts it with no diagnostic and reads `this.a` as the property `a` of the object
being constructed, which is what the unqualified name means there, and Lyra keeps that reading. 8.7
initializes the base class first, then each property, and leaves a property's value before its
initialization undefined; Lyra initializes a class's own properties in declaration order, each
starting at its type's value. So a property declared earlier is read with its initializer applied,
one declared later with its type's start value, and a base's property with the base's construction
complete. Write `a`, which 8.7's own example does (`int d2 = c2;`).

#### A formal's default naming an earlier formal

```systemverilog
int a = 100;
function automatic int f(int a, int b = a + 1);
  return b;
endfunction
initial $display("%0d", f(4));   // 5, or 101?
```

13.5.3 evaluates a default "in the scope containing the subroutine declaration each time a call
using the default is made", and that scope holds no formal. So the default above names the outer
`a`, and the call gives 101. Where the scope around the subroutine declares no `a`, the text is
forbidden.

The front end finds the formal first and accepts both texts with no diagnostic, so the call gives 5.
Its author keeps that reading on purpose (slang #2147). The text is in common use: the UVM class
library's `uvm_report_object` gives a `verbosity` formal a default that tests its `severity` formal,
and no outer `severity` exists. Taking the formal only where no outer name exists would let a
declaration added outside the subroutine change what its calls compute without a word. So Lyra keeps
one rule for both texts, and a default reads the value the call hands the earlier formal. Give the
formal a name the outer scope does not use where the outer variable is meant.

#### A net in a stream target

```systemverilog
wire [7:0] w[4], a, b;
assign {>> {a, b}} = 16'h12_34;
assign {>> {w with [1 +: 2]}} = 16'hab_cd;
```

11.4.14: "When used in the left-hand side, the streaming operators perform the reverse operation,
i.e., unpack a stream of bits into one or more variables." A.8.5 places `streaming_concatenation` in
`variable_lvalue` alone, and `net_lvalue` has no form of it. Forbidden.

The nearest text the standard allows is a concatenation of nets, `assign {a, b} = 16'h12_34`, whose
every part is selected by constant expressions, as `net_lvalue` requires (A.8.5). So each operand is
driven as that concatenation drives its part: an operand whole, and an array's `with` range as the
elements it names, each a constant select. A range whose bounds the running program computes has no
allowed text to lend it a meaning, and the front end Lyra pins refuses it as it refuses
`assign w[i] = v`. Lyra carries out whole operands, and a range of constant bounds is not yet
carried out. Write the concatenation, `assign {w[1], w[2]} = 16'hab_cd`.

#### A drive strength on an assignment to a vector, a supply net or a variable

```systemverilog
wire [3:0] bus;
supply1 rail;
logic flag;
assign (weak0, weak1) bus = 4'b0101;
assign (supply0, highz1) rail = 1'b0;
assign (weak0, weak1) flag = 1'b1;
```

10.3.4: "The driving strength of a continuous assignment can be specified by the user. This applies
only to assignments to scalar nets, except for nets of types supply0 and supply1." A.6.1 gives
`drive_strength` to `list_of_net_assignments` alone, so on a variable it is outside the grammar too.
Forbidden. 6.9.2 says strength specifications "may not be permitted" on a net declared `vectored`,
which reads as though another vector net might take one, and it is 10.3.4 that rules on this text.

The front end accepts each with no diagnostic. What it means the standard does not say, and the
choice changes what the program computes, so Lyra rules on it from the two nearest texts it allows.
Without the strength, the text is an assignment to a vector, which keeps every meaning 10.3 gives
one, the delay of 10.3.3 included, chosen once by the value it gives. With the strength on a scalar
net, 10.3.4 says "Whenever the continuous assignment drives the net, the strength of the value shall
be simulated as specified". So the assignment is carried out as written, and each bit it gives, of a
vector, of a part of one or of a concatenation, is given at the strength written as a scalar net's
would be, and resolves on its own (6.6.7). On a supply net that value meets the net's own supply
strength (6.6.6, 28.12), so `rail` above is x. Reading the restriction as "the strength has no
effect there" would drop what the text wrote and drive `bus` at strong and `rail` at 1, the meaning
of a text that wrote no strength; Lyra keeps what each part of the text asks for instead. Of a
continuous assignment that could drive a strength to a variable, 6.5 says "automatic type conversion
shall be applied to the assignment, and the strength is lost", so `flag` is 1. Write the assignment
with no strength, or, for a strength on each bit, an array of buffers,
`buf (weak0, weak1) b[3:0] (bus, 4'b0101)` (28.3.6). The two agree while no delay is written, since
each buffer of the array chooses its own delay by the bit it gives.

#### A constraint's operand that is neither integral nor real, where the standard does not allow one

```systemverilog
localparam int A[2] = '{1, 2};
localparam int B[2] = '{3, 4};
typedef bit [3:0] row_t[2];
class Item;
endclass
class C;
  rand bit pick, same;
  rand int n;
  rand bit [3:0] x, a, b;
  rand row_t row;
  rand bit [7:0] total;
  Item h;
  constraint set_member { n inside {pick ? A : B}; }
  constraint compared { same == (row == row_t'{1, 2}); }
  constraint handed { total == sum(row); }
  constraint condition { x == (h ? a : b); }
  constraint guard { if (h) x == 1; }
  constraint held { h; }
  function bit [7:0] sum(row_t v);
    return v[0] + v[1];
  endfunction
endclass
```

18.3: "A constraint may be any expression containing operands of integral or real types only.
Subexpressions of a constraint may include operands that are neither integral nor real if the
subexpression contains no random variables and the result of the subexpression has an integral or
real type." `pick ? A : B` is an unpacked array and reads the random variable `pick`; the random
array `row` is an operand of a comparison and an argument of a call; and `h ? a : b` has the handle
`h` for an operand and reads the random variables `a` and `b`. Of a guard, 18.5.5 and 18.5.6 each
say "The expression can be any integral or real expression", and `h` is neither; nor is `h` held as
a constraint of its own. 8.4 lists the operators valid on an object handle, and taking its truth is
not one, though 6.14 allows it of a chandle; the conditional operator it lists chooses between
handles, and 11.4.11 says nothing of a handle as its condition. Forbidden, but for the call, where
18.5.11 lets a constraint call a function and restricts no argument's type, so whether 18.3 reaches
`row` there is not settled; the call means the same under either reading.

The front end accepts each with no diagnostic. For an array it asks whether an operand's type is one
a random variable may have, and an unpacked array may be one (18.4); a handle it takes as a
condition in a constraint as it does in a procedure. The standard gives the arrays a meaning:
11.4.11 and 11.4.13 define the set's value, the conditional returning one array and the set holding
each element of it; 7.4.6 allows the comparison of two unpacked arrays; and 18.5.11 defines a call
whose argument reads random variables. A handle read as a condition takes the meaning of the nearest
text allowed, `h != null` (8.4), as Lyra reads `if (h)` in a procedure. A subexpression whose type
is not integral or real, and the truth of a condition of such a type, are no part of what the solver
solves (18.3), so each is a value the program computes, as a function's answer is, and the random
variables it reads are chosen before the others of the constraint reading it (18.5.11). Lyra carries
them out that way. `pick` is chosen before `n`, so a call fails where the `pick` chosen leaves `n`
no value; the text `if (pick) n inside {A}; else n inside {B};` (18.5.6) solves `pick` and `n`
together, so write the `if`. `row` is chosen before `same` and `total` are, which then follow it.
The truth of `h` is a state variable to the solver, which solves `a`, `b` and `x` together around
it.

#### A `foreach` over an array an index selects

```systemverilog
class Rows;
  rand int k;
  int rows[int][];
  constraint c { foreach (rows[k][j]) rows[k][j] != 7; }
endclass
```

12.7.3 and 18.5.7.1: "Its argument is an identifier that designates any type of packed or unpacked
array followed by a comma-separated list of loop variables". The grammar's identifier may carry a
constant index on the names before its last one and none on the last (Syntax 23-7), so
`foreach (rows[7][j])` is outside it, and an index that is not constant is outside it anywhere on
the way. Forbidden.

The front end accepts it with no diagnostic, reading the last brackets as the loop variables and
every one before them as a select. What that selects is itself an array, since "A multidimensional
array is an array of arrays" (7.4.4), so the meaning is the allowed text's: the loop iterates that
array as `foreach` iterates one a name designates, and a procedure and a constraint read it alike.
In a constraint an index a random variable decides selects the array at the position the answer
takes, as the same select in an expression does (18.5.7.1, and _A member through a null handle at a
position the call chooses_ below), and an element the array does not hold is what a read of it gives
(7.4.5, 7.8.6, 7.9.11). Where the outer index is a loop's own, write the loop over both dimensions,
`foreach (rows[i, j])`.

#### A dynamic array or a queue as the actual of an unsized `output` of an import

```systemverilog
import "DPI-C" function void numbered(output int a[]);
int grown[] = new[3];
initial numbered(grown);
```

7.7: "A dynamic array or queue shall not be passed as an actual argument if the DPI formal argument
has unsized dimensions and an output direction mode." Forbidden.

The front end accepts it with no diagnostic. The nearest allowed text is the same call with an
`inout` formal. Annex H.12 has the room the foreign side writes into decided by the actual's size
for an `inout` and an `output` formal alike, so it gives the text its meaning too. Lyra carries it
out: the foreign side sees the size the actual has as the call begins, and what it writes is the
actual's value after the call, at that size. Write the formal `inout`, or pass a fixed-size array.

#### A vector at a gate's output terminal

```systemverilog
wire [3:0] vec, pulled;
and g (vec, a, b);    // 4'b000x, 4'b0000 or 4'b0001
pullup (pulled);      // 4'b1111
```

4.9.6: "Primitive output and inout terminals shall be connected directly to 1-bit nets or 1-bit
structural net expressions (see 23.3.3), with no intervening process that could alter the strength."
Forbidden, and so is a concatenation of two nets there.

The front end accepts it with no diagnostic. The nearest text allowed is an output port of one bit
connected to the vector, which 23.3.3 makes "a continuous assignment of source to sink" under the
rules of assignment compatibility. So the vector takes the gate's bit extended as any assignment of
one bit to it is (10.7), and every bit above the least significant is driven with 0, never left
without a driver. A pull source computes no bit to convert: 28.10 has it "place a logic value 1 on
the nets connected in its terminal list", so it places 1 on every bit, as a pull places its value on
each bit of an input left unconnected (22.9). Write a gate for each bit, `and g[3:0] (vec, a, b)`
(28.3.6), or connect a net of one bit.

### Forbidden or not settled, accepted by the front end, and refused by Lyra

#### A cross bin selecting the bins of a coverpoint the cross does not cross

```systemverilog
covergroup cg;
  pa: coverpoint a;
  pb: coverpoint b;
  pc: coverpoint c;
  ab: cross pa, pb {
    bins s = binsof(pc);
  }
endgroup
```

19.6.1: "A cross coverage bin associates a name and a count with a set of cross products", and "The
binsof construct yields the bins of its expression, which can be either a coverage point ... or a
coverage point bin." A cross product is a tuple of one bin of each coverpoint the cross crosses, so
`binsof(pc)` names bins that are no component of any tuple of `ab`. No clause says which tuples they
select, all or none, and no allowed text lends one a meaning. Not settled.

The front end accepts it with no diagnostic. Lyra refuses it where the cross bin is declared: cross
`pc` as well, or select by a coverpoint the cross crosses.

#### An alias between a net of an unpacked aggregate type and a net of another type

```systemverilog
typedef struct { logic [3:0] a; logic [7:0] b; } parts_t;
wire parts_t s;
wire logic [11:0] v;
alias s = v;
```

10.11: "The bit overlay rules are the same as for a packed union with the same member types: each
member shall be the same size". 7.3.1 admits only packed types as a packed union's members, so no
packed union has a member of an unpacked structure's type, and the rule gives the structure's bits
no order against the vector's. 6.24.3 orders the bits a bit-stream cast reads, which is a cast and
not an overlay. Not settled. Two nets of equivalent unpacked aggregate types (6.22.2) overlay part
by part, which every order of their bits gives alike, so that alias is settled.

The front end accepts it with no diagnostic, and checks an alias's widths only where every member is
a vector. Lyra refuses it where it reads the front end's representation, before anything is lowered.
Alias nets of one type. A member of a net is a `net_lvalue` as well (Syntax 10-6, A.8.4), so
`alias s.b = v[7:0]` is allowed; the front end does not yet accept it.

#### An input holding a value that is not all bits, left unconnected under a pull

```systemverilog
`unconnected_drive pull1
module leaf (input var real r);
endmodule
`nounconnected_drive

module top;
  leaf l ();
endmodule
```

22.9: "All unconnected input ports of a module, program or interface appearing between the
directives `` `unconnected_drive `` and `` `nounconnected_drive `` are pulled up or pulled down
instead of the normal default." 28.10: "A pullup source shall place a logic value 1 on the nets
connected in its terminal list." A pull places a logic value on bits. A `real`, a string, a handle,
an event, a container that grows, the tag of an unpacked tagged union, or an aggregate holding one
has positions that are no bit, and the normal default that would give them a value, "the default
initial value corresponding to the data type" (23.3.3.2), is the one 22.9 says is not used. No other
clause supplies one. Not settled. An input whose every position is a bit, of an integral value or of
a fixed-size unpacked array, structure or untagged union made of them, is settled: the pull places
its value on each bit.

The front end accepts it with no diagnostic. Lyra refuses it where it reads the front end's
representation: at the instance that leaves the input unconnected, and for a top, which nothing
instantiates, where the tops are chosen, whatever else Lyra does with a port of that type. Connect
the input, or define the design element after `` `nounconnected_drive ``.

#### A value a scan or `$value$plusargs` reads, stored into a variable it does not convert to

```systemverilog
string name;
real rate;
initial begin
  void'($value$plusargs("RATE=%f", name));
  void'($value$plusargs("NAME=%s", rate));
  void'($value$plusargs("NAME=%q", rate));
  void'($sscanf("12", "%d", name));
  void'($sscanf("ABCD", "%u", rate));
end
```

21.6: the remainder of the matching plusarg "is converted to the type specified in the user_string,
and the resulting value is stored in the variable provided". 21.3.4.3: the scan tasks "read
characters, interpret them according to a format, and store the results". Each conversion reads a
number (`%d`, `%o`, `%h`, `%x`, `%b`, and `%c`, `%v`, `%u`, `%z` in a scan), a real number (`%e`,
`%f`, `%g`, and `%t` in a scan) or text (`%s`, and `%m` in a scan). 21.6 names no type of variable,
which the front end takes to be any integral, string, floating-point or byte-array one; 21.3.4.3
lets the integer conversions read "into any of the integral data types", and `%s` into "a variable
of integral, unpacked array of byte, or string data types", and names the type of no other.

Storing is the language's conversion from the value's kind to the variable's type, and for most
pairs one exists: a number or a real into an integral variable or a real one (6.12.1), text into an
integral variable, right-justified, as 21.6's own example stores `%s` into a `logic [8*32:1]`, and
into an unpacked array of bytes of any kind, left-justified (5.9), a dynamic array or a queue taking
as many elements as the text has characters (7.6). Where no string remains, 21.6 stores "either a
zero or an empty string value", which every variable has, whatever the format. For the rest no rule
supplies a conversion: a real converts to no string and text to no real, and the language casts an
integral value to a string only at a width (6.16), which a number read from text does not have, so
its characters would be whatever width a tool chose. `%c` is the exception, since what it returns is
a character's "8-bit ASCII value", which a string takes as that character. `%u` and `%z` "transfer
sufficient data from the input to fill the target variable", which only a variable with a width says
how much is, so they read into an integral variable alone, with no field width and no suppressed
assignment, which would say nothing of how much to read either.

Lyra takes the stricter reading, one table for both tasks. Which conversion a call makes is the
format's, which the program may compute, so such a pair is refused where the run meets it -- when a
plusarg matches, and when a scan reaches the conversion -- as an error where the call is written. A
user string naming no conversion, or one 21.6 does not list ("the following are the only valid
format strings"), is forbidden, and is refused the same way. Store into a variable of a type the
format converts to, and convert from there.

#### A computed integer conversion of an unpacked structure

```systemverilog
typedef struct { bit [31:0] low, high; } two_units;
two_units t;
string format = "%d";
initial $display($sformatf(format, t));
```

21.2.1.1 says the integer format specifications, `%u` and `%z` among them, "shall not be used with
any unpacked aggregate type", and a few lines on defines `%u` and `%z` "for unpacked struct data",
member by member, and "for unpacked union data"; 21.2.1.6 prints any aggregate under `%p`. The two
sentences of 21.2.1.1 disagree for `%u` and `%z`. Lyra takes the definition, the more particular of
the two, for `%u` and `%z`, and the prohibition for `%h`, `%x`, `%d`, `%o`, `%b` and `%c`, as the
front end does: it refuses those six of an unpacked structure in a format string written in the
source, and accepts `%u` and `%z`. One the program computes meets its directive only as the call
runs, where nothing checked it.

Lyra ends the run with an error where the call is written, as it does for any unpacked aggregate a
computed directive asks another reading of. Print a structure under `%p`, `%u` or `%z`, or print its
members.

#### A sampled value of a `ref static` argument

```systemverilog
function automatic logic [3:0] past_of(ref static logic [3:0] v);
  return $past(v);   // the history of the variable a call passes, or v as it is now?
endfunction
```

13.5.2 says "a ref argument shall not be used in any context forbidden for automatic variables,
unless it is ref static. A ref static argument shall only be passed variables, properties, members
or elements with static lifetime, or another ref static argument." 16.5.1 says the sampled value of
a static variable is its value in the Preponed region, and that "When a past or a future value of an
automatic variable is referenced by a sampled value function, the current value of the automatic
variable is taken instead". The formal is declared in an automatic subroutine and names a static
variable, and neither clause says which of the two decides. Read as the variable, `$past(v)` is the
history of whichever variable a call passes, kept from before any call is made. Read as an
automatic, it is `v` as it is now. 13.5.2 lifts the bans on automatic variables, and 16.5.1 states
no ban but a value, so neither clause reaches the other. 13.5.2 also has the caller and the
subroutine "share the same representation of the argument", which says where `v` lies and not which
of 16.5.1's variables it counts as. Not settled.

The front end accepts it with no diagnostic. Lyra refuses it where it reads the front end's
representation, for every sampled value function. Read the sampled value of the variable where the
call passes it.

#### `$rose` or `$fell` of a value that is not integral

```systemverilog
real level;
always @(posedge clk) if ($rose(level, @(posedge clk))) n++;   // which bit rose?
```

16.9.3: "$rose returns true (1'b1) if the LSB of the expression changed to 1." A real, a string and
an unpacked array have no least significant bit, and the clause does not say that its expression is
integral. Not settled. 9.4.2 words an edge event the same way, "only on the LSB of the expression",
and the front end refuses `@(posedge level)`.

The front end accepts the call with no diagnostic. Lyra refuses it where it reads the front end's
representation. Compare the value with the one of an earlier tick, or use `$changed`.

#### A `$dumpports` naming no module, called from a package or the compilation-unit scope

```systemverilog
package p;
  function void start(); $dumpports(, "ports.evcd"); endfunction   // the ports of which module?
endpackage
```

21.7.3.1: "If no scope_list value is provided, the scope shall be the module from which $dumpports
is called." A package is in no module, and neither is a class it declares or a subroutine of the
compilation-unit scope. The clause does not say that the module calling such a subroutine stands in
for one, and several modules may call it, as may a static initializer, which is no module's code.
Not settled.

Three calls near it are answered. A method of a class a module declares is that module's code, so
its call dumps the instance the class belongs to, whoever calls the method. A match item of a named
sequence is called from the module whose assertion names the sequence, wherever the sequence is
declared, since an instance of one behaves as "the flattened sequence that is obtained from the body
of the declaration" (16.8). An interface or a program is no module, and the clause says "Only
modules are allowed" of the names a call lists, but not of a call in one that names none. Each is
instantiated as a module is and has ports, so such a call dumps the instance calling, under the one
scope type the file has, `module` (Syntax 21-27).

The front end accepts it with no diagnostic. Lyra refuses it where it reads the front end's
representation. Call the task in the module whose ports it dumps.

### Not settled by the standard, so refused

#### A comma after the last argument of an imported function

```systemverilog
import "DPI-C" function void mem_access(
  input  bit        req_rw,
  output bit [63:0] rsp_data,
);
```

A.2.7: `tf_port_list ::= tf_port_item { , tf_port_item }`, so an argument follows a comma. Every
part of an argument is optional there, and its footnote 28 lets a prototype omit the name, so the
grammar derives an argument with nothing written in it, which 13.4 would give the direction and type
of the one before. 35.5.4 has the import specify the "types and directions of formal arguments" and
says "Formal argument names are optional", which leaves only the name out. Read one way, the text
declares a function of two arguments with a stray comma; read the other, a function of three. The
foreign function has one number of parameters, and nothing at the call shows which was meant. The
front end takes the stricter reading. Remove the comma, or write the third argument's type.

#### One module described twice

```systemverilog
module leaf;
  initial $display("the first definition");
endmodule

module leaf;
  initial $display("the last definition");
endmodule
```

Two clauses, and each reads as the whole answer. 3.13 a): "Once a name is used to define a module
... within one compilation unit, the name shall not be used again (in any compilation unit) to
declare another". 33.3.1.1: "If multiple cells with the same name map to the same library, then the
last cell encountered shall be written to the library", and "In the case where multiple modules with
the same name are mapped to the same library in a single invocation of the compiler, then a warning
shall be issued."

33.3.1.1 gives its reason as separate compilation, where a cell met again "is intended to be a
recompiling of the cell"; 3.13 is the general rule. The warning is for two descriptions in one
invocation, which 3.13 forbids, and neither names the other. One open simulator runs the first,
which is neither. Remove one.

A design that cannot be edited is built with `-Wno-error=duplicate-definition` only where every
description of the name says the same, since every reading then runs one design. Where they differ,
the front end under that option runs the last and the open simulator the first, so the text still
has no meaning to run.

#### A width given by `$bits` of a name reached through an instance

```systemverilog
interface bus_if;
  logic [11:0] data;
endinterface

module top;
  bus_if u ();
  wire [$bits(u.data)-1:0] copy = u.data;
endmodule
```

20.6.2: "The `$bits` function can be used as an elaboration-time constant when used on fixed-size
data types; hence, it can be used in the declaration of other data types, variables, or nets." No
clause forbids a hierarchical name in a declaration's width, and the clause before it does forbid
one to `$typename` "When used as an elaboration-time constant" (20.6.1), so its absence here reads
as leave.

But every clause that rules on a value fixed at elaboration forbids one: that argument of
`$typename`, a parameter's value (6.20.2), an enumerated name's value (6.19), the argument of
`type()` (6.23). Each is the same difficulty, a value needed to build the hierarchy taken from
inside a part of it, and a width is that difficulty as well; the standard says so of those positions
and not of this one. Reach the member through an interface port, which is not a hierarchical name
(see `$bits` of a member reached through an interface port, below), or give the width its own
parameter. A design whose author reads it the other way is built with `--allow-hierarchical-const`.

#### A write in the argument of a sampled value function in procedural code

```systemverilog
always @(posedge clk) begin
  r <= $past(x++);
  r <= $stable(q.pop_front());
end
```

16.9.3 lets a sampled value function be called in procedural code, and says `$past`'s "expression1
and expression2 may be any expression allowed in assertions", which 16.6 allows no side effects.
Annex F.3.4.4 defines the value change functions by `$past`, so they take the same limit. The first
sentence is worded as a permission, and 16.6's is stated for the expressions of concurrent
assertions, so neither says in words that a call standing elsewhere is refused. No allowed text
lends the write a meaning: 16.5.1 computes the sampled value of an expression from the sampled
values of its operands, so a variable the argument names stands for what it held at the tick read,
which is fixed. Writing it is writing to a by-copy capture of a lambda that is not `mutable` in C++,
or of an `Fn` closure in Rust, which both refuse; read as a temporary instead, the write would run
and change nothing. Lyra takes the stricter reading, in the front end it pins, which binds this
argument as an expression of an assertion wherever the call stands and already holds it to 16.6's
rule on output and `ref` arguments; the write is refused beside that rule. Make the write a
statement of its own.

#### A past value of a non-static class member

```systemverilog
class C;
  bit x;
  function bit m(); return x; endfunction
  task t(output bit r);
    r = $changed(x, @(posedge clk));     // the history of this object's x?
    r = $past(m(), 1, , @(posedge clk));
  endtask
endclass
```

16.9.3 says `$past`'s "expression1 and expression2 may be any expression allowed in assertions", and
16.6 says "Expressions that appear in concurrent assertions" "shall not reference non-static class
properties or methods". The first is worded as a permission and the second is stated for concurrent
assertions, so whether a call of `$past` in a method takes the restriction is read, not written. The
value change functions compare with a sampled value at the prior tick and point at `$past`'s
description "for how past values are evaluated", and may be called in procedural code, so they
inherit the same question. Read as allowed, each object would keep a history of its property from
the moment it is made, on a clock its class does not name. Not settled.

Lyra takes the stricter reading, in the front end it pins: `$past` and every value change function,
the global clocking ones included, refuse a non-static property or method of an object however it is
named, bare, through `this`, or through a handle. `$sampled` reads the current tick, which 16.9.3
restricts only by local variables and `matched`, so `$sampled(x)` in a method stays. Copy the
property into a static variable or a variable of the scope, and take the past value of that.

#### A pure virtual method called through `super` or a class scope

```systemverilog
virtual class A;
  pure virtual function int v();
endclass
class B extends A;
  virtual function int v(); return super.v(); endfunction
endclass
```

A call through `super`, or through the scope of a superclass, runs the method of the class it names
(see _A virtual method named through a class scope_, below), and 8.21 declares a pure virtual method
"without providing an implementation"; no clause says what calling it without dispatch does. 8.21's
NOTE, "A method without a statement body is still a legal, callable method", reads as the other side
and is not: its example is a virtual method declared with an empty body, which is an implementation,
and a pure method has none. SystemVerilog's class model is Java's
([the-class-model-is-javas.md](../decisions/the-class-model-is-javas.md)), and Java refuses the same
call ("a compile-time error if the compile-time declaration is abstract", JLS 15.12.3). The front
end refuses it where every call's name is resolved, with an error that
`-Wno-error=qualified-pure-virtual-call` and `--compat all` make a warning; a tolerant reading lends
the method no body either, so Lyra then refuses it where it reads the call. A call naming the body's
own class is not this one: Lyra reads it as the unqualified name, which dispatches and reaches the
override. Call the method without the qualifier to reach the override.

#### A value given under a key of an assignment pattern that only a cast converts

```systemverilog
typedef struct { int n; string s; } rec_t;
rec_t r = '{default: 0};
```

10.9.2 says of a member's value that it "shall be castable to the member type and is evaluated in
the context of an assignment to the named member", and says the same of a default's value; 10.9.1
says it of an index's value and of the value a type key gives an array's elements. The standard uses
"castable" nowhere else. The nearest term it defines, cast compatible (6.22.4), covers an integral
value and a `string`: "Values of integral type can be assigned to a string variable, but require a
cast" (6.16). An integral value becomes an enumerated one by a cast too (6.19.4).

The rule reads two ways. Where "evaluated in the context of an assignment" is about width, as 10.9.1
explains the phrase ("In other words, the following examples are not required to cause size
warnings"), the value needs only to be castable and converts as a cast would. Where it is the
assignment itself, the value must also be one an assignment takes, and castability is a second
check. Each example 10.9.2 gives a `string` member gives it a string of its own
(`'{int:1, default:0, string:""}`). Not settled.

Lyra takes the stricter reading, which the front end it pins already takes, and its error names the
cast. Write the cast, `string'(0)`, or give the member a value of its own beside the default,
`'{default: 0, s: ""}`, which either reading allows.

#### An ordering or a disable naming a part at a position the call chooses

```systemverilog
class Indexed;
  rand bit a[4];
  rand bit [1:0] k;
  rand bit [7:0] d;
  constraint c { solve a[k] before d; a[k] -> d == 0; }
endclass
```

18.5.9 lets an ordering name a `constraint_primary`, whose `select` may hold any expression, and
requires that it name a random variable, which an element of a random array is (18.4). Where `k` is
a random variable the call chooses, `a[k]` is a different element of `a` in each answer, and the
answer is what the ordering decides how to draw, so the item names no variable to choose first until
the choice it orders has been made; no clause says which element it means. 18.4 says of an element
that is constrained that "the index expression may include iterative constraint loop variables,
constants, and state variables", which leaves a random variable out without forbidding one, and says
nothing of an element that is ordered. `disable soft a[k]` (18.5.13.2) is the same question of which
soft constraints it discards, and so is any item whose way to its variable passes such a position:
the size `a[k].size()` of an element that is an array, or a member `h[k].x` of the object a handle
at it names. Whether `k` is chosen is decided per object as the program runs (18.8), or by the
call's own list (18.11), so the call refuses it, as an error placed at the call, and orders or
disables the element `k` names where `k` is held -- by its mode, because it is a variable a function
is handed (18.5.11), or because it reads nothing but array sizes, which the call then chooses in a
step of their own, as it draws a size before the elements it holds (18.4). In a soft constraint's
own expression the same `a[k]` stands for every element of `a`, and names `k` as well, since
whichever element the answer takes, `a` and `k` appear there directly. Name the elements in turn, or
hold the index.

#### An interface instance a configuration changes inside, as a virtual interface's value

```systemverilog
interface inner #(parameter int W = 1);
  logic [W-1:0] data;
endinterface

interface outer;
  inner n ();
endinterface

module top;
  outer a (), b ();
  virtual outer v;
  initial begin
    v = a;
    v = b;
  end
endmodule

config cfg;
  design work.top;
  instance top.b.n use #(.W(4));
endconfig
```

25.9: "The type of an interface shall include actual parameters, default or overridden, used in the
instantiation of an interface or the declaration of a virtual interface variable. The actual values
and types of those parameters shall match for an interface and virtual interface to be of the same
type". By that sentence `b` is of the type of `v`, since its own parameters are the defaults. But
code reaching through `v` reads `v.n.data` as one bit, while `b.n.data` has four. 25.9 forbids the
same difference when a defparam makes it (see the ruling above). Clause 33 never mentions virtual
interfaces, and no clause says whether a configuration rule that reaches inside an instance makes a
difference the type includes. Not settled.

The front end refuses `v = b`, because a rule picks the parameters of an instance inside `b`, and
accepts `v = a`. It refuses wherever a rule picks the definition or the parameters of an instance
inside the interface instance, whether or not the result differs, and accepts every instance no such
rule reaches inside: one no rule names, one inside a module a rule sets a parameter of, one inside a
module handed to another configuration. A rule on the interface instance itself changes its own
parameters or its cell, which the type comparison of 25.9 already covers. The type of a virtual
interface names its interface as the source declares it, since a configuration is "a set of rules to
apply when searching for library cells to which to bind instances" (33.4), and a virtual interface
declaration binds no instance. `--allow-virtual-iface-with-override` and `--compat all` let the
refused assignment through, and Lyra then refuses it where it is written, as for a defparam (see the
ruling above).

A library list that binds an instance inside the interface to another description than the interface
names without a configuration makes the same difference, and the front end Lyra pins refuses that
assignment too, under the same option. Leave the cells and parameters inside an interface a virtual
interface holds as the interface's definition makes them.

#### Queues of different bounds where a rule asks for matching types

```systemverilog
typedef int narrow_q [$:1];
typedef int wide_q [$:3];
class Box #(type T = int); T value; endclass
Box#(narrow_q) narrow;
Box#(wide_q) wide;
narrow_q n;
wide_q w;
initial begin
  n = w;            // allowed: equivalent types
  wide = narrow;    // two specializations, one only if their type arguments match
end
```

6.22.1 f): "Two array types match if they are both packed or both unpacked, are the same kind of
array ..., have matching index types (for associative arrays), and have matching element types.
Fixed-size arrays shall also have the same left and right range bounds." It says nothing of the
bound of a queue. 6.22.2 e) makes the two queues equivalent, since they "are the same kind of array"
with equivalent elements, so `n = w` is an assignment like any other and `n` keeps the elements its
own bound admits (7.10.5).

Read as saying all there is, 6.22.1 makes the two match, and `Box#(narrow_q)` and `Box#(wide_q)` are
one class (8.25) whose `value` has two bounds; a method overriding another may then state another
bound for a formal (8.20), and which one holds the argument depends on nothing the caller can read.
7.10.5 bounds each queue variable by its own declaration, so one type cannot stand for both. Not
settled. Lyra takes the two as equivalent types that do not match, and the front end it pins refuses
what asks for a match: a handle of one specialization assigned to a variable of the other, an
override of another bound. Declare both sides with one typedef.

### Not settled by the standard, accepted by the front end

Run as the front end analyzed it. A tool that refuses the text is not wrong either, so no case may
claim either answer of every tool.

#### An event control on a chandle

```systemverilog
chandle watched;
initial @(watched) $display("changed");
```

6.14: "Chandles shall not be used as follows: ... In sensitivity lists or event expressions". 9.4.2:
"If the event expression is a reference to a simple object handle or chandle variable, an event is
created when a write to that variable is not equal to its previous value." One clause forbids the
text and the other gives it a meaning, and nothing says which governs.

The front end accepts it, and Lyra gives it the meaning 9.4.2 states: the wait ends at a write of a
different pointer, null included, and not at a write of the pointer the variable already holds.

#### A parameter default that no instance takes and that could not be evaluated

```systemverilog
module leaf #(parameter int W = 8, parameter int NEVER = W(1)) ();
endmodule
module top;
  leaf #(.NEVER(0)) u ();
endmodule
```

6.20.1 gives a parameter its default where the instantiation assigns none, and 23.10 has an
assignment override it. `W(1)` calls a parameter as though it were a function, which is no constant
expression. No clause says whether a default every instance overrides has to be valid all the same.

The front end evaluates a default only for an instance left to it, and Lyra keeps that, so the text
stops nothing while every instance assigns the parameter.

#### A default for a formal that is an unpacked array or structure

```systemverilog
typedef int queue_t [$];
queue_t usual = '{1, 2};
function automatic int count(queue_t given = usual);
  return given.size();
endfunction
```

13.5.3: "SystemVerilog allows a subroutine declaration to specify a default value for each singular
argument", which an unpacked array or an unpacked structure is not (6.4), and nothing says whether a
default for another argument is an error.

The front end accepts it, and Lyra takes the default as it takes an argument the call writes: the
formal is assigned its value.

#### An unpacked array or structure put into a mailbox

```systemverilog
mailbox box = new;
int words [2] = '{3, 4};
initial box.put(words);
```

15.4.3 to 15.4.8 each say "The message can be any singular expression", which an unpacked array or
an unpacked structure is not (6.4), and none says whether another expression is an error. 15.4.9
says "a single mailbox can send and receive any type of data" and calls the default type
`dynamic_type`, where Annex G.4 calls it `dynamic_singular_type`.

The front end accepts it, and Lyra carries the message as it does any value: it keeps its type, and
it is taken only into a variable of an equivalent type (6.22.2).

#### Case equality on a virtual interface

```systemverilog
virtual bus_if v;
initial if (v !== null) v.req = 1;
```

Table 11-1 gives `===` and `!==` as operands "Any except real and shortreal". 25.9: "Only the
following operations are directly allowed on virtual interface variables", and among comparisons it
lists equality and inequality alone. Every other kind of handle has case equality listed, "same
semantics as == and !=": a chandle (6.14), an object handle (8.4) and an event (15.5.5.3). 11.4.5
adds that case equality "is a legal operation if either operand is a class handle or the literal
null, and one of the operands is assignment compatible with the other". The general clauses allow
the text and the clause on the type leaves it out, and nothing says which governs.

The front end accepts it and evaluates it as `==`, and Lyra keeps that reading. A virtual interface
holds an instance or null and never an x or a z, so the two operators answer alike on every value.
Write `==` or `!=`, which every reading allows.

#### An initializer calling a function that writes its arguments

```systemverilog
int value;
int matched = $sscanf("42", "%d", value);
```

13.4: "It shall be illegal to call a function with output, inout, or ref arguments in an event
expression, in an expression within a procedural continuous assignment, or in an expression that is
not within a procedural statement." 10.5 calls the initializer of a variable "a special case of
procedural assignment", and says it is "not a continuous assignment". An initializer outside a
procedure is written in no procedural statement, and no clause says whether 13.4 reaches it.

The front end accepts the call in an initializer and refuses it in a continuous assignment. Lyra
evaluates it as it evaluates any initializer, once and before any procedure starts, and what the
function writes is written then. No clause orders two initializers, so a variable the call writes
should have no initializer of its own. Write the call in an `initial` procedure, which every reading
allows.

#### An initializer using a component through a virtual interface

```systemverilog
virtual bus_if v = bus;
int width = v.data_width();
```

25.9 says the components of a virtual interface "can only be used in procedural statements; they
cannot be used in continuous assignments or sensitivity lists". 10.5 calls the initializer "a
special case of procedural assignment", and says it is "not a continuous assignment". An initializer
outside a procedure is written in no procedural statement, so the first half of the sentence leaves
it out while neither place the second half names is one.

The front end accepts the component in an initializer and refuses it in a continuous assignment and
in a port connection. Lyra evaluates it as it evaluates any initializer, whichever component it is,
a subroutine the interface imports included. No clause orders two initializers, and one that runs
while `v` still holds null fails (25.9). Write the use in an `initial` procedure, which every
reading allows.

#### A sampled value function in an initializer

```systemverilog
Leaf leaf ();  // declares int late = 7
int y = 5;
int assigned = $past(y, 1, , @(posedge clk));
int early = $past(leaf.late, 1, , @(posedge clk));
```

16.9.3 lets `$past` stand in any expression, and before any tick it answers the operand's default
sampled value. 16.5.1 makes that "the value assigned in its declaration" for a static variable. An
initializer is an expression run when it is reached, and no clause orders two of them (6.8, 10.5),
so the text does not say what the answer is where the operand's declaration has yet to assign.

Lyra answers what the operand holds there, as a plain read of it does: `assigned` is 5 and `early`
is 0, since an instance's initializers run after those of the scope holding it. The value a
declaration assigns may come from a function with effects, so it is not computed ahead of its turn.
The answer for a net is its type's default, x, whatever it holds.

#### A part of an integral random variable named by an ordering or a disable

```systemverilog
class Pair;
  rand bit [1:0] v;
  rand bit [7:0] d;
  constraint c { solve v[0] before d; v[0] -> d == 0; v[1] -> d == 0; }
endclass
```

18.5.9 lets an ordering name a `constraint_primary`, whose grammar carries a `select`, and says
"Only random variables are allowed, that is, they shall be rand." 18.5.13.2 speaks of "A disable
soft constraint on a random variable". An element of a random unpacked array is a random variable
(18.4, "all of their member elements are treated as rand"); no clause says whether a bit or a part
of an integral random variable is one, and 18.4 says a member of a packed structure "shall not have
a rand or randc modifier".

The front end accepts a select of an integral random variable and a member of a packed structure,
which 18.4 treats as integral, so the two name bits alike. Lyra gives both the meaning 18.5.9's
rules have when read of bits: the named bits are chosen in the ordering's set, every other bit of
the variable with the last set, as a variable no ordering names is, and a disable discards each soft
constraint of lower priority naming any of the bits. Ordering the whole variable instead would weigh
the bits the text did not name. To order part of a variable under every reading, give the part a
random variable of its own:

```systemverilog
rand bit low;
constraint c { v[0] == low; solve low before d; }
```

#### A string tested as a condition

```systemverilog
string name;
initial if (name) $display("named");
```

12.4 calls a predicate true where it "has a nonzero known value" and writes `if (expression)` as
`if (expression != 0)`, and Table 6-9 compares a string only with a string. 16.6 admits an
expression "cast compatible with an integral type" to an assertion, which a string is (6.16), and
has it "interpreted the same way as an expression is interpreted in the condition of a procedural if
statement". No clause says whether the condition itself takes a string.

The front end accepts it and evaluates it as true where the string has a character. Lyra keeps that
reading, which is what the cast gives too: a string holds no `"\0"` (6.16), so its characters are
zero as a number only where there are none. Write `name != ""`, which every reading allows.

#### A `null` that meets no handle

```systemverilog
initial if (!null) $display("null is false");
```

`null` is a value of an object handle (8.4), a chandle (6.14), an event (15.5.5.2) and a virtual
interface (25.9), and what it is compared with or assigned to says which. No clause gives a type to
one that stands by itself as a condition, or among nothing but other `null`s.

The front end accepts it, and Lyra reads it as any of those types reads a `null` alike: it tests
false and equals another.

#### An empty argument of a computed format

```systemverilog
format = "[%0d|%s]";
text = $sformatf(format, 1, );
```

21.2.1 has an empty argument produce "a single space character in the display", and 21.3.3 gives
`$sformatf` the list of arguments a display task takes. No clause says what a format specifier
writes where the argument it meets is empty.

The front end accepts it where the format is no literal. Lyra writes the one space, whatever the
specifier and its field width are.

#### A scan that names no output

```systemverilog
void'($fscanf(fd, "header %*d"));
```

21.3.4.3 has a scan take "a set of arguments specifying where to place the results", and does not
say whether the set may be empty, as it is of use where a format suppresses every assignment.

The front end accepts it. Lyra scans as C does: it reads what the format matches and returns 0, or
-1 where the input ends before the first conversion.

### Given a meaning, but a tool may refuse it, so run with a warning

#### A constant index or part-select outside its vector or array

```systemverilog
logic [7:0] v = 8'ha5;
logic [7:0] w = 8'h00;
int a [4];

$display("%b %b %0d", v[9], v[11:6], a[5]);
w[0 +: 70] = {70{1'b1}};
```

11.5.1 says what such a select of a vector does: one completely out of bounds "shall yield the value
x when read and shall have no effect on the data stored when written. Part-selects that are
partially out of range shall, when read, return x for the bits that are out of range and shall, when
written, only affect the bits that are in range." The same clause ends: "Bit-select or part-select
indices that are outside the declared range may be flagged as a compile-time error." 7.4.5 says the
same of an unpacked array: a read with an invalid index returns the value of Table 7-1, a write
"shall perform no operation", and "Implementations may issue a warning".

So both answers conform: refusing the select while compiling, and running it with the value the
standard gives. The front end refuses. Lyra runs it and warns, because the text is common in designs
that are correct: code written for a larger configuration selects past the end of a vector when it
is built with a smaller one, at a position that is constant only once the parameters are known. A
part-select wider than its vector, such as `w[i +: 70]`, is the same case, since part of it lies
outside wherever `i` is. A caller who wants the refusal asks for it by name, `-Werror=index-oob`,
`-Werror=range-oob` and `-Werror=range-width-oob`.

### Allowed, with a meaning the standard does not settle

#### Text a `%s` conversion reads into an unpacked array of bytes of fixed size

```systemverilog
byte word [0:1];
void'($sscanf("abcd", "%s", word));    // '{"a", "b"}
```

21.3.4.3 lets `%s` "read into a variable of integral, unpacked array of byte, or string data types",
and says "If an argument is too small to hold the converted input, then, in general, the LSBs are
transferred", which for an integral variable is what assigning the text does, right-justified (5.9).
Of an unpacked array of bytes the clause does not say which end its least significant bits are, and
5.9 left-justifies text in one, as 21.3.3 does for the variable `$swrite` writes, assigned "using
the string literal assignment to variable rules". Lyra stores the text as an assignment of it would:
its first character at the left bound, a shorter text leaving zero elements after it and a longer
one losing its last characters. A dynamic array or a queue takes one element per character, which no
reading disputes.

#### Which variables a function's argument is chosen before

```systemverilog
class C;
  rand bit [3:0] operand;
  rand bit [4:0] tag;
  rand bit c;
  function bit [4:0] got(bit [3:0] o); return o + 9; endfunction
  constraint answer { tag == got(operand); }
  constraint tie { c -> operand < 4; !c -> operand > 12; }
endclass
```

18.5.11: "Random variables used as function arguments shall establish an implicit variable ordering
or priority. Constraints that include only variables with higher priority are solved before other,
lower priority constraints." Its example, `x <= F(y)`, "forces y to be solved before x", and it adds
that "this subdivision can cause the overall constraints to fail". `operand` is of higher priority
than `tag`; the clause does not say what priority `c` has, which no constraint reading an answer
names. Were it lower, `operand` would be chosen without `tie`, and the call would fail wherever the
value chosen is 4 to 12.

Lyra gives an argument priority over the other random variables of each constraint that reads the
answer, the guard the constraint is under included, and over no other variable: those are what the
example orders, and only the constraint reading the answer needs the argument to be state. `tie`
then names no variable of lower priority, so it is solved with `operand`, and the call never fails.
A constraint naming both an argument and a variable below it, `{operand, tag} != 0` say, is of the
lower priority and is solved after the argument is chosen, so a value chosen for the argument may
leave it no answer. An ordering the program writes joins the same order, and one that closes a
circle with it is an error of the call ("Circular dependencies created by the implicit variable
ordering shall result in an error").

#### Whether a built-in function in a constraint is called before it is solved

```systemverilog
class C;
  rand bit [31:0] v, w;
  rand int n;
  rand color_t p;
  constraint one { $onehot(v); }
  constraint both { n == $countones(w); }
  constraint power { $clog2(v) == 3; }
  constraint step { p.next() == RED; }
endclass
```

18.5.11: "Functions shall be called before constraints are solved, and their return values shall be
treated as state variables", and the random variables handed to one are chosen before the constraint
reading its answer. Read of `$onehot(v)`, that has `v` chosen freely among 4 294 967 296 values, 32
of which meet the constraint, so nearly every call fails. The clause does not say whether the
functions the standard itself defines are among those it means. What it is about is a function a
program declares: it opens on properties "unwieldy or impossible to express in a single expression",
which "require temporary states or unbounded loops", and its restrictions are on such a function's
arguments, lifetime and side effects. A count of ones is its own example of a function that can be
written out as a sum, and written so "is bidirectional". 18.3 asks that "if a solution exists, the
constraint solver shall find it".

Lyra reads the clause as about functions a program declares. Where the standard gives the value of a
built-in function wholly by the value of its integral argument, the function is an operator of the
constraint: it is solved with it, in either direction, and orders nothing. These are the bit vector
functions (20.9), `$clog2` (20.8.1), and the methods of an enumeration but for `name()` (6.19.5):
`next()` and `prev()`, whose step may itself be random, and `first()`, `last()` and `num()`, which
read nothing of the variable they are called on. A constraint works on two-state values (18.3), so
no bit of a random variable is counted as x or z. A call of a function the program declares keeps
the order 18.5.11 gives it, a function that counts ones by a loop included, and an argument that is
not integral is computed first as any such operand is.

#### Whether a cyclic variable's cycle moves on where the call fails

```systemverilog
class C;
  randc bit [2:0] turn;
  function int twice(bit [2:0] value); return 2 * value; endfunction
  constraint c { twice(turn) < 7; }
endclass
```

18.5.11 has `turn` chosen before the constraint reading the function's answer, so the call may be
given a value that constraint cannot be met at, and fails. 18.6.3 has the random variables "retain
their previous values", and 18.4.2 says a `randc` variable "randomly iterates over all the values in
the range and that no value is repeated within an iteration". Neither says whether a failed call has
moved the iteration on.

Lyra counts the value as given. Were it given again until a call succeeded, a call that failed once
here would fail from then on, and the variable would iterate over nothing. So each iteration of the
example answers once at each of 0 to 3 and fails once at each of 4 to 7.

#### Which constraints over an array's elements wait for its size

```systemverilog
class C;
  rand bit [3:0] d[];
  constraint c {
    d.size() inside {[1:2]};
    (d.size() == 2) -> (d[0] == 1 && d[0] == 0);
    foreach (d[i]) d[i] != 7;
  }
endclass
```

18.4 says a dynamic array or queue "shall be resized according to the size constraint, and then all
the array elements shall be randomized", and of its example that the randomizer "computes a random
value for the len variable ... and then randomizes the first len elements". 18.5.7.1 says that where
an array is constrained by both size constraints and iterative constraints, "the size constraints
are solved first and the iterative constraints next", the size "treated as a state variable within
the foreach block", and that "this implicit ordering can cause the solver to fail in some
situations"; 18.5.7.2 says the same of a reduction. Neither says whether a constraint reading an
element any other way -- at a position, past the elements the array holds, in `inside` or `unique`,
at a position the call chooses -- is a size constraint, an iterative one, or neither, nor how the
size's draw is weighed.

Lyra reads 18.4 as an order of draws and 18.5.7 as a split. The size is drawn before the elements,
each size as likely as another where some assignment of the elements and the rest completes it, as
`solve d.size() before d` would draw it (18.5.9). Only a `foreach` or a reduction over the array
makes its size a state variable: the size is chosen first against everything stated, each value the
iteration would read standing for any value, and held, and the iteration is then stated over it, so
only there may a call that has an answer fail. What is held is that size, with whatever an ordering
puts before it; another size, and a variable ordered before something else, is chosen again with the
elements. A variable held only because an ordering puts it before the size is a state variable to
nothing, and an ordering "does not change the solution space" (18.5.9), so where the size held has
an answer and that variable's value leaves it none, the variable is chosen again beside that size.
Until the iteration is stated it may bear on any variable, so nothing but the size and what comes
before it is held. Every other constraint reading an element is solved with the size, so the call
above never fails: it answers size 1. Write `solve ... before` where a further order is meant.
Ordering an element before its array's size closes a circle through the size, which 18.5.9 forbids
("There shall be no circular dependencies in the ordering") and 18.5.11 makes an error where an
implicit ordering closes it, so it is an error of the call, which says the size closed it.

#### A position past the elements an array holds, where the call chooses its size

```systemverilog
class C;
  rand bit [3:0] d[];
  constraint c { d.size() inside {[1:2]}; d[1] == 7; }
endclass
```

7.4.5 says "Reading from an unpacked array of any kind with an invalid index shall return the value
specified in Table 7-1", and an index past the end is invalid. 18.5.12 makes an evaluation error of
what a constraint cannot evaluate, and 18.5.7.1 says "Invalid or out-of-bounds array indices are not
automatically eliminated; users have to explicitly exclude these indices using predicates". Where
the call chooses the size, whether `d[1]` lies in the array is decided by the answer itself.

Lyra reads a position past the elements the answer's size holds as 7.4.5 reads it, the element
type's default, so the call above answers size 2 with `d[1]` 7, however many elements `d` held
before it. Inside a `foreach` over the array the size is a state variable (18.5.7.1), so a position
past it there is the evaluation error 18.5.12 names, and fails the call, as such a read does in an
array whose elements the call chooses and whose size it does not.

#### The indices of a value an operation returns

```systemverilog
int six [0:5], from_two [2:5], from_zero [0:3], at;
logic [8:1] v;
six[2:3].find_index with (item == six[3]);       // '{3}
six[at +: 2].find_first_index with (1);           // '{0}
(pick ? from_two : from_zero).find_first_index with (1);  // '{2}
for (genvar k = 0; k < 3; k++) begin : g
  initial total[k] = six[k*2 +: 2].sum() with (item.index);  // 1, 5, 9
end
$sampled(v[8:5])[8];                              // v[8]
```

A slice of an unpacked array is an unpacked array and a part-select of a vector is a vector (7.4.5,
11.5.1), and the standard fixes their size and leaves their range unsaid. Of a conditional operator
whose operands are arrays of equivalent types with different ranges (6.22.2), and of any other
operator, it fixes a width or an element count and no range. Yet an index into such a value names an
element by that range: a select and a stream's `with` (11.4.14.4) name one, a range query (20.7)
answers one, and an array method's index locators and `item.index` answer "the actual array indices"
(7.12.1, 7.12.4). The front end types each such value with a range, checks a constant index against
it, and answers a locator in it when it evaluates one as a constant, so Lyra takes that range as the
value's in every position: a part-select's bounds, an indexed one's base where the front end
evaluates the base and the selected value's bound where it does not, and, where an operation is
typed with an operand's type, as a conditional operator over arrays is with its first operand's,
that operand's range. A slice of a dynamic array counts from the lower bound it names, or from zero
where it names a start and a width, and a cast takes the range of the type it names, a `const` cast
its operand's (6.24.1). In a generate loop each block's text is read with its own genvar, so
`six[k*2 +: 2]` is indexed from `k*2`. The positional rules of the language need no range and are
unchanged: an instance array's connection is matched left to left (23.3.3.5), and an assignment
between arrays is matched element by element (7.6).

#### `$inferred_disable` in a property declared in another scope

```systemverilog
module m (input logic clk, rst_m, rst_g);
  default disable iff rst_m;
  property never(r = $inferred_disable);
    @(posedge clk) disable iff (r) 1'b0;
  endproperty
  property outer;
    never;
  endproperty
  if (1) begin : g
    default disable iff rst_g;
    a1: assert property (never);
    a2: assert property (outer);
  end
endmodule
```

16.14.7 defines the value twice. "The inferred disable condition is the disable condition from the
default disable iff declaration whose scope includes the call to `$inferred_disable`" -- read
literally, the call stands in the declaration's formal list, which is `m`'s, so `rst_m`. "An
inferred clocking or disable function call is replaced by the inferred expression as determined at
the point where the property, sequence, or checker is instantiated" -- for `a1` the instance stands
in `g`, so `rst_g`; for `a2` the instance of `never` stands inside `outer`, which is declared in
`m`, so the same sentence gives `rst_m` there. The front end hands the call on unresolved, so its
representation settles neither reading, and the clause's example declares and asserts in one scope,
which separates none of them.

Lyra takes the second, the default in force where the instance whose formal the call defaults is
written: `rst_g` for `a1` and `rst_m` for `a2`. That sentence says when the call is replaced and by
what, for a clock and a disable condition alike, and "is instantiated" names one place however deep
the instance stands. It is what a property written for others to use means by taking its disable
condition as a default, and the text around an instance is what decides it, so asserting `outer`
from another scope does not change what `never` means within it. A design meaning the declaration's
own default writes it as the formal's default instead of `$inferred_disable`.

#### A member through a null handle at a position the call chooses

```systemverilog
class Item; rand bit [3:0] x; endclass
class Holder;
  rand Item items[4];
  rand bit [2:0] k;
  constraint c { items[k].x == 0; }
endclass
```

18.4 says an index "may include iterative constraint loop variables, constants, and state
variables", and 18.5.7.1 says the same; neither names a random variable among them nor forbids one,
and the front end accepts one. Lyra reads `items[k]` as the element at whichever position the answer
gives `k`, the meaning a constraint library's element constraint has. At a position past the end,
7.4.5 gives a read the element type's default, `null` for a handle, and an element inside the array
may hold `null` too. 8.4 says of a member reached through `null` that "the result of an illegal
access via a null object handle is indeterminate, and implementations may issue an error". 18.5.12
names the errors a constraint's evaluation may hit and how a guard keeps them from being reached,
but a position the call itself chooses is not one a guard can test before the answer exists. Not
settled.

Lyra gives such a member the value zero, so an answer may take a position past the end, or one
holding `null`, where the constraint holds of zero, as it may for an element that is a number, whose
default is zero by 7.4.5. An error there would end every call whose index can reach such a position,
whichever position its answer takes. At a position the description holds, a guard can test the
handle, so the same read there is the evaluation error 18.5.12 names, and fails the call. The
stronger reading is that an answer under which a constraint cannot be evaluated is no answer, so `k`
takes no such position and the call succeeds where another answer does (18.3, "If a solution exists,
the constraint solver shall find it"). Answering so is not yet implemented. Bound the index,
`k < 4`, or guard on the handle, `items[k] != null -> items[k].x == 0`, where such a position is not
meant.

An array of virtual interfaces is read the same way, a component reached through a null one at a
position the call chooses being zero, though 25.9 settles there what 8.4 leaves open: "Attempting to
use a null virtual interface shall result in a fatal run-time error" gives such a component no value
an answer could rest on, so only the stronger reading conforms. At a position the description holds
the read is that fatal error, and ends the run.

#### A member of a tagged union whose tag the call chooses

```systemverilog
typedef union tagged packed { bit [3:0] a; bit [3:0] b; } u_t;
class Holder;
  u_t us[4];
  rand bit [1:0] k;
  rand bit [3:0] y;
  constraint c { y == us[k].a; }
endclass
```

11.9 says a read of a member "inconsistent with the tag results in a run-time error", and 18.5.12
names the errors a constraint's evaluation may hit and how a guard keeps them from being reached. A
union the call chooses the tag of -- an element at a position the call chooses, an operand of `?:`
whose condition reads a random variable, a member of a packed structure declared random -- has no
tag a guard can test before the answer exists, as a handle at such a position has no object to test
(above). 18.4 forbids declaring a tagged union random, but not a packed structure holding one, whose
bits the call chooses, the tag's among them. Not settled.

Lyra gives such a member the value zero where the tag the answer reaches names another member, as it
does a member through `null` at a position the call chooses, so an answer may take such a position
where the constraint holds of zero. The stronger reading leaves such a position out of the answers,
as for a null handle (above), and is not yet implemented. Where the description holds the tag, the
read is the run-time error 11.9 names, which is the evaluation error 18.5.12 names, and fails the
call. Bound the index where a position holding another member is not meant.

#### An operand a constraint's expression may not need

```systemverilog
class Item; int v; endclass
class C;
  Item g;
  rand int x;
  constraint c { x == f(g.v == 1 && 0); }
endclass
```

18.5.12 gives the values a guard's subexpressions take, 0, 1, an error and a random value, and says
how `&&`, `||` and `!` combine them: a false operand makes a conjunction false whatever the others
give, an error included. It states this of "a predicate expression", the guard, and is silent on an
operand anywhere else -- a function's argument, an index, an operand of the constraint relation
itself. 11.4.7 evaluates a logical operator's left operand first and its right one only where the
left does not decide, which would make an error on the left the operator's whatever the right gives.
Not settled.

Lyra combines every `&&`, `||` and `->` in a constraint by Figure 18-3, wherever it stands, so the
argument above is 0 and the call succeeds, as a guard written the same way would. The figure is the
standard's only account of a constraint meeting an error, and 18.5.12 says subexpressions are
"evaluated in an arbitrary order", which leaves no order for 11.4.7 to impose. The stronger reading
keeps the figure to the guards the clause gives it for: an operand no guard is made of is evaluated
as any expression is, so `g.v == 1` above is an evaluation error and fails the call. Answering so is
not yet implemented. Where the left operand decides the operation as the constraint is stated, the
right one is not evaluated at all, so a function it calls does not run. A `?:` evaluates the operand
its condition selects, and both where the condition is unknown (11.4.11) or reads a random variable,
so an error in the operand it does not select is never met; where the condition cannot be evaluated
it selects neither, and the error is the operation's. The conditions of `&&&` are evaluated in order
up to the first that is not true (12.6.2), so an error there is not combined with a later one by the
figure.

#### A part an ordering or a `disable soft` names through a null handle

```systemverilog
class Item; rand bit [3:0] x; endclass
class C;
  rand Item h;
  rand bit [3:0] y;
  constraint c { solve h.x before y; soft y == 2; disable soft h.x; }
endclass
```

An ordering (18.5.9) and a `disable soft` (18.5.13.2) name parts of random variables and create no
constraint, and 18.5.12's errors are those of evaluating one. 8.4 makes reaching a member through
`null` illegal, with an indeterminate result. Not settled.

Lyra reads the name as naming no part, since `null` names no object (8.4) and so nothing lies past
it, and the ordering orders nothing and the disable discards nothing. A position the name selects at
is a value read before anything is solved, so one that cannot be evaluated is the error 18.5.12
names, and fails the call where the constraint applies.

#### A non-virtual method called through a null handle

```systemverilog
class Item; function int k(); return 42; endfunction endclass
class C;
  Item g;
  rand int x;
  constraint c { x == g.k(); }
endclass
```

8.4 makes illegal "accessing non-static members (see 8.9) or virtual methods (see 8.20) via a null
object handle", and does not name a non-virtual method, whose body may read nothing of the object.
Not settled.

Lyra reads an instance method as acting on the object its handle names, virtual or not, as Java does
(JLS 15.12.4.1), and a procedural call through `null` is a run-time error in Lyra. In a constraint
the call cannot be evaluated, so it is the error 18.5.12 names and fails the call. A method meant to
need no object is declared `static`.

#### A randomization hook named through an interface class handle

```systemverilog
interface class I;
endclass
class C implements I;
  int n;
  function void post_randomize();
    n = 1;
  endfunction
endclass
// C c = new; I h = c; h.post_randomize();   -- c.n is 1, or stays 0?
```

8.26.9 says "Interface classes contain two built-in empty virtual methods pre_randomize() and
post_randomize() that are automatically called before and after randomization. These methods can be
overridden. As a special case, pre_randomize() and post_randomize() shall not cause method name
conflicts." Read on its own, only an implementing class can override them, since an interface class
holds no body, and every class contains its own hooks (18.6.2), so the call runs `C`'s. But 18.6.2
also says "The pre_randomize() and post_randomize() methods are not virtual", and 8.26.2 says "An
inherited non-virtual method does not provide an implementation for a method of an implemented
interface class". Read with those, nothing in `C` implements `I`'s hook, and the call runs the empty
one. No committee record settles which.

Lyra runs the hook of the object's class, its own or one it inherits, which is the body
`randomize()` calls on that object. Each object then has one hook of each kind, whichever handle
reaches it, and a call through an interface class's handle is decided by the object as every other
method that handle reaches is (consequence 4). It is also what the clause's "automatically called
before and after randomization" describes, since the hook `randomize()` calls through `h` is `C`'s.
A design meaning the empty body has nothing to call.

#### A random state method named through an interface class handle

```systemverilog
interface class I;
endclass
class C implements I;
  rand int v;
endclass
// C c = new; I h = c; h.srandom(5); h.set_randstate(h.get_randstate());
```

8.26.9 makes `randomize()` and an inline constraint legal through an interface class handle, and
says "Use of rand_mode and constraint_mode shall not be legal as a consequence of the name
resolution rules and the fact that interface classes are not permitted to contain data members". It
says nothing of `srandom()`, `get_randstate()` and `set_randstate()` (18.13.3 to 18.13.5), which an
interface class does not declare either, so the name resolution argument it gives for the mode
methods reads on them too, while the reason it gives, that an interface class has no data members,
does not.

The front end accepts the calls, and Lyra acts on the generator of the object the handle refers to,
which is the only generator the call can reach.

#### A method called on an object before its class's constructor begins

```systemverilog
module m (input var int seed);
  class B;
    int got;
    function int helper(); return seed; endfunction
    function new(int x); got = x; endfunction
  endclass
  class D extends B;
    function new(int y = helper()); super.new(helper() + y); endfunction
  endclass
endmodule
```

SystemVerilog's class model is Java's
([the-class-model-is-javas.md](../decisions/the-class-model-is-javas.md)), and Java refuses both
calls: an argument of an explicit constructor invocation, and every statement before it, may refer
to no instance method or field of the object (JLS 8.8.7.1). SystemVerilog does not take that rule.
8.15 and 8.17 put no limit on what `super.new`'s arguments or the `extends` specifier's are, 8.7's
own example reads a property of the object in `super.new(d3)` and says only that its value is
undefined there, and 8.7 gives a constructor's arguments, defaults among them, the conventions of
any subroutine's, which 13.5.3 evaluates on the object a method is called on. A method call there is
not named separately; nothing separates it from the property read the example makes, since a method
reading a property is that read, and 8.17 NOTE 2 already runs methods on an object whose properties
may not be initialized.

Lyra runs both calls, on the object as it is: of its own class, each property at its type's start
value until its initializer runs. A method of a class declared inside an instance reaches that
instance's declarations from the moment the object is created ([object_model.md](object_model.md)
invariant 6), so `helper()` reads `seed` in both calls.

#### The default of an override called through a base class handle

```systemverilog
class Base;
  virtual function int f(int x = 1); return x; endfunction
endclass
class Derived extends Base;
  virtual function int f(int x = 2); return x; endfunction
endclass
// Base h; Derived d = new; h = d; h.f()   -- 1, or 2?
```

8.20: "It is not necessary to have matching default expressions, but the presence of a default shall
match." 13.5.3 evaluates a default "in the scope containing the subroutine declaration" each time a
call omits the argument. Neither says whose declaration a virtual call omitting an argument takes,
the method the call names or the override that runs.

Lyra takes the default of the method the call names, that of the handle's class, and runs the
override's body with it, so `h.f()` is 1. A default is part of what the caller passes, and which
method the call names is known where it is written, while the override that runs is known only from
the object; C++ decides the same way for the same reason. Through `d`, both readings give 2.

#### A default of a call an implicit list follows no function through

```systemverilog
module M;
  int v = 1;
  function automatic int plus_v(int p); return p + v; endfunction
  class C;
    function int f(int a, int b = plus_v(a)); return b; endfunction
  endclass
  C c = new;
  int x;
  always_comb x = c.f(1);   // does a write of v run it again?
endmodule
```

9.2.2.2.1 lists what is read "within the block or within any function called within the block", and
says a method call on a class object adds nothing "except for any contributions from argument
expressions passed to these method calls". 13.5.3 evaluates a default "in the scope containing the
subroutine declaration" and has the compiler "insert their corresponding values". Neither says
whether an inserted default is an argument expression passed, so whether `v` is in the list is not
settled. The same question stands for a task's default, which is called within no function, a
constructor's, and a default reached by an `@*` or a continuous assignment, whose lists are the
identifiers that appear in the statement (9.4.2.2) and the operands of the right-hand expression
(10.3.2). And 16.5.1 calls a function in a sampled expression "on the sampled values of its
arguments", which leaves open whether an inserted default is read at its sampled value.

Lyra reads a default as part of the subroutine whose declaration holds it, so it reaches a list only
where the list follows that subroutine, and none of these runs again; a sampled value of the call at
the current tick reads it at its current value, as the callee reads what its body reads. A default
of a method called on an object is evaluated on that object, which a list built once before the
first run does not follow, and the clause reads none of that method's code; reading the caller's
text in its place would compile the callee's default in every unit calling it. A wait evaluates the
call and hears what the default reads either way.

#### A read through a handle in an implicit list

```systemverilog
class C; int x; endclass
interface Bus; logic [7:0] data; endinterface
module M;
  Bus bus ();
  virtual Bus vb = bus;
  C h = new;
  int y, z;
  logic [7:0] w;
  always_comb y = h.x;      // does assigning h run it again?
  always @* z = h.x;        // does a write of h.x?
  always @* w = vb.data;    // does a write of bus.data?
endmodule
```

9.2.2.2.1 lists "the expansions of the longest static prefix of each net or variable identifier or
select expression that is read", and a read through a virtual interface has its prefix end at the
handle, since what the handle holds is not among the "known values following elaboration" a prefix
is made of (11.5.3). Through a class handle the same clause says "References to class objects and
method calls of class objects do not add anything to the sensitivity list of an always_comb", so
neither `h.x` nor the `h` it is reached through is listed. 9.4.2.2 builds an `@*` by "adding all
nets and variables that are read by the statement" to its event expression, with no prefix and no
such exception. `h.x` is read by the statement, and an event expression naming it waits on whichever
object the handle then holds (9.4.2, whose example has `@(p.status)` go on to wait on the second
packet once `p` is assigned), so a write of `h.x` runs the block. Of `vb.data` the standard says two
things: 9.4.2.2 adds it as it adds any other, and 25.9 says the components reached through a virtual
interface "cannot be used in continuous assignments or sensitivity lists". That one is not settled.

Lyra lists each read as its longest static prefix in every implicit list, so a read through any
handle lists the variable holding the handle and not what it reaches: assigning the handle runs the
block again, and a write of what it reaches does not. For a virtual interface that is 9.2.2.2.1's
rule in an `always_comb`, and Lyra's choice in an `@*`, which keeps to 25.9. For a class handle it
is neither clause's: leaving the handle out of an `always_comb`'s list, and hearing a write of the
member in an `@*`, are not yet implemented.

#### A variable an `always_comb` reads whole and writes in part

```systemverilog
module M (input logic x);
  logic [3:0] b;
  logic [3:0] y, z;
  always_comb begin
    b[0] <= x;
    y = b;                 // does the update of b[0] run the block again?
    z = b[3:0];            // and for this read?
  end
endmodule
```

9.2.2.2.1 lists "the expansions of the longest static prefix of each net or variable identifier or
select expression that is read", and leaves out "Any expression that is also written within the
block". It does not say whether writing `b[0]` writes the expression `b`, or takes the one bit out
of what `b` expands to. It matters only for an update that lands after the block has run, or for a
write from elsewhere, such as a force.

Lyra keeps a read of all of a variable unless one write is of all of it, since `b` is an expression
the block does not write, so `y` follows `b[0]`. `b[3:0]` names the same bits as `b`, so it is the
same read and `z` follows too, and a block writing `b[3:0]` has written `b`. A read of some of the
bits loses those that are written.

#### A place an `@*` statement writes through an assignment operator

```systemverilog
module M;
  int n = 0;
  always @* n += 1;        // does another process's write of n run it again?
endmodule
```

9.4.2.2 builds an `@*` by "adding all nets and variables that are read by the statement", then
states that as "All net and variable identifiers that appear in the statement", except those only in
timing controls and those "that only appear as a `hierarchical_variable_identifier` in the
`variable_lvalue` of the left-hand side of assignments". The two part on the target of an assignment
operator and the operand of `++`: each appears only as a `variable_lvalue` on a left-hand side, yet
is read, since 11.4.1 makes an assignment operator "semantically equivalent to a blocking
assignment" (`a[i]+=2; // same as a[i] = a[i] +2;`), and 11.4.2 says the increment and decrement
operators "behave as blocking assignments".

Lyra lists both, as `n = n + 1` lists `n`: another process's write of what the statement both reads
and writes changes what it computes, and the first sentence says what the list is for. slang's own
analysis of an `@*` reads the letter, and lists neither.

#### A variable an implicit list's text forces, releases or loops over

```systemverilog
module M (input logic on, input logic x);
  logic y, q;
  int a [4];
  int n;
  always_comb y = x;
  always_comb begin
    q = y;                 // does a change of y run the block again?
    if (on) force y = 1;
  end
  always @* if (on) release y;                            // and this one?
  always @* begin n = 0; foreach (a[i]) n++; end          // does a change of a[0]?
endmodule
```

9.2.2.2.1 leaves out "Any expression that is also written within the block". 10.6.2 calls what a
`force` names "the left-hand side of the assignment", so the force can be read as a write of `y` by
the block. 9.2.2.2 has what an `always_comb` assigns "not be assigned by any other process", while
10.6.2 has a force "override a procedural assignment, continuous assignment" of the variable,
whichever process makes it, and 4.9.2 gives the update to "a process that is sensitive to the source
elements in the expression". 9.4.2.2 builds an `@*` by "adding all nets and variables that are read
by the statement", then states that as "All net and variable identifiers that appear in the
statement" but the targets of assignments. `y` in the `release` and `a` in the `foreach` appear and
are not read.

Lyra lists what is read, and takes out what the block itself assigns. `q` follows `y`, neither `@*`
runs for a change of what it only releases or loops over, and a procedural `assign`, whose target no
other process may assign in an `always_comb`, takes its target out.

#### A virtual method named through a class scope

```systemverilog
class A;
  virtual function int v(); return 1; endfunction
endclass
class B extends A;
  virtual function int v(); return 2; endfunction
  function int base(); return A::v(); endfunction
  function int own(); return B::v(); endfunction
endclass
class C extends B;
  virtual function int v(); return 3; endfunction
endclass
// C c = new; c.base(), c.own()   -- 1 or 3, 2 or 3?
```

8.23 says the class scope resolution operator "uniquely identifies a member ... of a particular
class" and gives "access to public or protected class members of a superclass from within the
derived classes". 8.20 says of a virtual method that "there is only one implementation ... per class
hierarchy, and it is always the one in the latest derived class". Neither speaks of a call that
names a virtual method through a class.

SystemVerilog's class model is Java's
([the-class-model-is-javas.md](../decisions/the-class-model-is-javas.md)), and Java decides how a
call finds the method it runs from the call's form alone (JLS 15.12.3). `super.m()` and
`T.super.m()` run the named class's method with overriding not allowed (15.12.4.4); a call reaching
the object's own member, written plainly or through `this`, dispatches. Lyra reads `::` the same
way. Naming a superclass is the access 8.23 grants and runs that class's method, so `c.base()` is 1;
a grandparent's overridden method, which `super` cannot reach (8.15), is reachable this way and no
other. Naming the body's own class names the member an unqualified name names, which 8.23 grants
nothing beyond, so the call dispatches as that one does, and `c.own()` is 3.

The same holds inside an inline constraint. A class name is not a member of the randomized object's
class, so `A::v()` there resolves from the scope holding the call (18.7) and runs on that scope's
own object, as the same text written outside the constraint would; only a name qualified by `this`
or `super` is bound to the randomized object.

#### The order packages initialize in

```systemverilog
package a;
  int base = 4;
endpackage
package b;
  int twice = a::base * 2;    // 8, or 0?
endpackage
```

26.2: "Variable declaration assignments within the package shall occur before any initial or always
procedures are started". 6.8 and 10.5 say the same of every static variable. None orders one
package's assignments against another's.

Lyra runs a package's initializers after those of every package they read, so `twice` reads `base`
initialized and holds 8. Where two packages read each other, one of them runs first and reads the
other's variable at its default. A case may not assert the order, since a tool that runs `b` first
is not wrong.

#### A static variable's initializer in a constant function call

```systemverilog
function int from_five(int x);
  static int acc = 5;
  acc = acc + x;
  return acc;
endfunction
localparam int Q = from_five(1);   // 6, or 1?
```

13.4.3: "Constant function calls ... shall have no effect on the initial values of the variables
used either at simulation time or among multiple invocations of a function at elaboration time. In
each of these cases, the variables are initialized as they would be for normal simulation." Normal
simulation runs a static variable's initializer once, before any process starts (6.8, 10.5); a
constant function call runs while the design is elaborated, before that moment. Read as the value
normal simulation gives the variable, `Q` is 6; read as the moment normal simulation has reached
when the call runs, the initializer has not run and `Q` is 1.

The front end takes the second reading and warns that it skips the initializer. Lyra works out a
constant function call's value when it builds the design, and that value has to be the one the front
end built the design's types from, so Lyra takes the second reading too: each constant function call
starts every static variable of the function at its type's value. An ordinary call is not affected,
and finds the initializer's value on its first call.

#### A `try_get` of a key a waiting `get` was returned

```systemverilog
semaphore s = new(0);
initial s.get(1);
initial #1 begin
  s.put(1);
  $display(s.try_get(1));   // 1, or 0?
end
```

15.3.4: "If the specified number of required keys is less than or equal to the number of available
keys, the number of available keys is reduced by the specified keyCount, the method returns a
positive integer". 15.3.2: "If a process has been suspended waiting for a key, that process shall
execute if enough keys have been returned." The process waiting has not yet run when the `try_get`
is called, and neither clause says whether the key it is to execute with is still available.

Lyra has the key available until somebody takes it, so the `try_get` answers 1 and the waiter goes
on waiting, first in line as it was. 15.3.3 has the number of available keys reduced by a `get` as
it returns, and no clause has a `put` set keys aside. A mailbox's `try_get` and `try_put` take a
message, or room for one, the same way: 15.4.4 has a `try_put` store "if the mailbox is not full",
and 15.4.6 has a `try_get` answer 0 "if the mailbox is empty", whoever waits. Java's fair
`Semaphore` states the same rule for its `tryAcquire`, which takes an available permit "whether or
not other threads are currently waiting".

#### A `get` of the keys there while an earlier `get` waits for more

```systemverilog
semaphore s = new(0);
initial s.get(2);
initial #1 begin
  s.put(1);
  s.get(1);                 // goes on, or waits behind the get of 2?
end
```

15.3.3: "If the specified number of keys is available, the method returns and execution continues",
which has the second `get` go on. The same clause: "The semaphore waiting queue is first-in
first-out (FIFO). This does not guarantee the order in which processes arrive at the queue, only
that their arrival order shall be preserved by the semaphore." A `get` that finds its keys has not
arrived at the queue by the first sentence, and has gone ahead of a process that came before it by
the last.

Lyra has it wait behind the earlier one. The queue is there so that a process asking for more is
served in its turn, and callers asking for less, each finding its key as it is returned, could hold
one off for ever. A `try_get`, which never waits and has no turn (15.3.4), takes the key. A
mailbox's `put` and `get` wait behind an earlier one the same way, so messages are stored in the
order their `put` calls were made (15.4.3).

#### Which bits `$fread` drops from a word that is not a whole number of bytes

```systemverilog
bit [8:0] nine [0:0];
// the file holds 8'h80, 8'h00
initial void'($fread(nine, fd));   // 9'h100, or 9'h000?
```

21.3.4.4: "a 9-bit wide memory is loaded using 2 bytes per memory word. The data are read from the
file in a big endian manner; the first byte read is used to fill the most significant location in
the memory element. If the memory width is not evenly divisible by 8 (8, 16, 24, 32), not all data
in the file are loaded into memory because of truncation." It does not say which end of the bytes
read the truncation drops.

Lyra takes the bytes read for a word as one value, the first byte its most significant, and
truncates it as an assignment does, dropping its leading bits (10.7), so the word above is `9'h000`.
That is what the standard means by the word wherever it says which bits go, the first byte still
fills the most significant location the word has, and a word written out in whole bytes reads back
as it was. A packed variable read with `$fread` is taken the same way.

#### Where a load naming no address begins in an associative array

```systemverilog
bit [7:0] words[int] = '{-7: 8'hee, 50: 8'hff};
initial $readmemh("two.hex", words);   // from -7, from 0, or from the lowest int?
```

21.4: "the default start address shall be the lowest address in the memory", which `$fread` says of
a start it is not given too (21.3.4.4). An associative array declares no range, and holds only the
entries it was given, so neither clause says which address is its lowest.

Lyra begins at index 0, whatever the array holds and whether its index type has negative indices.
That is where every other memory with no declared range begins, and 20.7 has `$left` of an
associative dimension return 0. Begun at the lowest entry, the same file would load at different
indices as the array's entries change, and an empty array would have no start at all. Begun at the
index type's lowest number, a file loaded into an array indexed by `int` would start at -2147483648.

#### Whether an index holding x or z names an entry of a 2-state index type

```systemverilog
int map[int] = '{0: 5};
logic [31:0] s = 'x;
initial begin
  $display("%0d", map[s]);      // 5, or 0 with a warning?
  map[s] = 7;                   // over entry 0, or nothing?
  map.delete(s);                // entry 0, or nothing?
end
```

7.8.4 has an index "evaluated in terms of a cast to the index type", and a cast to `int` makes the x
a 0. It says next that "a 4-state index expression containing x or z is invalid", and 7.8.6 has a
read through one return the nonexistent entry's value and a write through one ignored.

Lyra judges the expression the program wrote, before the cast. `s` is a 4-state expression whatever
the array's index type is, and the other reading answers from an entry the design never named. A
read gives the element's default and a write is ignored, each with a warning, `exists` answers 0,
`delete` removes nothing, and a `ref` argument reaches storage no entry holds. A cast the program
writes, `map[int'(s)]`, is a 2-state expression, and names entry 0. Of an index wider than the index
type, the bits the cast drops are not looked at.

#### What a memory task does with an address holding x or z

```systemverilog
bit [7:0] grid[4];
bit [7:0] map[int];
logic [31:0] s = 'x;
initial begin
  $readmemh("two.hex", grid, 1, s);   // from 1 to the last index, or nothing?
  $readmemh("two.hex", map, s);       // from index 0, or nothing?
  $writememh("out.hex", grid, s);     // an empty file, or no file?
end
```

An address is an index into the memory, and a write through an index holding x or z performs no
operation (7.4.5), so a load from such a start writes nothing. 21.4 and 21.5 do not say what an
unknown finish leaves of the range, or whether a dump still opens its file.

To Lyra such an address, a start or a finish, names no element. The call moves no word, a dump
leaves the file it names alone, and the text tasks warn; `$fread` answers 0 and `$ferror` says why,
as for a start outside the memory. An associative array is no exception, whatever its index type,
since such an index names no entry of it wherever it is written.

#### Whether an address of a memory task may be a real

```systemverilog
bit [7:0] grid[4];
real r = 1.5;
initial $readmemh("two.hex", grid, r);   // an error, or from 2?
```

21.4 calls an address "an index into the array that models the memory" and gives `start_addr` no
type. 6.12 prohibits "Real index expressions of bit-selects or part-selects of vectors", which names
neither an array nor a system task's argument. 7.8.4 makes the implicit cast of an associative
array's index "from a real or shortreal data type" illegal. 6.12.1 has a real converted wherever it
is "assigned to an integer".

Lyra takes such an address, a start or a finish, as the integer it rounds to, converted as to a
`longint`: a repeat loop takes a real count by the same rounding. An associative array is no
exception, since 7.8.4 speaks of the index a select writes, and the task's argument is already an
integer when it is used as one. The four text tasks take a real; `$fread` does not, since the front
end asks for an integral start and count there.

#### What a port dump writes for a port naming part of a vector

```systemverilog
module Child(input .a(v[0]));   // an entry of one bit, or all of v?
  logic [2:0] v;
endmodule
```

21.7.4.2 gives the size of an entry as "the number of bits in the port", and this port has one.
21.7.4.1 says of the same file: "The extended VCD format does not support a mechanism to dump part
of a vector. For example, bits 8 to 15 ([8:15]) of a 16-bit vector cannot be dumped in VCD file;
instead, the entire vector ([0:15]) has to be dumped."

Lyra writes the entire vector, `[2:0]`, under the port's name, or the vector's own where the port
has none. A call names instances and never a vector, so a port naming part of one is the only thing
the second sentence can speak of here. The size and the value of the entry are then both the entire
vector's.

#### The size a port dump gives a port whose type writes no range

```systemverilog
module Child(input int i);   // `$var port 1` or `$var port [31:0]`?
endmodule
```

21.7.4.2: "If no vector_index is found, the port is considered scalar (1-bit wide)", and nothing in
`int i` writes an index. The same clause gives the size as "the number of bits in the port", and
says "If the port is a bus, the actual index is printed". A type with a predefined width matches a
packed array type with a single `[n-1:0]` dimension (7.4.1), so `int i` is `bit signed [31:0] i`
written another way.

Lyra writes `[31:0]`, and in the same way the range of the bits of a packed structure or a packed
union (7.2.1, 7.3.1). The entry's value has a character for each of the 32 bits, which a reader told
that the port is one bit wide cannot place. A port of one bit keeps the size 1, and so does a real.

#### Which operation `$ferror` reports on

```systemverilog
fd = $fopen("missing/file.txt", "r");   // 0
code = $ferror(0, text);                // the opening's error?
$fwrite(out, "x");                      // refused
$display("between");
code = $ferror(out, text);              // still the refused write?
code = $ferror(out, text);              // and again?
```

21.3.7: "A string description of the type of error encountered by the most recent file I/O operation
is written into the variable str ... If the most recent operation did not result in an error, then
the value returned shall be zero". 21.3.1 sends a failed `$fopen` to `$ferror` "to determine the
cause of the most recent error", though the only descriptor it hands back is 0. Neither clause says
whether "most recent" is counted over every file or over the descriptor `$ferror` is given, nor
whether `$ferror` is itself an operation.

Lyra counts over the descriptor: `$ferror(fd, str)` answers the most recent operation given that
descriptor's value, so the `$display` above changes nothing, and a failed opening, which answers 0,
is answered by `$ferror(0, str)`. Counted over every file, any output between a failure and the
question would answer it, `$display` included, and the descriptor argument would mean nothing.
`$ferror` asks and is no operation, so asking twice answers the same, as C's `ferror` leaves a
stream's error indicator as it found it.

#### An array query returning an index of an associative dimension

```systemverilog
int wide[longint];
int unsigned_keys[bit [31:0]];
initial begin
  wide[64'sh1_0000_0000] = 1;
  $display($low(wide));               // the index, or the index cut to 32 bits?
  $display($right(unsigned_keys));    // 32'hFFFF_FFFF, or -1?
end
```

20.7 says "The return type is integer". Over an associative dimension it has `$low` return the
lowest currently allocated index value, or 'x where none is allocated, `$high` the largest, and
`$right` the highest possible index value. An integer holds every index of a signed index type of up
to 32 bits and of an unsigned one of up to 31, and there the two sentences agree. Of a wider index
type, or an unsigned 32-bit one, the integer cannot hold every index, so the type and the value the
clause gives cannot both be had.

The front end types `$left`, `$right`, `$low` and `$high` of an associative dimension at its index
type forced to 4-state, whatever the index's width, and of an array whose dimension the program
computes at that type where the index is wider than 32 bits. Every other array query is `integer`,
as the clause says. Of a wide index this keeps both the index's value and the 'x of an array holding
none. Of a narrow one it departs from the clause where the clause is not torn: `$bits($high(a))` of
a `bit [3:0]` index is 4 where `integer` gives 32, and the answer takes part in an expression at
that width. Its author keeps this so that `a[$low(a)]` indexes the array with no conversion, having
been offered `integer` wherever that holds every index, so Lyra carries out its typing (consequence
5). A 2-state enumeration index has no 4-state form, and answers the 4-state vector of its base
type.

#### A method returning elements of an array with a wildcard index

```systemverilog
int a[*];
int found[$];
initial begin
  a[4] = 7;
  found = a.find with (item > 5);   // '{7}, or an error?
end
```

7.8.1: "Associative arrays that specify a wildcard index type shall not be used in a foreach loop
(see 12.7.3) or with an array manipulation method (see 7.12) that returns an index value or array of
values." Read as an array of any values, the last words leave out every method returning a queue,
`find` among them. Read as an array of index values, as the words before them suggest, they leave
out `find_index` and its like. What the clause keeps out is an index, which has no one type under a
wildcard, and an element has one.

Lyra takes the second reading, as the front end does: `find`, `min`, `max`, `unique` and `map` run,
and a method returning indices is refused, as is `item.index`, whose type is the index's.

#### The end event of a block left by `return`, `break` or `continue`

```systemverilog
task automatic t(bit early);
  begin : body
    if (early) return;
    $display("ran on");
  end
endtask
covergroup cg @@(end t.body);
  ...
endgroup
```

19.3: an end block event "shall be triggered immediately after the corresponding block, task,
function, or method executes its last statement", and is not triggered "if the block, task,
function, or method is disabled". A `return`, a `break` or a `continue` that leaves the block is
neither its textually last statement nor a `disable`, and the clause says nothing of it.

Lyra takes the jump as the last statement the block executes, so the block ends there and the event
samples. Only a `disable` is named as leaving a block without ending it, and a jump out of a block
completes the block for every other purpose.

#### What a `disable` inside an exported function does to the import that called it

```systemverilog
import "DPI-C" context function int ask();   // calls answer()
export "DPI-C" function answer;
function int answer();
  disable holder;
  return 1;
endfunction
initial begin : holder
  void'(ask());
  $display("ran on");
end
```

9.6.2: "In cases where a disable statement within a function disables a block or a task that called
the function, the behavior is undefined." 35.9 has an imported function, too, return due to a
disable, having called `svAckDisabledState` first, and has an import enter the disabled state only
as an exported subroutine it called returns. An imported function calls no exported task (35.8), so
only a function running under it can have disabled it.

Lyra carries the disable out as one a task makes. `answer` runs no further, the import is in the
disabled state and owes the acknowledgment, and `holder` ends where the import's call returns. The
reading that gives 9.6.2's case no meaning would leave 35.9's rule for functions nothing to apply
to.

#### What the C queries answer of a dimension whose arrays differ in size

```systemverilog
import "DPI-C" function int high_of(input int v[][]);
// int high_of(const svOpenArrayHandle h) { return svHigh(h, 2); }
int rows[][] = '{'{1}, '{2, 3, 4}};
```

Each subarray is sized on its own (LRM 7.5), and an unsized dimension takes an actual of any size
(35.5.6.1). The queries of Annex H.12.2 take a dimension and no index, and "use the same semantics"
as the array queries, where asking a dimension past the first for a range "shall be an error if the
dimension indicated by n is a variable-sized dimension" (20.7.1). The annex does not say what the C
function answers.

Lyra answers the longest subarray's, 2 here, so a loop from the low bound to the high one reaches
every element, and an access past the end of a shorter subarray answers as any index outside the
array does.

#### What the C queries answer of a dimension an open array does not have

```systemverilog
import "DPI-C" function int high_of(input int v[]);
// int high_of(const svOpenArrayHandle h) { return svHigh(h, 2); }
```

Annex H.12.2: the query functions "use the same semantics" as the array queries, and 20.7 has those
return `'x` for a dimension out of range. A C `int` has no `x`, and the annex does not say what is
returned instead.

Lyra answers as for a dimension holding no element, which 20.7 gives an empty dynamic array: left 0,
right -1, low 0, high -1, increment -1 and size 0. A loop from the low bound to the high one then
runs no times.

#### Which way a dimension of equal bounds runs

```systemverilog
parameter W = 1;
logic [W-1:0] v;        // [0:0]
v[i +: 2] = 2'b01;      // i is 0
```

A part-select written `+:` counts from its base toward the most significant end of a descending
vector and toward the least significant end of an ascending one (11.5.1), and one partly out of
range writes only the bits in range, so which bit of the value reaches `v[0]` depends on which way
`[0:0]` runs. The one text that says is 20.7, where `$increment` is 1, a descending dimension's
answer, where the left bound is greater than or equal to the right one.

Lyra reads every fixed-size dimension of equal bounds as descending, packed and unpacked, so `v` is
1 above, as bit 0 of a `v` of any other `W` is. For an unpacked array the standard does not say what
a slice partly out of range holds at all; Lyra puts the elements the array has where the slice's
indices name them.

#### When the right-hand side of an intra-assignment delay is read

```systemverilog
int a = 5;
function automatic int delay(); a = 99; return 2; endfunction
initial b = #(delay()) a;   // 5, or 99?
```

9.4.5: the right-hand side is evaluated "before the delay". Whether that means before the delay
expression is evaluated or only before the time it names elapses the standard does not say, and
Table 9-3 shows only constant delays.

Lyra reads the right-hand side first, and for a nonblocking assignment the left-hand side's index as
well, then evaluates the delay expression, so a delay expression that writes what the statement
reads reaches neither; `b` above is 5.

#### When a `with` range in a nonblocking stream target is evaluated

```systemverilog
int n = 1;
int f[4];
initial {>> {n, f with [0 +: n]}} <= {32'd2, 32'd10, 32'd11};   // f[0] alone, or f[0] and f[1]?
```

11.4.14.4: "The expression within the with is evaluated immediately before its corresponding array
is streamed (i.e., packed or unpacked). Thus, the expression can refer to data that are unpacked by
the same operator but before the array." 10.4.2: "If the variable_lvalue requires an evaluation,
such as an index expression, class handle, or virtual interface reference, it shall be evaluated at
the same time as the expression on the right-hand side." A nonblocking assignment unpacks when its
update lands, so the two clauses name different moments, and neither names the other.

Lyra takes the range as an evaluation the target requires, made with the right-hand side, as every
other one is; the order 11.4.14.4 states follows from unpacking at once, which a nonblocking
assignment does not do. `n` above is read as 1, and `f[0]` alone takes a value. Write the range from
values the statement has when it is reached, or use a blocking assignment.

#### What `%l` prints for text no module instance contains

```systemverilog
package p;
  function void where(); $display("%l"); endfunction
endpackage
function void top_level(); $display("%l"); endfunction   // in the compilation-unit scope
```

33.7: "%l or %L shall print out the library.cell binding information for the module instance
containing the display (or other textual output) command." Text in a package or in the
compilation-unit scope has no module instance containing it. 33.2.1 lists a package among the design
elements that are cells, and the compilation-unit scope is none.

Lyra prints the library and the scope the text is declared in, as `library.package` for a package,
which is its cell, and `library.$unit` for the compilation-unit scope, so `%l` names where the text
came from wherever it is written.

#### A series of `&&&` clauses that reaches an unknown clause

```systemverilog
logic u = 1'bx;
initial if (1'b1 &&& u &&& f()) ...   // is f called, and is the predicate false or unknown?
```

12.6.2: "The clauses represent a sequential conjunction from left to right (i.e., if any clause
fails, the remaining clauses are not evaluated) and all of them shall succeed for the predicate to
be true." Whether an unknown clause fails, ending the series, or leaves it open, the clause does not
say.

Lyra takes the series as one predicate whose answer is that of its first clause that is not true, so
a series that reaches an unknown clause is unknown and evaluates no clause after it. An `if` does
not take an unknown predicate, and a conditional operator answers one by combining both expressions
(11.4.11). This is the reading the front end's constant evaluation takes, so the expression means
the same at elaboration and at run time.

#### What a strobed write's arguments run on

```systemverilog
function automatic int f();
  process p = process::self();   // null?
  later <= 1;                     // allowed?
  return $urandom;                // from which generator?
endfunction
initial $strobe("%0d", f());
```

21.2.2 evaluates the arguments "at the end of the current simulation time", after every event of the
time step, and names no thread that evaluates them. 18.14.1 says what code with "no active thread"
draws from only for a static initializer. 13.4.4 lets a function schedule past its return only on a
thread an initial or always procedure created.

Lyra runs them on no thread, as a static initializer's code runs, and so runs every deferred body
that evaluates what the source wrote -- a tick of a concurrent assertion in procedural code, the
settling of a clocking block's output at the end of a pass, a covergroup sampled under `strobe`, a
past value recorded as its tick's step ends. `process::self()` answers null, `disable fork` ends
nothing, and the nonblocking assignment above is the design's error at its line (13.4.4). A tick of
any other concurrent assertion and a clocking block's sample are evaluated by what waits for their
clock, and `process::self()` answers that (9.7). A draw comes from a generator what called the task
-- a process, a static initializer, another such body -- handed over, made from its state and how
many it has handed over without stepping it, so its own draws are the same however many strobes it
makes (18.14), and the value does not depend on the order the processes of the time step ran in
(18.14.2). An object made there is seeded by the next split of that generator, not by the
initialization RNG 18.14.1 names for an object a static initializer makes, since that RNG split as
such bodies run would depend on the same order.

#### A report made once the regions it matures in have passed

```systemverilog
function automatic int f(int v);
  unique case (v) 0: return 1; endcase   // a violation: reported, and when?
  assert #0 (v == 0);                     // matures in Observed, acts in Reactive
  return v;
endfunction
initial $strobe("%0d", f(2));
```

12.4.2.1 defers a violation report "until the Observed region of the current time step", and 16.4.1
matures an observed deferred assertion in the Observed region and runs its action in the Reactive
region. A function a strobed write's argument calls runs in the Postponed region, after both, and
4.4.2.9 lets nothing be scheduled into an earlier region of the slot; a final procedure runs once
the simulation is over, when no region runs at all (9.2.3).

Lyra matures the violation report in the Postponed region, at the time it was made: no process can
reach a flush point that would discard it, and the active set can glitch no more, so it is the
report the Observed region would have issued. An observed deferred assertion reached there is the
design's error at its line, since its action is a call written for the Reactive region and may do
what the Postponed region forbids. A final deferred assertion matures and acts in the Postponed
region it is reached in, as 16.4.1 schedules its action. In a final procedure a violation report and
a final deferred assertion mature, and act, as they are made, and an observed deferred assertion is
refused as in the Postponed region.

#### A past value of an automatic variable before the ticks it reaches exist

```systemverilog
always @(posedge clk)
  for (int i = 0; i < 4; i++)
    r[i] <= $past(b[i]);   // at the first tick: b's default at index i, or at index 0?
```

16.9.3 says "If there do not exist k strictly prior time steps in which the event ev iff expression2
occurred, then the value returned from the `$past` function is the default sampled value of
expression1", and 16.5.1 defines that default "recursively by evaluating the expression using the
default sampled values of its component subexpressions and variables", where "the default sampled
value of any other variable or net is the default value of the corresponding type" -- so `i`, read
that way, is 0. 16.5.1 also says "When a past or a future value of an automatic variable is
referenced by a sampled value function, the current value of the automatic variable is taken
instead", and the same of a constant cast, with no exception for a tick that has not happened. Each
sentence reads as the whole answer, and neither names the other. Annex F.6.2 repeats the first, "The
initial value of any other variable or signal is the default value of the corresponding type", and
says nothing of an automatic variable.

Lyra reads an automatic variable, a constant cast and a value a procedural assertion saved as they
are now at every tick, the first included: before the ticks a read reaches, each static variable the
operand reads answers its default sampled value and the rest of the operand, each call in it
included, is evaluated where the read stands. It is one rule for every tick, where the other reading
switches the meaning of `i` at the first one, and it is the only reading under which the clause's
own loop example answers bit `i` of `b` at every tick.

#### A weak `nexttime` at the last tick of a finished trace

```systemverilog
assert property (@(posedge clk) nexttime strong(b));  // the run ends after this tick
```

16.12.10 says the weak nexttime property "evaluates to true if, and only if, either the
property_expr evaluates to true beginning at the next clock tick or there is no further clock tick".
It says the strong one does "if, and only if, there exists a next clock tick". F.5.3.1 defines the
same satisfaction on a finite trace as "w |= (nexttime P) iff either |w| = 0 or w^{1..} |= P". At
the last letter that hands P the empty word, where `strong(b)` fails and `weak(b)` holds. The
strength of the `nexttime` then takes no part, and `s_nexttime weak(b)` passes at a tick with no
tick after it.

Lyra reads both as 16.12.10 does. At the last tick of a finished trace a weak `nexttime` holds and a
strong one fails, whatever its operand. That is the annex's formula with |w| <= 1 in place of |w|
= 0.

#### An unpacked union in a net driven through two of its members

```systemverilog
typedef union { logic [3:0] narrow; logic [15:0] wide; } overlay_t;
wire overlay_t u;
assign u.narrow = a;
assign u.wide[15:8] = c;
```

6.7.1 b) admits "A fixed-size unpacked array or unpacked structure or union" as a net's data type,
and 6.6.7 resolves a net bit by bit. 7.3: "A union is a data type that represents a single piece of
storage that can be accessed using one of the named member data types. Only one of the data types in
the union can be used at a time. By default, a union is unpacked, meaning there is no required
representation for how members of the union are stored." 7.3.2 lets a union be "updated using a
value of one member type and read as a value of another member type" and says nothing of what that
read answers. Each driver is a legal continuous assignment to part of a net, so the text is allowed,
and which bits two drivers through two members resolve against each other is the representation 7.3
leaves to the tool.

Lyra holds an unpacked union as the bits of its widest member, 4-state where any member has a
4-state bit, with every member a view of them from the first position, numbered as a procedural
continuous assignment numbers a value's positions (10.6.2): an integral value's bits from its least
significant, a real's IEEE 754 bits, a structure's and an array's parts in turn. That is how 7.3.1
lays out a packed union and how 6.7.1 makes a net of 4-state bits, so a net of one resolves those
bits as any net does: above, `narrow` and `wide` meet at bits 3:0, `wide[15:8]` drives bits 15:8 on
its own, and bits 7:4 have no driver. A whole union value drives every bit, and a read of any member
answers what its bits resolved to. A variable of the type is held the same way, so nothing about the
union changes with where it is declared.

#### Drivers of ambiguous strength meeting on a net

```systemverilog
wire w, v;
assign (supply0, supply1) w = 1'b0;
assign (supply0, supply1) w = 1'b0;
assign (supply0, supply1) w = 1'b1;   // x, or 0?
assign (weak0, strong1) v = 1'bx;     // weak0 through strong1
assign (pull0, pull1) v = 1'b1;       // 1
```

28.12.2 makes two signals of equal strength and opposite value "a value x, along with the strength
levels of both signals and all the smaller strength levels", and 28.12.3 b) removes from an
ambiguous signal "The strength levels ... that are smaller than or equal to the strength level of
the unambiguous signal". Taken as an operation on two signals, those rules answer `w` by the order
its drivers are combined in: the two 0s first and then the 1 is an x, the 1 with one 0 first and
then the other 0 is a 0. No clause gives the order. 6.6.1 has "Logical conflicts from multiple
sources of the same strength on a wire or a tri net" give an x, which decides `w` for three drivers
at once but not a driver of a range of strengths, and its Table 6-2 makes a 1 and an x of one
strength an x where rule b makes it the 1. 28.12.4 states the one reading that needs no order, for
wired nets: "consider the results of all combinations of each of the strength levels in the first
signal with each of the strength levels in the second signal".

Lyra resolves every net type by that reading: each signal is every level it occupies, the pairs
resolve as 28.12.1 and 28.12.2 resolve signals of one strength -- a tie of opposite values is an x
across both on a wire and the table's value on a wired net -- and a position shows the range the
results span. `w` is an x; `v` meeting a `pull1` is a 1. For drivers each giving both values at one
strength this is the strongest-level-first resolution 28.12.1 describes, so it changes no design
that writes no differing strengths. `net_resolution.md` derives it.

#### A net port and the nets it connects

```systemverilog
module Child (output wire o);
  assign (weak0, weak1) o = 1'b1;
endmodule
module Top;
  wire w;
  Child c (.o(w));
  assign w = 1'b0;   // 0, or x?
endmodule
```

23.3.3 makes an input or an output port a continuous assignment from source to sink, which carries
the child's weak 1 to `w` at strong strength, where it meets the strong 0 and gives an x. 23.3.3.7
says of nets connected through a port that "It is permissible to merge the dominating and dominated
nets into a single net", which makes `o` and `w` one net, where the weak 1 meets the strong 0 and
`w` is a 0. 23.3.3.1 lets a port "declared as input (output) but used as an output (input) or inout"
be coerced to inout, "If not coerced to inout, a warning shall be issued", and the front end warns
that it coerced `o`. Both answers are allowed, and so is either for a port used only in its declared
direction, where they differ in what a force by one name reaches (10.6.2).

Lyra merges every input or output port whose two sides are nets position for position: the port is a
net in the child and the connection a net, each a whole net, a constant select of one, or a
concatenation or an assignment pattern of those, the two cover equally many positions, every net on
both sides states the same net type, as Table 23-1 tells them apart, a `trireg` storing at the same
charge (6.6.4), and a net type resolves what each holds (6.7.1). `w` is a 0, a driver on either side
reaches both names, and a force by either name is a force of the one net. A port connected to a
variable or another expression, or to a net of another width, is the continuous assignment 23.3.3
states, its narrower side extended or truncated as an assignment is. So is a port joining nets of
different net types, which 23.3.3.7 would merge into the dominating type, and a port whose value no
net type resolves, such as an `input real` with no port kind, which is a net of one driver (6.6.7).
A port merges whole or not at all, so an ANSI header's `input .p({n, v})` that joins a net with a
variable is such an assignment to both, where a non-ANSI header makes each name a port of its own
and `n` alone merges; leaving the nets apart is the other answer the clause allows.
`net_resolution.md` says what being one net means.

#### An interface port connected through a port of another instance

```systemverilog
interface Carrier (Leaf held);
endinterface
module Top;
  Leaf leaf();
  Carrier carrier(leaf);
  Reader reader(carrier.held);   // `leaf`, or an error?
endmodule
```

23.3.3.4 has an interface port "always be connected to an interface instance or a higher level
interface port", and 25.3 has a hierarchical actual "refer to an interface instance". `held` is a
port, and of an instance beside the reader, so it is no higher level port. What it stands for is an
interface instance, and neither clause says whether a name that ends in a port refers to the port or
to that instance.

Lyra connects `leaf`, as a name that goes on past `held` reaches a member of `leaf` (23.6). The
other reading refuses a text of one meaning. No order is asked of whoever writes it: a connection is
made when it is first asked for, so `carrier` may stand after `reader`.

#### A `shortreal` operation whose value a `real` takes

```systemverilog
shortreal a = 1.0 + 1.0 / 8192.0;
real direct = a * a;        // 1.000244140625, or 1.0002441555261612?
shortreal product = a * a;
real staged = product;      // 1.000244140625 on every reading
```

The exact product is `1 + 2^-12 + 2^-26`, whose last term the narrower format does not hold. 11.3.1
gives an operation over `shortreal` operands a `shortreal` result, and 11.8.1 says "Expression type
depends only on the operands. It does not depend on the left-hand side". 11.6 sizes an expression
"by the operands and the context", the left-hand side of an assignment included, and 11.8.2
propagates "the type and size of the expression ... back down to the context-determined operands".
No clause says whether `real` against `shortreal` is a difference of type, which 11.8.1 settles one
way, or of size, which 11.6 settles the other, and Table 11-21 has no entry for the real family. The
front end's author agreed the standard does not settle it (slang #1976).

Lyra carries out an operation over `shortreal` operands in the format of the assignment it stands
in, so `direct` above is the wider value. The front end hands the expression over typed that way,
each operand under a conversion to `real`, the same shape it gives `real * int`, where 11.8.2
requires the conversions on every reading; a lowering cannot tell the two apart, and the front end
folds a constant expression by the same reading, so the other one would give one expression a
meaning folded and another run. A design that needs the narrower product writes it into a
`shortreal` first, which every reading rounds.

#### A `default` in a `unique` or `priority` case statement

```systemverilog
unique case (sel)
  2'b00: y = a;
  2'b01: y = b;
  default: y = '0;
endcase                       // a report where sel is 2'b10, or none?
```

A qualifier asserts two independent things: uniqueness, that at most one item matches, and totality,
that at least one does (12.4.2, 12.5.3). 12.4.2 says a violation report "shall be issued if no
condition matches unless there is an explicit `else`". 12.5.3 says one is issued "if no `case_item`
matches" and has no matching sentence for `default`, and 12.5 says a `default` "is ignored during
this linear search", which read alone suggests a `default` does not match and so does not suppress.

Lyra reads a `default` as discharging totality, as an `else` does, and leaves uniqueness as it is:
two items that both match are still two. Syntax 12-3 makes `default` a `case_item`, so a statement
holding one always selects a `case_item`; 12.5.3's own note offers the qualifier and a `default` as
two ways "to trap unexpected case values", which is advice only if writing the `default` settles the
matter; and 12.5.3.1 sends the case form's reports to 12.4.2.1 as "identical", so rewriting a
statement from one form into the other changes nothing it reports. A statement whose qualifier is
left asserting nothing -- `priority` with a `default`, say -- is then evaluated as the unqualified
statement is, stopping at the first match.

#### A value of the other numeric kind under a conversion

```systemverilog
int n = 12;
real r = 2.5;
$display("%0.2f", n);     // 12.00
$display("%0d %h", r, r); // 3 0000000000000003
$displayh(r);             // 2.500000
```

21.2.1.1 says the integer conversions "may be used with any of the SystemVerilog integral data
types", and Table 21-2 says `%e`, `%f` and `%g` "are used with real numbers". Neither says what a
value of the other kind prints as, and neither forbids it. Of an argument no format specification
takes, 21.2.1.1 says it "is displayed using the default decimal format", hexadecimal in `$displayh`,
which names the digits of an integral value and says nothing of a real.

Lyra converts the value to the kind its conversion writes, as the language converts between the two
(6.12.1): an integral value to the real nearest it, its unknown and high-impedance bits read as
zero, and a real to the nearest integer, a tie rounded away from zero, held in 64 signed bits for a
`real` and 32 for a `shortreal`, the bits each occupies. A real given no format is written as `%f`
writes it, in every display task. The front end evaluates a constant call by these rules, so any
other reading would give one call one text folded and another run. A real under `%s` in a format
string the program computes has no reading, 21.2.1.7 reading 8-bit codes and no conversion making a
string of a real (6.16), and ends the run with an error. So does a real under `%u` or `%z`, whose
binary data 21.2.1.1 defines for a packed value, an unpacked structure and an unpacked union alone,
and which the front end refuses in a format string it can read.

#### What `%v` prints for an operand that is no scalar net

```systemverilog
wire (weak0, weak1) w = 1'b1;
wire (weak0, weak1) [1:0] bits = 2'b10;
logic v = 1'b0;
$display("%v", w);          // We1
$display("%v", v);          // a variable has no driver
$display("%v", bits);       // two scalars
$display("%v", bits[5]);    // no bit of the net
force w = 1'b0;
$display("%v", w);          // the net's drivers did not give this 0
```

21.2.1.4 gives `%v` "the strength of scalar nets" and says nothing of any other operand. Lyra writes
a value that no net holds, a variable's or an expression's, as a strong driver would give it. That
is how VPI reads one: "If the object is a reg or variable, the strength will always be returned as
strong" (38.15). A z is `HiZ`, since no strength gives one (28.11). A value sampled from a net
(16.5.1) is a value like these.

An operand of several bits is written bit by bit, the most significant first and a space between
two, each as the scalar it is. A select that names no bit reads x (11.5.1), and no net gives that x,
so it is `StX`. A force overrides the net's drivers and 10.6.2 states no strength for it, so a
forced net is strong until it is released.

A string and a real hold no scalar, and `%v` of one ends the run with an error where the program
computes the format string. The front end refuses it in a format string it can read.

#### What `%s` prints for a zero byte

```systemverilog
bit [8*4:1] s = "ab";              // 32'h0000_6162
$display("[%s]", s);               // [ab]
$fwrite(fd, "[%s]", 16'h4100);     // [A, the character whose code is 0, ]
byte b[0:3] = "ab";                // '{"a", "b", 0, 0}
$fwrite(fd, "[%s]", b);            // [ab, two characters whose code is 0, ]
```

21.2.1.7 reads the argument as a sequence of 8-bit codes, "right-justified so that the rightmost bit
of the value is the LSB of the last character", and says "leading zeros are never printed"; the
example in 11.10 shows a 14-character vector holding "Hello world" printed with nothing before it.
Of a zero byte after the first nonzero one the clause says nothing more, and a C string would end
there.

Lyra prints nothing for each leading zero byte, as the clause says, and every byte after the first
nonzero one as the character of its code, a zero one included, since the clause makes each byte a
character and excepts only the leading zeros. What the text is written to then decides what becomes
of that character: a file and an integral variable hold it, and a string drops it (6.16, 21.3.3). A
value whose every byte is zero prints nothing. Of an unknown or high-impedance bit 21.2.1.3 says
nothing under `%s`; it reads as the zero a 2-state reading of it gives (6.11.2), and the other bits
of its byte as they are.

An unpacked array of bytes of any kind reads under `%s`, and with no format at all (21.2.1.1), as
its elements' codes "from left bound to right bound" (21.2.1.7), and Lyra prints it as a packed
value holding the same codes prints, so the zero elements a shorter string literal leaves at its
right are written as they are.

#### What `%p` prints for a container holding nothing, and where its spaces go

```systemverilog
int d[];
int q[$] = '{1, 2};
$display("%p", d);    // '{}, though no assignment pattern is empty
$display("%p", q);    // '{1, 2}
$display("%0p", q);   // shorter, or the same?
```

21.2.1.6 asks for "a legal interpretation of the assignment pattern syntax (see 10.9)", leaves "the
use of white space" implementation dependent, and makes `%0p` "a shorter, implementation-specific
form". Syntax 10-5 gives every assignment pattern at least one expression, so a container holding no
element has no legal pattern; the empty text the language has, `{}`, is an unpacked array
concatenation (10.10), not an assignment pattern.

Lyra prints a container holding nothing as `'{}`, the brackets every pattern of its type has around
nothing, so a value's text has one shape at every size. It separates the parts by a comma and one
space, puts no space inside the brackets, writes a structure's member as `name:value` and an
associative array's entry as `index:value`, and prints `%0p` exactly as `%p`: the clause lets a tool
shorten the text and asks nothing of the shorter form, so one text serves both. A case may claim the
parts and their order, never the white space, which another tool places as it likes.

#### A field width on a scan's `%c`

```systemverilog
byte c;
string rest;
initial void'($sscanf("abc", "%3c%s", c, rest)); // c = "a", rest = "bc"
```

21.3.4.3 makes the width "an optional numerical maximum field width", and `%c` "matches a single
character, whose 8-bit ASCII value is returned". It does not say what a width above one asks of
`%c`; C's `scanf` reads exactly that many characters, into an array.

Lyra reads the width as the bound it is on every other field, so `%c` reads one character at any
width and the next conversion reads from the character after it. One character is what the clause
says `%c` returns, and an integral variable has no room for more.

#### A scan's conversion letter in upper case, and a field width on `%m`

```systemverilog
real r;
string where;
initial void'($sscanf("2.5", "%F%3m", r, where)); // returns 1: r = 2.5, where = "Top"
```

21.3.4.3 names an upper-case letter for `%h`, `%d`, `%o`, `%b`, `%c`, `%u`, `%z` and `%s` ("%h (or
%H)", "%s (or %S)"), and for no other, and "if an invalid conversion character follows the %, the
results of the operation are implementation dependent". The width is "an optional numerical maximum
field width" of an input field, and `%m` "does not read data from the input".

Lyra reads every conversion letter in either case, as the display tasks write each one (21.2.1). It
reads a width on `%m` as the maximum it is on every field: `%m` reads no characters, so any width
holds it.

#### Whether a scan counts its `%m`

```systemverilog
string where;
int value;
initial begin
  void'($sscanf("42", "%m %d", where, value)); // returns 1
  void'($sscanf("", "%m%d", where, value));    // returns -1, where = "Top"
end
```

21.3.4.3 returns "the number of successfully matched and assigned input items", and EOF "if the
input ends before the first matching failure or conversion"; `%m` "does not read data from the
input" and writes the hierarchical name. Whether an output written from no input item is counted the
clause does not say.

Lyra counts no `%m`, as C counts no `%n`, the one conversion of its `scanf` that reads no input
either (C17 7.21.6.2): an input item is something read from the input. For the same reason a `%m` is
not the first conversion the input can end before, and the output it wrote keeps the name.

#### What a scan's `%u` and `%z` read, and what they write above a narrower value

```systemverilog
bit [31:0] w;
bit [11:0] narrow;
initial void'($sscanf(" ABCDEFG", "%u%u", w, narrow)); // 32'h43424120 on a little-endian machine
```

21.3.4.3: `%u` "shall transfer sufficient data from the input to fill the target variable", in "the
native endian format of the underlying system", and the same for `%z` with the 4-value form.
21.2.1.1 writes both "in units of 32 bits with the word containing the LSB written first". The scan
clause also says "for all descriptors except the character c, white space leading an input field is
ignored", and does not say what bits of a unit above a narrower value hold, written or read.

Lyra reads `%u` and `%z` as the unformatted form 21.2.1.1 writes: as many whole units as the
variable's width needs, the least significant first, each byte as it stands. Binary data has no
field of characters, and a byte that reads as white space is as much a part of a value as any other,
so none is skipped. Writing, the bits of a unit above a value or a member narrower than its units
are zeros, as the bits above a value's width read in every other conversion, whatever its
signedness; reading, those bits fall outside the variable.

#### `%u` and `%z` of a tagged union holding a member other than its first

```systemverilog
typedef union tagged { bit [31:0] first; bit [63:0] second; } choice;
choice c = tagged second 64'h1;
initial $display("%u", c); // ends the run with an error
```

21.2.1.1 writes an unpacked union "as though the operation were performed on the first member in
declaration order". 11.9: reading a member of a tagged union the tag does not name "results in a
run-time error". The first clause does not say whether it applies to a tagged union, whose members
are not overlaid, or which member is read where the tag names another.

Lyra reads 21.2.1.1 for a tagged union as for any union, as a read of the first member, so where the
tag names it the union writes as that member, and where it names another the read is the
inconsistent one 11.9 describes and ends the run with an error where the call is written. `%p`
prints whichever member the tag names, as its pattern does (21.2.1.6).

#### A zero character in text a format writes into a string

```systemverilog
string s;
bit [31:0] v;
initial begin
  $sformat(s, "%c%c%c", 8'h41, 8'h00, 8'h42); // "AB"
  s = $sformatf("%u", 32'h0041_0042);         // two characters, the zero bytes dropped
  $sformat(v, "%c%c", 8'h41, 8'h00);          // 32'h0000_4100
  $sformat(v, "x\0y");                        // 32'h0078_0079
end
```

21.3.3: "The variable output_var is assigned using the string literal assignment to variable rules",
and `$sformatf` passes "the string result" back as its value. `%c` of zero, `%u` and `%z` of a value
holding a zero byte, and a `\0` written in a literal format write a NUL. 6.16: "A string variable
shall not contain the special character "\0"", and a string literal assigned to one has every "\0"
"ignored (i.e., removed from the string)". What the formatted text is before it reaches a variable
the clauses do not say.

Lyra keeps every byte a format writes until the text reaches its destination: a file receives the
NUL, and so does an integral or byte-array output of `$sformat`, as the string literal rules give
it. A string, either the output of `$sformat` or what `$sformatf` returns, is the string literal's
text with every NUL removed, as 6.16 asks of every string value. Binary data meant to survive the
trip goes to a file or to an integral variable.

#### A zero byte a read of a file puts into a string

```systemverilog
string word, letter, line;
int n;
initial void'($fscanf(fd, "%s %c", word, letter)); // a file holding "A", a zero byte, "B " and a
                                                    // zero byte: word = "AB", letter = ""
initial n = $fgets(line, fd);                       // a line "a", a zero byte, "b": n = 4,
                                                    // line = "ab\n"
```

21.3.4.3(a) counts a null character as white space under `$sscanf` alone, so under `$fscanf` it is
part of a field, and `%c` returns any character's "8-bit ASCII value". 21.3.4.2 has `$fgets` read
characters until "a newline character is read and transferred to str", and return "the number of
characters read". 6.16: "A string variable shall not contain the special character "\0"". What a
string output then holds the clauses do not say.

Lyra drops the NUL and keeps the rest, as a string literal assigned to a string variable drops every
"\0" and a cast of an integral value to a string drops every zero byte (6.16). An integral output
and an unpacked array of bytes keep the byte. What `$fgets` returns counts the characters it read
from the file, the NUL among them, so it can exceed the length of the string it wrote.

#### The zero bytes of a variable read as a format, or as the text `$sscanf` reads

```systemverilog
bit [31:0] f = "%d";
bit [31:0] s = "ab";
bit [23:0] g = "x\0y";
string t;
byte c;
int n;
initial begin
  void'($sscanf("7", f, n));  // n = 7
  void'($sscanf(s, "%c", c)); // c = 0
  $sformat(t, g);             // "xy"
end
```

21.3.3 and 21.3.4.3 let a format, and the text `$sscanf` reads, be "an expression of integral,
unpacked array of byte, or string data type", and say nothing of how such a value becomes
characters. 21.3.4.3(a) counts a null character as white space "for `$sscanf`", in the item on white
space in the control string. 5.9 pads an integral variable holding a shorter literal with zeros on
its left, so its value cannot tell a zero it was given from a zero that fills it. 21.3.4.3 skips
white space before every field "except the character c".

The text `$sscanf` reads is every character an integral value or an unpacked array of bytes holds.
21.3.4.3(a) gives a null character a meaning there, white space, which a source with its zeros
removed could never show, a string holding none (6.16). The zeros that fill `s` are then skipped by
every conversion but `%c`, which reads the first of them.

A format in a variable is the string a cast of the variable gives, every zero byte dropped. Kept,
the zeros that fill `f` would be characters of the format that `$fscanf` would have to match, and no
clause gives them a meaning there. A literal format keeps its `\0`, since a literal writes each of
its characters (5.9.1): white space under `$sscanf`, and under `$fscanf` an ordinary character,
which matches the next one of the file.

#### Which edge an output skew written as an edge names

```systemverilog
clocking cb @(posedge clk);
  output negedge #2 a;   // the next negedge, then 2 more
  output posedge b;      // this posedge, or the next one?
endclocking
```

14.3: "When the clocking event specifies a simple edge, instead of a number, the skew can be
specified as the specific edge of the signal", and output skews "always refer to a time after the
clock"; its example reads `output negedge` as "outputs driven on the negedge clk". 14.16 updates the
signal "at a time after that clocking event as specified by the output skew". None says which
occurrence of the edge is meant, whether an edge the clocking event itself is names that occurrence
or the next, or what a delay written after the edge counts from.

Lyra drives the signal at the first such edge of the clocking event's signal after the clocking
event the drive matures at, and where a delay follows the edge, that much later. An edge the same as
the clocking event's is therefore the next one, a cycle on: a skew "after the clock" leaves out the
occurrence the drive matures at, and a drive meant for that occurrence writes `#0`, which needs no
edge. The delay counts from the edge because the grammar writes it after the edge
(`edge_identifier [ delay_control ]`), as a skew written as a number counts from the clocking event.

#### An input skew below the time precision

```systemverilog
timeunit 1ns;
timeprecision 100ps;
clocking cb @(posedge clk);
  input #10ps x;   // as #0, or the end of a time step?
endclocking
```

A skew is "either a time literal or a constant expression that evaluates to a non-negative integer
value" (14.3), so only a time literal can state an amount below the precision; `#0.01` is forbidden,
and the front end accepts it.

14.4 samples an input "with explicit #0 skew" in the Observed region, and 14.13 samples every other
"at the Postponed region of the time step skew time units prior to the clocking event". The amount
written here is not zero, so it is no `#0` skew, as a parameter whose value is zero is; but a delay
is rounded to the precision (3.14.1), so it is no step, and the time step it names is the event's
own, whose Postponed region comes after the event. Neither sentence answers it.

Lyra samples it as `#0`, in the Observed region. Rounded, it names the event's own time step, as
`#0` does, and 14.4 samples a value of that time step in the Observed region "to avoid races".

#### A cycle delay count that is unknown or negative

```systemverilog
logic [3:0] n = 4'b1x01;
int m = -2;
##(n) a = 1;        // at once, after 9 cycles, or as ##0?
cb.v <= ##(m) 1;
```

14.11: the count "can be any SystemVerilog expression that evaluates to a non-negative integer
value". Nothing says what a value that is not one does, or makes it an error, and the front end can
refuse only a constant. Three clauses read such an amount and part over a negative one. A repeat
count that "evaluates to a negative, unknown or high-impedance value" is "treated as zero" (12.7.2),
and a repeat event control whose count is "less than or equal to zero, unknown, or high impedance"
acts "as if there is no repeat construct" (9.4.5). A delay value takes an unknown as zero and a
negative as a two's-complement unsigned number of time units (9.4.1).

Lyra takes each as a count of zero, for a procedural delay and for a synchronous drive alike. A
cycle delay waits "for the specified number of clocking block events", so it counts occurrences of
an event, as a repeat event control does, and not units of time. A count of zero is `##0`, which
14.11 defines: a procedural delay goes on at once where the event has occurred in the time step and
otherwise waits for it, and on a drive the delay has "no effect, as if it were not present", so the
drive is one that states no delay.

#### A randcase weight holding an x or z bit

```systemverilog
logic [3:0] w = 4'b1x01;
randcase
  w : x = 1;   // never taken, or weighted 9?
  1 : x = 2;
endcase
```

18.16 says "The randcase_item expressions are non-negative integral values", and computes the sum
"using standard addition semantics (maximum precision of all weights), where each summand is
unsigned". It says nothing of a weight holding an unknown bit, and two other clauses each read as
the answer. 6.11.2 keeps the known bits "When a 4-state value is automatically converted to a
2-state value", but 18.16 converts the weights to no 2-state type: each is self-determined, and
"unsigned" states their signedness, not their states. 11.4.3 makes the sum x "if any operand bit
value is the unknown value x or the high-impedance value z", and then the random number "in the
range of 0 to the sum" has no range and no item has a probability, so read that way the clause gives
the statement no meaning. Nor does the first sentence make such a weight the design's error, as
7.5.1 makes a negative `new[]` size one: 18.16 adds a weight that is negative as signed as an
unsigned value, and its own example `a - b` of two bytes can be one, so the sentence says what a
weight is taken as rather than forbidding a value.

Lyra takes such a weight as zero, so its item is never taken, and where every weight is unknown or
zero no item is. 18.16 selects item by item -- "If a branch specifies a zero weight, then that
branch is not taken" -- and wherever the standard reads an amount out of an expression to decide how
often or how long something runs, it takes an unknown amount as zero: a repeat count that "evaluates
to a negative, unknown or high-impedance value" is "treated as zero" (12.7.2), and an unknown delay
"shall be interpreted as zero delay" (9.4.1). Taking the sum as that amount instead would silence
every item, those whose weights the design states in full among them, for one weight it does not.

#### Randcase weights whose sum wraps to zero

```systemverilog
bit [7:0] half = 128;
randcase
  half : x = 1;   // 128 + 128 is 0 at 8 bits: no item, or the first?
  half : x = 2;
endcase
```

18.16 adds the weights "as unsigned values" at "maximum precision of all weights", which wraps, and
says "If all randcase_items specify zero weights, then no branch is taken". Here no weight is zero
but the sum is, and "An item's weight divided by the sum of all weights gives the probability of
taking that branch" then gives no item a probability. Read inclusively, a random number "in the
range of 0 to the sum" is 0, which the first item's running total exceeds.

Lyra takes no item. The selection is a function of the sum the clause computes, and the clause's
answer for a sum of zero is the one it gives where every weight is zero; a draw of 0 would instead
take the first item every time, a probability of one that no weight states.

#### A reference to an array element across an ordering method

```systemverilog
int a[] = '{3, 1, 2};
task automatic t(ref int x);
  a.sort();
  $display(x);                // 1, or 3?
endtask
initial t(a[0]);
```

7.12.2 says an ordering method reorders "the elements" of an array, and 13.5.2 names no ordering
method among the operations that outdate a reference to an element. Whether `x` follows the element
it was bound to or stays at position 0 the standard does not say.

Lyra keeps the slot, so `x` reads 1. A fixed-size or dynamic array removes no single element, so an
index names one slot for the array's life, and an ordering method rewrites the values its positions
hold. Each position takes its new value as an assignment of that element, so where the element is
itself a dynamic array or a queue, a reference into it is outdated, as 13.5.2 says of an assignment.
A queue removes single elements and keeps each one's identity (7.10.3), so on a queue the reference
follows its element.

#### An associative entry written again after it was removed while a reference holds it

```systemverilog
int m[string];
task automatic t(ref int x);
  m.delete("k");
  m["k"] = 7;
  $display(x);                // 7, or what the removed entry held?
endtask
initial begin m["k"] = 1; t(m["k"]); end
```

7.8.7 allocates an entry for a write to an index the array does not hold, and 13.5.2 keeps a removed
element for the call that holds a reference to it. Neither says whether the two are one entry.

Lyra makes a new one: the removed element has left the array, so the write finds no entry and makes
one, and the reference goes on naming the removed element, which still holds 1.

#### Which values a bin holds where a sign, an x or a wildcard leaves it open

```systemverilog
bit signed [2:0] p;
coverpoint p {
  bins a[] = {3'b111};                  // -1, or nothing?
  bins b[] = {[3'd2:3'd5]};             // 2, 3, -4 and -3, or 2 and 3?
  wildcard bins c[] = {[4'sb000?:2]};   // from 0, or from every value 4'sb000? matches?
}
```

19.5.7 casts a value to the coverpoint's type and keeps it where it is "equal to b under normal
comparison rules for ==". An unsigned operand makes that comparison one of bits (11.8.1), so
`3'b111` equals -1 and is kept as -1. Of a range the clause keeps "the intersection of the values in
the range and the values expressible by the effective type of e" only where some value draws a
warning, and it does not say how a value of a range between two types is compared.

Lyra reads a range value by value. Where both ends are unsigned and equal their casts, so does every
value between, no warning is due, and each is cast, which gives `b` the four values. Any other range
is one of numbers, cut to those the type holds, as the clause's own examples are. Beside a `$`, an
unsigned end that equals its cast is that cast, so `[$:3'd5]` holds -4 and -3.

A value with an x or z bit is in two clauses. 19.5.4 has a bin that is no wildcard bin count a
sample "when the sampled value has an x or z in the same bit positions", and 19.5.7 says such a
value "shall not participate in the bins values". Lyra follows 19.5.7, which is the rule for what a
bin's values are and asks for a warning by name, and leaves the value out with one.

For a wildcard bin, x and z bits are "treated as all possible 0 and 1 values prior to applying these
rules", which gives a range several first and last values. Lyra takes the range from the least value
its low end stands for to the greatest its high end does, which is every value some choice of the
bits puts in it.

The values `intersect` lists (19.6.1) are resolved by the same rules. The clause names only a bins
construct, but the two are the same `covergroup_range_list`, compared with the same coverpoint.

#### When a transition ending in a nonconsecutive repetition matches

```systemverilog
coverpoint p { bins b = (1 => 3[=1]); }   // on 1, 3, 2, 2: once, or at each 2 as well?
```

19.5.2 writes `3[=2]` as `...=>3...=>3...`, whose last dots are any transition without a 3, and
increments a bin "every time the sequence of value transitions" matches, which would count each
later value again. The same clause makes the repetition "like the goto repetition except that the
transition following the nonconsecutive repetition may occur after any number of sample points".

Lyra takes the second sentence as the rule. The two repetitions differ only in when what follows may
come, so where nothing follows they match alike, at the occurrence that completes them, and `b`
counts once.

#### What a transition names where its steps may be absent down to one value

```systemverilog
coverpoint p { bins b[] = (1 => 3[*0:1]); }   // 1 => 3, or a lone 1 as well?
```

19.5.2 makes a transition one of two successive samples or more, and "transition bin specifications
of length 0 shall be illegal", with `(0)` and `(0[*1])` as its examples. It does not say what holds
where only some of the sequences a specification stands for are that short.

Lyra keeps the others: a sequence of one value is no transition, so nothing counts, ignores or
reports it, and `b` is the one bin `1 => 3`. A specification none of whose sequences is longer
leaves its bin with none, and such a bin is "excluded from coverage" (19.5.5).

### Allowed

#### An `always_comb` writing one constant key of an associative array

```systemverilog
int by_name [string];

always_comb by_name["out"] = by_name["in"] + 1;
initial by_name["in"] = 4;
```

9.2.2.2: variables an `always_comb` assigns "shall not be assigned by any other process. ...
However, multiple assignments made to independent elements of a variable are allowed as long as
their longest static prefixes do not overlap". 11.5.3: "An indexing select is a static prefix if the
indexing select prefix is a static prefix and the select expression is a constant expression."

`by_name["out"]` and `by_name["in"]` are two static prefixes that do not overlap. The clause makes
no exception for an associative array. The front end does not yet accept it.

#### `$bits` of a member reached through an interface port

```systemverilog
interface bus_if;
  logic [11:0] data;
endinterface

module reader(bus_if b);
  wire [$bits(b.data)-1:0] copy = b.data;
endmodule
```

11.2.1: calls to the data query functions "may also be constant system function calls even when
their arguments are not constant". 20.6.2: "The `$bits` function can be used as an elaboration-time
constant when used on fixed-size data types; hence, it can be used in the declaration of other data
types, variables, or nets."

No clause forbids it. 6.20.2's ban on hierarchical names is about what a parameter is set from, and
the interface a port carries is fixed where the module is instantiated (25.3.3), so the member's
type is known at elaboration.

#### A one-bit variable at a gate's output terminal

```systemverilog
logic a, b, v;
and g1 (v, a, b);     // v follows a & b
```

10.3.2: "Variables can only be driven by one continuous assignment or by one primitive output or
module output", and 6.5 lists a gate among what may drive an element of a variable. 4.9.6 speaks of
nets alone at an output terminal, for the strength a net carries, which a variable has none of. So
the variable takes the gate's value and, as at an output port, may not be written by anything else.

## Forbidden shapes

- **A default in Lyra's policy that overrides the front end's acceptance or severity**, except where
  the standard leaves the choice to the tool. It fails the requirement that language analysis has
  one implementation: it is a second statement of the standard that nobody argues with the front
  end, and every difference between the two is a disagreement never settled where it could be.
- **A check of legality in lowering, or a refusal there phrased as a rule about the source.** It
  fails the same requirement, and the reader's: lowering reports one of the outcomes consequence 3
  lists and says which, so a reader can tell a text the language forbids from one Lyra does not
  carry out.
- **A rule accepting a forbidden text because some simulator runs it.** It fails the requirement
  that an accepted text means what the standard's rules give it: tools that take a forbidden text do
  not agree on which texts or on what they mean, so the design would mean what one tool decided.
- **A ruling whose stated reason is that a tool accepts or refuses the text.** It fails the
  requirement that a ruling is argued from the standard's text: a tool is at most a second reader of
  the clause.
- **A carried change to somebody else's design that only suits Lyra.** It fails the requirement that
  a design that is wrong is corrected where every tool following the standard benefits: the
  correction has to be one its maintainer can take.
