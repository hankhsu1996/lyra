# Place

**Definition.** An access path to storage -- a base plus a chain of projection steps -- spelled
inside the instruction that consumes it and evaluated where it is spelled.

**Contrast.** Not a [storage identity](storage-identity.md): a place locates one, and the identity a
program retains is the value the address-of operation yields. Not a [value](value.md) either -- a
place is not an operand, is not held in a local, and does not cross a control-flow edge.

**Usage notes.** Evaluating a path twice is not the same question as resolving it once, because the
base and the projections may denote something different in between; that is why nothing surviving a
bind may carry a coordinate into a container. `architecture/lir.md` owns the vocabulary -- member
and dereference steps, element, index and component steps into a part of storage, and a slice step
for bits of a packed value, of which no address is taken -- and address-of is the one operation that
turns a path into something the program can retain, never past a step into a tagged union's member,
which has no identity of its own. An untagged union's member names no storage of its own: the step
reaches the union's one storage, which every member views. In MIR a place is an expression whose
node kind names storage -- a variable, a dereference, a field step -- and it states the kind of
storage it names (`architecture/mir.md` invariant 16); MIR-to-LIR turns it into the path.

**In HIR.** A place is not yet an access path but a question asked of an expression: which part of
storage it names, read off the source as written and evaluating nothing. The answer is the
expression its selects begin from -- a name, an iteration's element, a value computed there -- and
each select on the way, whose position is the expression the source wrote rather than a value; a
static member named through a value begins from the member, and the value is kept as one still
evaluated and discarded (LRM 11.3.5). One HIR function answers it, beside its other analyses of an
expression, as rustc's analyses read a place off its typed source tree, so a lowering that has to
know which part an expression names before evaluating anything asks there rather than walking the
selects itself.
