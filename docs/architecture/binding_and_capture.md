# Binding and Capture

## Purpose

Define how a value reference inside a callable body reaches the binding it names, and how a binding
crosses a callable (closure) boundary. Every value reference names a binding **materialized in the
referrer's own body**. Reaching a binding that lives in an enclosing body is **capture**, and
capture is the only edge that crosses a callable boundary.

This is the **lexical** axis of reference: which binding, in which callable body. It is distinct
from the **object-graph** axis -- reaching a member of another object across the hierarchy -- which
[`hierarchy_and_generate.md`](hierarchy_and_generate.md) and
[`reference_resolution.md`](reference_resolution.md) own. A single source reference may use both;
this doc owns only the lexical half.

## Owns

- **Logical binding identity.** The stable, compilation-unit-local identity of a lexical thing being
  named: a procedural local, a callable parameter, the receiver, a `with`-clause iterator, a
  synthesized lowering temporary. This identity is independent of storage and of any body's
  materialization of it.
- **Per-body materialization.** Each callable body holds its own materialization of every binding it
  references: the receiver and parameters seeded at body entry, declared locals materialized at
  their declaration, captured bindings materialized as environment fields. A value reference names a
  body-local materialization.
- **Capture as the sole cross-body edge.** A body obtains a binding it does not itself declare by
  capturing it from the enclosing body, recursively, one callable boundary at a time.
- **The carrier / view distinction.** What crosses a boundary (a transport of the binding's storage
  or value -- a _carrier_) versus how a body uses what it captured (a snapshot, a live alias, or an
  owning handle -- a _view_).
- **The receiver as an ordinary binding.** `self` is one logical binding whose role is metadata; it
  carries no capture machinery of its own.
- **The share a body holds of its object.** Where the object a body runs on lives while referenced,
  the share keeping it alive is a binding of that body, and the one a closure carries.

## Does Not Own

- **Object-graph navigation.** Reaching a member of an enclosing or sibling object through parent
  pointers and casts is runtime navigation on the object tree, owned by
  [`hierarchy_and_generate.md`](hierarchy_and_generate.md); cross-unit resolution timing is owned by
  [`reference_resolution.md`](reference_resolution.md). This doc resolves only the receiver _value_
  that such navigation starts from.
- **The callable concept.** Callable code, callable value, the receiver rule, and the environment as
  a structural concept are owned by [`callable.md`](callable.md). This doc defines what populates
  that environment and how.
- **MIR node shapes.** The concrete node that names a binding, and the per-body binding arena, are
  owned by [`mir.md`](mir.md). This doc states the contract those shapes must satisfy.
- **Which automatic storage outlives its scope.** An automatic local a longer-lived body may capture
  is lifted into a cell held through a shared handle, as
  [`compiler_generated_storage.md`](compiler_generated_storage.md) states and
  [`lifetime.md`](lifetime.md) bounds. This doc requires that captured storage be stable; it does
  not decide which storage qualifies.
- **The other roles of block structure.** Declaration placement, lexical visibility validation, and
  cleanup ordering remain block concerns; this doc only removes reference resolution from them.

## Core Invariants

1. **Identity is independent of storage.** A logical binding has one identity across every body that
   references or forwards it; that identity is not any one body's physical materialization. The
   cross-body key is the logical identity, never a single body's local id.

2. **A reference names a binding in its own body.** Every value reference resolves to a binding
   materialized in the referrer's own callable body. A reference that resolves into another callable
   body is not representable.

3. **Capture is the only cross-body edge.** A binding declared in an enclosing body reaches an inner
   body only as a captured environment field of that inner body. No other construct crosses a
   callable boundary to reach a binding.

4. **Capture forwards recursively, one boundary at a time.** A body obtains an outer binding by
   ensuring the binding is materialized in its lexical parent first, then capturing the parent's
   materialization. An intervening body that never names the binding itself still materializes a
   forwarding capture so its child can capture from it. Reaching past an intervening body to an
   outer body's materialization is not representable.

5. **Carrier is per-boundary; view is per-binding.** What crosses a boundary is a carrier sufficient
   for the capturing body to obtain the binding (a value, a reference to an observable cell, an
   owning or shared handle), read from the parent's own materialization. How a body uses a captured
   binding -- snapshot now, keep a live alias, retain ownership -- is decided by what the binding
   is, and by lifting where a body can outlive the scope declaring it, so every body capturing one
   binding uses it the same way.

6. **Lifetime is carried, never reached for.** A body that can outlive the frame that materialized a
   binding captures a carrier over stable storage (an owning or shared handle, or a value snapshot),
   never a path that depends on the materializing frame still being live.

7. **The receiver is an ordinary binding.** `self` is one logical binding with a receiver role used
   only by callable lowering and diagnostics; the role never changes how capture forwards. A member
   access resolves the receiver binding through invariants 1-6, then applies object-graph navigation
   to that resolved receiver value. Where the object lives while referenced, the receiver a closure
   uses is reached through the share it captured (invariant 9) rather than captured beside it.

8. **Block structure does not resolve references.** Block nesting governs declaration placement,
   lexical visibility, and cleanup ordering. It is never the mechanism by which a reference locates
   its binding.

9. **An object that lives while referenced is carried by a share of it.** A body that takes an
   object of a class whose objects live while referenced -- a method, a constructor -- holds a share
   of that object from where the body begins, as an ordinary binding of its own, because a body may
   outlive its caller's hold on the object (a task waits, a function drops the last handle itself)
   and the object stays while a body runs on it (LRM 8.29). A closure that reaches the object
   captures that share, by the same forwarding as any binding, and reaches the object through it:
   its receiver is derived from the captured share where the closure's body begins, never captured
   as a borrowed pointer beside it. This is invariant 6 applied to the receiver: a borrowed pointer
   carries no lifetime, and a branch a method forks outlives the method. `this` (LRM 8.11) is a copy
   of the body's share, so a body forms a handle to its own object in one place.

## Boundary to Adjacent Layers

- **HIR** carries source-level lexical scope (declarations and the variable/receiver references that
  name them). **HIR-to-MIR** performs binding resolution and materialization: it seeds each body's
  receiver and parameters, materializes declared locals, and inserts forwarding captures across
  every callable boundary a reference crosses.
- **[`callable.md`](callable.md)** owns the callable value and its environment as structure. The
  environment fields are exactly the captures this doc materializes; a captured field's
  snapshot-versus-alias nature is its carrier/view choice (invariant 5), carried by the field's
  type.
- **[`mir.md`](mir.md)** owns the node that names a binding and the per-body binding arena. The node
  names a body-local binding (invariant 2); it carries no navigation distance to a declaration.
- **[`reference_resolution.md`](reference_resolution.md)** owns the object-graph and cross-unit
  axis. A multi-segment source reference splits cleanly: the receiver value is resolved by this doc
  (lexical capture), and the object-graph hops from that receiver to the final member are resolved
  by that doc. The two never merge into one distance.
- **[`hierarchy_and_generate.md`](hierarchy_and_generate.md)** owns the object tree that
  object-graph navigation walks.
- **[`compiler_generated_storage.md`](compiler_generated_storage.md)** owns the lifted cell a
  longer-lived body captures an owning or shared carrier over.

## Forbidden Shapes

Each shape below fails an invariant above.

- **A reference as a navigation distance to a declaration.** Naming a binding by "the original
  declaration plus a hop count" -- in particular expressing a capture source as a hop count that
  crosses a callable boundary. It fails invariant 2: a reference names a body-local binding and
  carries no route.
- **One materialization used as identity.** Using a single body's local id as the cross-body key for
  a binding, so deduplication or forwarding keys off a physical slot rather than the logical
  identity. It fails invariant 1.
- **A privileged receiver slot.** A receiver capture slot of its own, or a receiver mechanism per
  callable form. It fails invariant 7: the receiver and its object's share are binding origins,
  materialized and forwarded as every binding is, so no closure construction needs to know either
  exists.
- **A closure that keeps an object alive by a borrowed pointer.** Capturing the receiver as a
  pointer -- alone, or beside a share of the same object -- where the object lives while referenced.
  It fails invariant 9: a pointer carries no lifetime, and two carriers of one object are two facts
  that must agree; the closure carries the share and derives the receiver from it, the one
  derivation canonical carrier uniqueness permits.
- **A view chosen by the capturing body.** Letting a closure's own needs pick whether it snapshots,
  aliases or owns a binding, so two bodies capturing one variable see two different things -- a copy
  in one, the variable in the other. It fails invariant 5.
- **Climbing block scopes across a callable boundary** to reach an outer binding, or treating a
  callable boundary as a kind of block boundary. It fails invariants 3 and 8.
- **Lifetime by reachability.** Relying on a parent frame still being live to reach a captured
  binding, instead of capturing an owning or shared carrier. It fails invariant 6.
- **Reconstructing the object graph lexically.** Reaching an enclosing object's member by lexical
  capture instead of explicit object-graph navigation, or vice versa. It fails invariant 7: the two
  axes stay separate, and the receiver is where they meet.

## Notes / Examples

The whole model is one recursive resolution. Conceptually:

```text
EnsureAvailable(body, logical_binding) -> body_local_binding:
  if body already materializes logical_binding:        return it
  parent = EnsureAvailable(body.lexical_parent, logical_binding)
  field  = capture parent into body as a carrier
  view   = expose field by what logical_binding is (snapshot / alias / owning)
  record body materializes logical_binding as view;    return view
```

Every closure shape is a consequence of this single recursion, with no per-shape handling:

- A nonblocking assignment captures its target as a place carrier and its value as a snapshot; its
  deferred body has a receiver only where the target is a property of the object the method runs on,
  which the body then names as a member, so the receiver is captured like any binding.
- A deferred `$strobe` and a `fork` branch capture whatever bindings their bodies name.
- A binding named two callable boundaries deep is forwarded through the intervening body even when
  that body never names it -- the intervening materialization is created by the recursion, not by
  syntactic use.
- A member access resolves its receiver binding by the same recursion (the receiver is captured per
  boundary), then navigates the object graph from the resolved receiver to the member. Where the
  object lives while referenced, what the recursion forwards is the share, and the closure's body
  derives its receiver from the captured share where it begins.

The receiver sits at the intersection of the two axes: it is a lexical binding (captured per body by
this model) used as the starting object for object-graph navigation (resolved by
[`reference_resolution.md`](reference_resolution.md)). Because the receiver is just a binding, no
closure construction needs to know it exists; a body that names a member captures the receiver as a
side effect of the same recursion that captures any local.

## Binding Representation and Closure Environment

The sections above state _that_ a reference names a binding in its own body and _that_ capture is
the only cross-body edge. This section states _what shapes_ carry those facts. It uses **binding
origin** for what the Purpose section calls "logical binding identity"; the two are the same
concept, and "binding origin" is its canonical name from here on.

A binding is one thing at the language level but appears at four representation layers, and keeping
them separate is the point: collapsing any two lets one fact be stated twice, by two parties that
can disagree.

```text
1. Binding origin        which variable / parameter / receiver / synthesized entity this is;
                         stable across every body that names or forwards it.
2. Body binding          what one callable body reads directly: an activation local, or a field
                         of that body's closure.
3. Closure layout        the closure type (named capture fields) a closure's code reads its
                         captures from, independent of any single construction of it.
4. Closure construction  for one construction of a closure value, the closure value
                         whose fields initialize the environment.
```

Layer 1 is identity; layer 2 is per-body materialization; layer 3 belongs to the callable code;
layer 4 belongs to the callable value.

### Binding origin (layer 1)

A binding origin is the stable, compilation-unit-local identity of a named thing, independent of
storage and of any body's materialization. It is the key under which a binding is deduplicated and
forwarded across boundaries.

- A **source origin** names a source-level entity: a procedural variable, a `with`-clause iterator,
  a variable a pattern declares, a receiver parameter, or the share a body holds of its receiver's
  object (invariant 9). A parameter a callable's form adds beside the receiver -- the instance
  declaring a class, for a body of it that no object records; the caller's location, for a body that
  reports a failure there; the construction table a constructor of the hierarchy is handed -- is an
  origin of the same standing, so a closure inside the body reaches it by capture.
- A **synthesized origin** names a lowering-created entity that must cross a callable boundary (a
  non-blocking-assignment value snapshot, the shared handle to a lifted local's cell). It is
  identified by the site that introduced it, numbered in the order the unit's lowering walks its
  source, and by its ordinal among the carriers that site introduces. An origin is a key inside one
  unit's lowering and reaches nothing that outlives it -- no MIR node, symbol or dump names it -- so
  a count over that unit's deterministic walk is stable enough, and no counter is shared across
  units, which keeps units lowering in parallel.

The receiver is not a separate kind of binding: its origin is a role-tagged parameter's, as each
added parameter's above is. The role is metadata for callable lowering and diagnostics; it never
changes capture semantics. A single body's local slot is never an origin (that is the "one
materialization used as identity" forbidden shape).

### Body binding (layer 2)

What a callable body reads directly is exactly one of two things:

```text
body binding = Local(local id) | Field(field id)
```

- `Local` names an entry in the callable's single activation arena. A parameter is a `Local`: the
  signature is a prefix of that arena. There is no separate parameter reference kind and no second
  id space for parameters.
- `Field` names a field of the body's closure, read as ordinary field access over the closure
  receiver (the closure itself). It carries a stable field id, not a physical layout position.
- The receiver is a `Local` (a receiver-role parameter at the start of the arena) when a callable is
  entered on an object, and absent when it is entered on none ([`callable.md`](callable.md)). In a
  closure it is a `Field` where the object lives for the run, and a `Local` derived where the body
  begins from the captured share where the object lives while referenced (invariant 9). It is never
  a privileged slot.

A reference carries no navigation distance: within a callable there are no hops (one arena); across
a callable it is a `Field`, resolved by forwarding.

### Source resolution versus carrier availability

Not every source variable is a directly-readable body binding. Resolving a source reference is two
steps, kept distinct:

- **Source resolution** answers "how is this source variable realized in this body." It yields an
  ordinary MIR expression: a body-binding read for an automatic variable, or a member access over a
  carrier for a static or lifted variable. There is no separate place-path or projection language; a
  projection is an ordinary member-access (or deref / select) expression, the same nodes every other
  access uses.
- **Carrier availability** answers "make this _carrier_ -- a thing that can cross a boundary --
  available as a body binding here," forwarding along the lexical-parent-callable chain one boundary
  at a time.

The carrier is what crosses a boundary: a receiver, a shared handle, or an ordinary local -- never a
static or lifted variable as such. Lifting is a storage strategy, not an identity change: a lifted
automatic variable keeps its own source origin, and is reached as a member access over a handle
carrier whose own origin is a synthesized one. The variable's origin never becomes the handle's
origin, so capture deduplication never sees one variable as two things.

### Closure layout and construction (layers 3 and 4)

A closure's captured state splits between the code (the closure type it reads) and the value (one
construction of that struct):

```text
callable code . closure       : the receiver's type, capture fields { FieldId, type }
closure field                 : a field { FieldId, type }, one FieldId per carrier origin
closure value . construction  : a closure construction at the construction site
```

- A closure field is **not** an activation local: it is a field of the closure, set once per closure
  construction, whereas an activation local is created per invocation.
- A field names the **carrier** transported across the boundary, not necessarily the source variable
  later reached through it. Several lifted variables sharing one handle capture that one handle
  once.
- Snapshot / alias / owning is the field's **type** -- a value type is a snapshot, a reference type
  aliases an enclosing cell, a shared handle owns. There is no separate capture-mode field.
- A field's identity is its `FieldId` (keyed by the carrier origin), assigned when the capture is
  discovered and independent of physical order. Canonical ordering is only a deterministic listing
  of the fields, which a backend declares and constructs them in; it fixes no offset, which belongs
  to LIR ([`compiler_generated_storage.md`](compiler_generated_storage.md)), and the invoke body
  reads by field id and is never rewritten to follow a change of either.

**Closure-construction sequencing.** The closure is constructed at the closure construction site,
before the value exists. A field source that cannot be evaluated safely in place -- one with a side
effect, or one that must be computed exactly once at a specific point -- is materialized as a
sequenced temporary in capture order first, and the construction reads that temporary, so the
canonical field order never reorders an observable evaluation. A backend whose target does not
guarantee that order at the construction site emits the temporaries explicitly.

### Carrier and view

- **View** (per binding): how a body uses a captured binding -- snapshot, alias, or owning. Decided
  by what the captured origin is, as below, and the same in every body that captures it.
- **Carrier** (per boundary): what is read at the construction site to initialize the field.

The view is decided by what the captured origin is -- not by lexical nesting depth, not by where the
origin is declared relative to the construction site, and not lazily by the first use. Every capture
is a **forwarded capture**: while a body is lowered, a reference to an origin outside the body's
boundary is captured automatically. A variable of an enclosing body -- a procedural variable, a
subroutine's static, an iterator, a pattern variable -- is one variable every body naming it shares,
so a write by one is what another reads and a wait on it watches it (LRM 6.21, 9.3.2); its view is
an alias of its storage, and where a body could outlive the scope declaring it, the variable is
lifted upstream and reached through an owning carrier. What a body is entered on, the instance and
run-time class it belongs to, its construction table and where it was called are values fixed when
the closure is built, and are snapshotted. A `fork` branch follows the same rule: the fork's own
block-item declarations are variables of the fork's scope, which encloses every branch, initialized
once each time execution enters the fork (LRM 9.3.2), so every branch of one entry aliases the same
variable.

A value a deferred body must freeze at construction time but that is not a source variable -- a
non-blocking assignment's target reference and operand snapshots, a postponed `$display`'s
descriptor -- is first materialized as an ordinary local of the constructing body (with a
synthesized origin) and then forwarded like any binding. There is no separate "capture a computed
expression" path; the closure layer only ever forwards bindings.

A body's lexical declaration ownership lives in the block tree (where a declaration statement sits),
not in a stored scope id; a capture's view needs no fact beyond the origin itself.

### Resolver

One binding-resolution context per callable body holds: the callable's arenas, the lexical parent
callable, the construction site (the parent program point that owns closure construction and its
ordering), and the per-origin map of carriers already materialized in this body.

**Canonical carrier uniqueness.** Within one callable body, a carrier origin has exactly one
canonical carrier binding. A child closure chooses its own field type and initializes it from the
parent's canonical carrier; the parent never grows multiple same-origin carriers to serve different
children. If a body genuinely needs two representations of one origin, either one is derived from
the canonical carrier (a projection or temporary) or they are in fact distinct carrier origins.

### Representation invariants

1. A reference is a body binding -- a `Local` or a `Field` of its own callable. It carries no
   distance and never names another callable's field.
2. A binding origin is the cross-body key and the determinant of a field's `FieldId`; a body's
   physical field position is never the key.
3. A closure field and an activation local are different spaces -- a closure field set once per
   construction versus a per-invocation local.
4. A closure field's snapshot / alias / owning nature is its type; there is no parallel capture-mode
   field.
5. A source variable's origin is invariant under lifting; lifting changes its carrier, never its
   identity.
6. Closure fields are evaluated at the construction site in capture order; a non-inline source is
   materialized as a sequenced temporary, and the canonical field layout never reorders an
   observable side effect.
7. Capture view is decided by what the origin is, never by lexical depth, never by where it is
   declared relative to the construction site, and never by first-use order.
8. Every non-parameter local has exactly one declaration site; every reference to it is lexically
   dominated by that site and does not escape its lexical lifetime. Flat per-callable locals have no
   per-block arena to keep a reference inside its block, so this is a construction invariant and a
   dumper / verify check.

### Additional forbidden shapes

Each fails a representation invariant above.

- A closure field represented as an activation local, or a capture-read node distinct from field
  access. It fails representation invariant 3: a captured read is ordinary field access over the
  closure receiver.
- A closure field's physical layout position used as the stable identity of a captured binding. It
  fails representation invariant 2: the identity is the origin, through its `FieldId`.
- A structural value tuple standing in for the closure environment. It fails representation
  invariant 2: a positional tuple has no field identity apart from its layout, where the environment
  is a nominal closure with named fields
  ([`compiler_generated_storage.md`](compiler_generated_storage.md)).
- A source-resolution entry point that returns a direct binding in one case and a carrier or member
  access in another. It fails representation invariant 1: source resolution and carrier availability
  are distinct steps.
- A capture-mode flag or enum beside the slot type. It fails representation invariant 4.
- A capture view chosen by lexical nesting depth, by the first use encountered during traversal, or
  by a set of origins the construction site names. It fails representation invariant 7.
- A lifted variable whose origin becomes its handle's (one variable, two origins). It fails
  representation invariant 5.
- An environment slot source left as a detached side-effecting expression, relied upon to evaluate
  correctly without an explicit sequencing point. It fails representation invariant 6.
- A stored lexical-scope id duplicating the block tree, used to decide a capture's view. It fails
  invariant 8: block structure does not resolve references, and the view needs no fact beyond the
  origin.
- A binding subsystem inventing a second projection or place language instead of reusing the
  existing access expressions. It fails representation invariant 1: a projection is an ordinary
  access expression.

### Reconciliation with sibling contracts

- [`mir.md`](mir.md): the binding arena is the callable's, not a per-block one. The body's receiver
  is an ordinary binding: `self` for a callable entered on an object, a borrow of the closure or its
  box, by its kind, for a closure. A captured source-level `self`, or the share it is reached
  through, is a field of the closure, distinct from the closure receiver.
- [`callable.md`](callable.md): the captured state is the closure
  ([`compiler_generated_storage.md`](compiler_generated_storage.md)), a per-closure-site nominal
  value type, not a prefix of the per-invocation parameter list and not a general value product. The
  snapshot-or-alias-by-type rule is retained and is the reason capture mode is not a separate field.
