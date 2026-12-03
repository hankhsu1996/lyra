# A parameter of another instance is read as its constant

Status: Accepted, 2026-12-02. Narrows
[an-elaboration-time-value-is-an-input](an-elaboration-time-value-is-an-input.md).

## Requirement

The count of compiled artifacts follows distinct units and bodies, and per-instance data flows in
when an object is built ([`north_star.md`](../architecture/north_star.md) invariant 2). A body may
read a parameter another instance declares through an interface port, whose dotted name is a select
of the port (LRM 23.7, 25.10), by a hierarchical name, which LRM 6.20.2 keeps out of a constant
expression unless the user opts into accepting one, or as a design element declared inside a unit,
reading that unit's parameter (LRM 23.4). Some of those reads run while the reader's object is built
-- a parameter's default, a generate condition -- before any route to another object exists
([`elaboration_lifecycle.md`](../architecture/elaboration_lifecycle.md)). The value is the other
instance's, worked out by that instance's own construction. Every interaction between units is a
dependency declared between them, never another unit's choice made inside its own lowering (north
star invariant 5). The reader's own data flows in when its object is built, and another instance's
parameter is part of what the reader is compiled against, as a template argument of another class
is.

## Choice

- **The reader takes the constant elaboration settled the value to, at every read**, as a C++
  template reads a template argument of another class. Lowerings reaching instances that settled it
  differently are two bodies, as `M<Bus<3>>` and `M<Bus<5>>` are.
- **Whether the other instance's objects hold the value is that instance's lowering's choice and
  never reaches the reader.**

## Alternatives turned down

- **Reading the value from the other object where that object holds one, and the constant
  elsewhere.** It fails north star invariant 5, since the other unit's choice of storage decided the
  reader's code, and a read made while the reader was built went through a route that exists only
  once every object is.
- **Handing the value to the reader when it is built**, as javac hands a local class the variables
  it captures. It fails the rule that Lyra takes clang's and rustc's shape where either has the
  concept ([`design-process.md`](../design-process.md)), and both compile a reader per value of what
  it reads. The value may be the other unit's default, worked out from that unit's own inputs, or
  reached across another part of the hierarchy, and two instances may read each other's parameters
  through ports bound to each other, so no order of building objects serves it. Each unit would
  publish a function per parameter computing it from that unit's inputs, called by whoever builds
  the reader. That is an elaborator compiled into every unit, for a read neither C++ nor Rust shares
  across values. The premise is that a reader's bodies grow only with the distinct values it is
  bound to, which the design writes out; a design where that count dominates the build reopens this
  choice.
- **Taking every instance's values from the front end's elaboration as data per instance.** It fails
  north star invariant 2, whose Forbidden Shapes bar making the front-end-elaborated instance graph
  the compilation model; the runtime elaborates, and a table per instance is that graph shipped as
  data.

## Consequences across layers

- [`specialization_model.md`](../architecture/specialization_model.md) invariant 4 states the rule
  beside the one for a unit's own parameters.
- A unit whose parameter a design element declared inside it reads keeps that parameter as a field
  like any other; only the nested element's bodies follow the value.
