# Body

**Definition.** The lowerings of one [unit](unit.md) whose HIR comes out equal, compiled once and
run by every instance or class specialization they serve; named by the unit's name and a digest of
that HIR, so an edit renames only the body whose code it changed. The design root is one body, named
as its unit.

**Contrast.** Not the front end's elaborated body (`InstanceBodySymbol`), which is one per instance
it did not share and is always written "the elaborated body". Not a unit: a unit's bodies differ in
their code and agree on what they publish.

**Usage notes.** Everything after HIR is per body. Which body each instance, generate block and
class specialization is, is data the design root states, never code a parent compiles.
