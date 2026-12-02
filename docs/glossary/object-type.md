# Object Type

**Definition.** A type that denotes a child object, naming its class by the unit's one identity for
it: the class of a structural scope this compilation unit defines (a named generate scope), or the
class another compilation unit published for its instance (a module instance), which this unit
declares and does not define.

**Contrast.** Not a _value type_ (integral, real, string, event, ...), which denotes data a process
reads and writes. Not a [borrowed handle](borrowed-handle.md), an
[owning pointer](owning-pointer.md) or the library's sequence, which are the types that compose over
an object type to give storage and cardinality.

**Usage notes.** Which unit defines the class is the child's runtime scope kind -- generate scope
versus module instance -- and is the only thing within MIR that encodes scope kind (see
`architecture/mir.md`); the records of the scopes a class declares are data handed to the run. The
reference is one form either way; of a class another unit defines, only what that unit published --
never what its lowering adds to the object -- is visible across the boundary (see
`architecture/compilation_unit_model.md`).
