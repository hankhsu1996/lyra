#pragma once

#include <memory>
#include <string>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/scope_construction.hpp"
#include "lyra/hir/signature_reads.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::hir {

// One lowering of a unit: an elaborated body the front end did not share,
// lowered for the instance it was elaborated for and named by that instance's
// hierarchical path, with how its objects are built beyond what their code
// states. Lowerings whose HIR is equal, with its pieces of source lying in the
// same places, are one body, and differ only in how their objects are built, in
// the run-time classes each has, and in what each read to come out as it did.
struct Lowering {
  std::string name;
  ScopeConstruction construction;
  // What the program states of the run-time classes the lowering has, where it
  // is of a specialization of a class (LRM 8.25).
  StatedRunTimeClasses run_time_classes;
  CompilationUnit body;
  // Where each piece of source the body names lies, the one thing that turns a
  // piece the body, or what is lowered from it, names back into the front
  // end's span. It is shared with every message standing at one of those
  // pieces, and the build alone opens it: a later layer is told only the file
  // and line a design's own report states (LRM 20.10).
  std::shared_ptr<const source::SpanTable> spans;
  // What this lowering read of what other units publish. It is the lowering's
  // and not the body's: two lowerings coming out as one body may have read
  // different units, and each depends on what it read.
  SignatureReads reads;
  // Whether this lowering is the first of its unit to come out as its body,
  // so it is the one everything after HIR runs on. The body is held for every
  // lowering because the design root reads what each one builds off it.
  bool compiles_its_body = false;
  // The fingerprint of the HIR the body is lowered from: its code and what
  // every declaration of another unit it read says, as rustc takes a codegen
  // unit's result again only where every query it read answers as before. It
  // is equal exactly where those are, at a width where two meeting by chance
  // is not a case to answer, so whatever is made from the body alone may be
  // found again by it.
  stable_hash::Fingerprint fingerprint;
};

}  // namespace lyra::hir
