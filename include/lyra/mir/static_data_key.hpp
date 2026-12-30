#pragma once

#include <cstddef>
#include <string>
#include <variant>

#include "lyra/base/hash.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/type_declaration_ref.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::mir {

// The library's record of where the piece of source `piece` lies (LRM 20.10).
// The build defines it, from where the front end read the piece, in the
// artifact it writes beside the body's code, so text that only moves changes
// that artifact and leaves the code alone.
struct SourceLocation {
  source::SpanId piece;

  auto operator==(const SourceLocation&) const -> bool = default;
};

// The record of what the body `callable` reads, writes and calls, which an
// implicit list follows a call of it by without running it (LRM 9.2.2.2.1).
// The unit defining the callable defines it.
struct CallableAccesses {
  CallableId callable;

  auto operator==(const CallableAccesses&) const -> bool = default;
};

// The same record of the method `name` of the class `cls`, which another unit
// declares, named without reading what that class declares.
struct MethodAccesses {
  ClassId cls;
  std::string name;

  auto operator==(const MethodAccesses&) const -> bool = default;
};

// The definition every object of the class `cls` points at, which the runtime
// library reads to answer what cannot be asked where the asker is compiled. The
// unit defining the class defines it.
struct ClassDefinition {
  ClassId cls;

  auto operator==(const ClassDefinition&) const -> bool = default;
};

// The run-time class of the class at `class_path` in the specialization named
// `specialization`, which is a type of no instance (LRM 8.25), so one type for
// the whole program: what an object of it is of, and what the code its
// specializations share reads of the one it runs for. The class alone does not
// name it, being one for every specialization its code serves. The design root
// defines it, since only the whole design says which those are.
struct ProgramRunTimeClass {
  std::string specialization;
  support::DefPath class_path;

  auto operator==(const ProgramRunTimeClass&) const -> bool = default;
};

// What the program states of the run-time classes of the class at `class_path`
// in the specialization named `specialization`, a type of instances (LRM 6.22,
// 8.25), which the run makes one from for each tuple of them. The design root
// defines it, as it does the run-time class of one of no instance.
struct RunTimeClassPattern {
  std::string specialization;
  support::DefPath class_path;

  auto operator==(const RunTimeClassPattern&) const -> bool = default;
};

// The typespec the typedef `declaration` declares (LRM 37.25), which is an
// object of the scope declaring it (LRM 37.10, 37.11): a reader reaching any
// data object declared with the typedef, in whatever unit, finds this one. Each
// body building the scope declaring the typedef defines it.
struct TypedefTypespec {
  TypeDeclarationRef declaration;

  auto operator==(const TypedefTypespec&) const -> bool = default;
};

// What the package or the compilation unit's scope `unit_name` states of itself
// (LRM 37.10), which the run knows that object by: its unit hands the run this
// one as the design brings it up, and a call of a `context` import it declares,
// in whatever unit, enters this one (LRM 35.5.3). The unit that is the
// namespace defines it.
struct NamespaceDeclarations {
  std::string unit_name;

  auto operator==(const NamespaceDeclarations&) const -> bool = default;
};

// A static datum: a read-only object of a library record that lasts the whole
// run, named by the entity requiring it and the role it plays for that entity,
// as an ABI names a class's type information by the class. The key alone names
// the object, so code naming it needs nothing of what it holds -- the records
// of two functions that call each other each hold the other's address -- and
// the key says who defines it and what library record it is. Code declares it
// as a C++ object is declared `extern`.
using StaticDataKey = std::variant<
    SourceLocation, CallableAccesses, MethodAccesses, ClassDefinition,
    ProgramRunTimeClass, RunTimeClassPattern, TypedefTypespec,
    NamespaceDeclarations>;

struct StaticDataKeyHash {
  auto operator()(const StaticDataKey& key) const -> std::size_t {
    std::size_t seed = 0;
    base::HashField(seed, key.index());
    std::visit(
        Overloaded{
            [&](const SourceLocation& at) {
              base::HashField(seed, at.piece.owner.value);
              base::HashField(seed, at.piece.local_id.value);
            },
            [&](const CallableAccesses& of) {
              base::HashField(seed, of.callable.value);
            },
            [&](const MethodAccesses& of) {
              base::HashField(seed, of.cls.value);
              base::HashField(seed, of.name);
            },
            [&](const ClassDefinition& of) {
              base::HashField(seed, of.cls.value);
            },
            [&](const ProgramRunTimeClass& of) {
              base::HashField(seed, of.specialization);
              base::HashField(seed, of.class_path);
            },
            [&](const RunTimeClassPattern& of) {
              base::HashField(seed, of.specialization);
              base::HashField(seed, of.class_path);
            },
            [&](const TypedefTypespec& of) {
              base::HashField(seed, of.declaration.unit_name);
              base::HashField(seed, of.declaration.path);
            },
            [&](const NamespaceDeclarations& of) {
              base::HashField(seed, of.unit_name);
            }},
        key);
    return seed;
  }
};

}  // namespace lyra::mir
