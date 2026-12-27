#pragma once

#include <cstddef>
#include <optional>
#include <span>
#include <string>

#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/type_id.hpp"

namespace lyra::lir {

// The members a declaration holds, with what a consumer that cannot use one
// can call it -- the declaration's own name, or which kind of declaration it is
// where the source gave it none. A member projection is
// meaningful only against the declaration its base names: an object holds the
// storage its instances own, whether this unit compiles the class or another
// unit published it, and a closure holds the captures its values own.
struct MemberList {
  std::span<const Member> members;
  std::string owner;
};

// The members the type names, absent for a type that declares none -- which is
// what makes a member projection over it invalid.
auto DeclaredMembers(const CompilationUnit& unit, TypeId type)
    -> std::optional<MemberList>;

// The type of the storage a place names. The base contributes the storage the
// chain starts from: a place local names its own storage, and any other base is
// a value, which names storage only once dereferenced. Each dereference names
// the storage behind what the chain has reached -- a reference's referent, or
// what a capability wrapper represents; each member step selects a member of
// the declaration it names, and that declaration is the whole of what the step
// is read against: which class the value turns out to be decides nothing about
// where a member sits (LRM 8.14), so the chain the value reached the
// declaration through is neither consulted nor carried.
auto PlaceType(
    const CompilationUnit& unit, const Function& fn, const Place& place)
    -> TypeId;

// The type of what `place` has arrived at where step `index` of its chain
// applies.
auto PlaceTypeBefore(
    const CompilationUnit& unit, const Function& fn, const Place& place,
    std::ptrdiff_t index) -> TypeId;

// The type of what `destination` receives.
auto DestinationType(
    const CompilationUnit& unit, const Function& fn,
    const Destination& destination) -> TypeId;

// Whether the operand names a local that is storage of its own. Such an operand
// already is the address the storage lives at; every other operand is a value,
// which reaches storage only through a dereference.
auto IsPlaceLocal(const Function& fn, const Operand& operand) -> bool;

// Whether computing a value brings one into existence rather than naming one
// that already exists. A load names the value its place holds, where it lies,
// except a load of bits, which lie at no address of their own; a cast reads a
// value as another type, and makes one only where the result lies in storage
// and what it reads lies nowhere yet, as a machine float put where a real lies;
// and a library entry that answers with storage it was handed names that
// storage. Every call, build, update and operator makes a value of its own, and
// a value moved in is one too, as far as where it goes is concerned. Where that
// value's type is an owned one, what holds it owes its end. `type` is the type
// of what is computed.
auto MakesValue(
    const CompilationUnit& unit, const Function& fn, const Rvalue& value,
    TypeId type) -> bool;

// The same question of a call, which its target alone answers -- asked of a
// call that may depart as much as of one that returns.
auto CallMakesValue(const CallTarget& target) -> bool;

// The local in whose bytes what `value` computes lies, where `destination` is a
// transient and what it holds lies in storage of the body's: the transient
// itself, whose bytes come into use there, where the value is made; the local
// it was in already where it is moved, read as another type, or read out of a
// part of that local. Nothing for a value held as itself, and for one lying
// where an address points or among the unit's data.
auto LocalHolding(
    const CompilationUnit& unit, const Function& fn,
    const Destination& destination, const Rvalue& value)
    -> std::optional<LocalId>;
auto LocalHolding(
    const CompilationUnit& unit, const Function& fn,
    const Destination& destination, const CallTarget& target)
    -> std::optional<LocalId>;

}  // namespace lyra::lir
