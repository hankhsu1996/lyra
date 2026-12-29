#pragma once

// Lowering of name resolution expressions: NamedValue (LRM 6.6 names) and
// HierarchicalValue (LRM 23.6 hierarchical references). Where a named value's
// cell is gets settled once, for every consumer of a name; this file turns
// that answer -- together with the forms that have no cell at all, a folded
// constant, a class property, a pattern binding, the object a subroutine was
// invoked on -- into an Expr. What a name denotes is the step before that, and
// it is settled here as well, because a read a process is sensitive to builds
// no Expr and asks the same question.

#include <expected>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace slang::ast {
class ArbitrarySymbolExpression;
class ClassPropertySymbol;
class HierarchicalValueExpression;
class NamedValueExpression;
class Symbol;
class Type;
class ValueSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// What kind of declaration a name reaches, one value per kind the language
// admits, so that every consumer of a name says what it does about each. Each
// name states the construct and never what this compiler does about it: what a
// kind is good for differs by consumer, so a value fixed at elaboration is a
// folded operand to one and nothing to subscribe to for another, and a name
// carrying a verdict would be wrong for one of them.
enum class Referent {
  // Values fixed before simulation starts (LRM 6.20, 6.19, 6.20.4).
  kParameterConstant,
  kEnumConstant,
  kSpecparam,
  // Declarations with a cell.
  kVariableStorage,
  kNetStorage,
  kClassProperty,
  // The object a subroutine was invoked on (LRM 8.11), which is no cell.
  kThisHandle,
  // An identifier a pattern introduces (LRM 12.6), declared by the pattern.
  kPatternBinding,
  // A name a view computed for itself (LRM 25.5.4). The interface declares it
  // nowhere -- the view adds the name rather than narrowing one the interface
  // declared -- so what it means is the interface's own statement and not a
  // property of any storage this scope can reach.
  kViewDefinedName,
  // Declarations a value reference may denote whose own vocabulary lives in
  // another clause of the standard.
  kPrimitivePort,
  kClockingOutput,
  kAssertionLocal,
  kStructureMember,
  // Not something a value reference can denote at all. Only a value symbol
  // reaches this classification, so no program produces this answer.
  kNotAValue,
};

// What a name resolved to, and what kind of declaration that is. A port
// identifier lives in its modport's own name space and stands for the
// interface item the view named it after (LRM 25.5.4), so an identifier the
// view merely narrowed arrives here as the item; one the view computed arrives
// as the port, which is the only declaration there is for it.
struct NamedReferent {
  const slang::ast::ValueSymbol* symbol;
  Referent kind;
};

// What a name denotes where `frame` reads it, for every consumer of a name: a
// read a process is sensitive to builds no Expr and asks exactly this question.
// Where it is read for its sampled value, a clocking block input denotes what
// its block samples rather than the variable holding the last sample (LRM
// 16.5.1).
//
// A reach this compiler cannot express is not one of these. That is a property
// of the compiler rather than of the name, so it is a refusal raised where the
// reach is attempted.
auto ResolveReferent(
    const slang::ast::ValueSymbol& value, const WalkFrame& frame,
    source::SpanId span) -> diag::Result<NamedReferent>;

// The refusal for a declaration a value reference may denote and that nothing
// here lowers. Every kind sent here is a construct, so every one names itself
// and cites the clause that defines it -- a reader who meets one can search for
// the construct and ask for it, which a shared sentence gives nobody.
auto FailOnUnsupportedReferent(Referent referent, source::SpanId span)
    -> std::unexpected<diag::Diagnostic>;

// A member's value is part of what its enumeration declares (LRM 6.19), so it
// is read off the definition the unit declaring the enumeration states, by the
// member's name. An enumeration of the runtime's own library is its base type
// here and declares nothing a unit states, so its member is read as the front
// end folded it.
auto MakeEnumConstantExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::Symbol& sym, const slang::ast::Type& type,
    source::Span span) -> diag::Result<hir::Expr>;

// What a parameter holding `$` reads as where an expression names it as a
// value. Evaluating one is illegal (LRM 6.20.2.1), so the front end admits it
// only in an operand or a branch it takes as unevaluated, and what stands there
// is any value of `int`, the type the operators over it take it at.
auto MakeUnevaluatedUnboundedExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, source::Span span)
    -> hir::Expr;

// True when `expr` is the `this` keyword (LRM 8.11) -- the handle to the object
// the subroutine it appears in was invoked on. The front end spells it as an
// ordinary variable reference, so a consumer that treats every variable
// reference as storage reaches for a cell that does not exist.
auto NamesCurrentInstance(const slang::ast::Expression& expr) -> bool;

// A member of a class as its unqualified name reaches it inside the class, as
// clang's implicit member expression does: a property of the invoking object or
// the class's static property, or a value parameter of its specialization.
// `this` qualifies exactly what the unqualified name reaches (LRM 8.11), so
// `this.m` is this and forms no handle; a static member written through some
// other object is this too beside that object's evaluation. A method is not
// reached here: a call states its receiver rather than evaluating one.
auto LowerImplicitMemberExpr(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::Symbol& member, const slang::ast::Type& type,
    source::Span span) -> diag::Result<hir::Expr>;

auto LowerNamedValueProc(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::NamedValueExpression& named) -> diag::Result<hir::Expr>;

// A hierarchical reference has the same shape across procedural and
// structural contexts (it always resolves into a cross-unit member binding on
// the referrer's structural scope), so this entry is generic over the calling
// context rather than split into Proc / Structural variants.
auto LowerHierarchicalValue(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::HierarchicalValueExpression& hve)
    -> diag::Result<hir::Expr>;

auto LowerNamedValueStructural(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::NamedValueExpression& named) -> diag::Result<hir::Expr>;

// A name standing for the thing it names rather than for a value read from
// it: an interface instance where a value is expected (LRM 25.9), which is
// what a virtual interface is assigned and compared against, and a module
// instance or a variable or net named where a task takes a scope or an item
// (LRM 21.7.1.2 `$dumpvars`). An instance is reached the way a call on it
// reaches it, and stands for the object that reach ends at; a variable or net
// is reached as a hierarchical reference to it is.
auto LowerArbitrarySymbol(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::ArbitrarySymbolExpression& named, source::Span span)
    -> diag::Result<hir::Expr>;

// A property Lyra's definitions hold weakly (LRM 8.30) as the storage a write
// lands in: the weak handle itself, which a read reaches only through the
// library, as the object the handle refers to.
auto LowerWeaklyHeldStorage(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::ClassPropertySymbol& prop, source::Span span)
    -> diag::Result<hir::Expr>;

}  // namespace lyra::lowering::ast_to_hir
