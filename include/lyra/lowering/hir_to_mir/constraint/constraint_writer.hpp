#pragma once

#include <algorithm>
#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/constraint_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

inline auto Unsupported(source::SpanId span, base::DiagFormat<> message)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      base::DiagMessage(message));
}

// The part a name reaches, named where the constraint is stated with each
// position on the way evaluated once, as rustc lowers a `PlaceBuilder` to a
// place: storage a variable of the problem is, which the problem names by a
// reference to it (LRM 18.4), or a part that is no variable of its own -- a
// part of a value, held where the constraint is stated, or bits of a variable
// -- which a term reads as it is now (LRM 18.3).
struct VariablePlace {
  SettledPath path;
};
struct ValuePlace {
  SettledPath path;
};
using Place = std::variant<VariablePlace, ValuePlace>;

inline auto PathOf(const Place& place) -> const SettledPath& {
  return std::visit(
      Overloaded{
          [](const VariablePlace& p) -> const SettledPath& { return p.path; },
          [](const ValuePlace& p) -> const SettledPath& { return p.path; }},
      place);
}

// What lowering one constraint needs at hand: the body it lowers into, the
// calls it makes on the problem the frame holds, the loop variables of the
// `foreach` constraints around it, each a value fixed for one pass (LRM
// 18.5.7) rather than a variable of the problem, and what the `with` clause of
// each reduction around it binds for the element of its pass.
class ConstraintWriter {
 public:
  ConstraintWriter(
      ExprLowerer& lowerer, const WalkFrame& frame,
      std::vector<hir::ProceduralVarId> loop_vars = {})
      : lowerer_(&lowerer), frame_(frame), loop_vars_(std::move(loop_vars)) {
  }

  // The writer for the body of a `foreach` constraint, one pass of it
  // written into `frame`'s block, its loop variables `bound`.
  [[nodiscard]] auto Within(
      const WalkFrame& frame,
      std::span<const std::optional<hir::ProceduralVarId>> bound) const
      -> ConstraintWriter {
    std::vector<hir::ProceduralVarId> loop_vars = loop_vars_;
    for (const std::optional<hir::ProceduralVarId>& var : bound) {
      if (var.has_value()) {
        loop_vars.push_back(*var);
      }
    }
    return {*lowerer_, frame, std::move(loop_vars)};
  }

  // The same writer, writing where `frame` is.
  [[nodiscard]] auto At(const WalkFrame& frame) const -> ConstraintWriter {
    ConstraintWriter out = *this;
    out.frame_ = frame;
    return out;
  }

  [[nodiscard]] auto IsLoopVar(hir::ProceduralVarId var) const -> bool {
    return std::ranges::contains(loop_vars_, var);
  }

  // What an array method's `with` clause binds for one element (LRM 7.12.4,
  // 18.5.7.2), as rustc binds a pattern by reference: the element is the
  // array's own at the index, so what the clause reaches of it is a part of
  // the array. The index is a value the pass holds, read as any other.
  struct Iteration {
    hir::WithClauseDepth clause;
    Place element;
  };
  // The same writer, `iteration` bound.
  [[nodiscard]] auto Iterating(Iteration iteration) const -> ConstraintWriter {
    ConstraintWriter out = *this;
    out.iterations_.push_back(std::move(iteration));
    return out;
  }
  // What `clause` binds where the writer is within a pass of its reduction,
  // and nothing where it reads the clause's text whole -- for the parts a soft
  // constraint or an ordering names -- outside any pass.
  [[nodiscard]] auto FindIteration(hir::WithClauseDepth clause) const
      -> const Iteration* {
    const auto found =
        std::ranges::find(iterations_, clause, &Iteration::clause);
    return found == iterations_.end() ? nullptr : &*found;
  }
  [[nodiscard]] auto IterationOf(hir::WithClauseDepth clause) const
      -> const Iteration& {
    if (const Iteration* iteration = FindIteration(clause)) {
      return *iteration;
    }
    throw InternalError(
        "ConstraintWriter: a with clause names an element no reduction "
        "around it binds -- please report this as a bug");
  }

  [[nodiscard]] auto Unit() const -> mir::CompilationUnit& {
    return lowerer_->Owner().Unit();
  }
  [[nodiscard]] auto Block() const -> mir::Builder {
    return frame_.Builder();
  }
  [[nodiscard]] auto Frame() const -> const WalkFrame& {
    return frame_;
  }
  [[nodiscard]] auto Lowerer() const -> ExprLowerer& {
    return *lowerer_;
  }

  [[nodiscard]] auto Problem() const -> mir::ExprId {
    if (!frame_.constraint_problem.has_value()) {
      throw InternalError(
          "ConstraintWriter: a constraint is lowered where no call of "
          "randomize() holds a problem -- please report this as a bug");
    }
    return Block().ReadLocal(
        *frame_.constraint_problem, Unit().builtins.constraint_problem);
  }

  [[nodiscard]] auto Call(
      support::BuiltinFn fn, std::vector<mir::ExprId> arguments,
      mir::TypeId type) const -> mir::ExprId {
    return Block().Add(
        mir::MakeRuntimeCall(
            Unit(), Block(), mir::Direct{.target = fn}, std::move(arguments),
            type));
  }

  // A term the problem answers, a machine integer.
  [[nodiscard]] auto Term(
      support::BuiltinFn fn, std::vector<mir::ExprId> operands) const
      -> mir::ExprId {
    operands.insert(operands.begin(), Problem());
    return Call(fn, std::move(operands), Unit().builtins.machine_int64);
  }

  void Effect(support::BuiltinFn fn, std::vector<mir::ExprId> operands) const {
    operands.insert(operands.begin(), Problem());
    Block().AppendStmt(
        mir::ExprStmt{
            .expr = Call(fn, std::move(operands), Unit().builtins.void_type)});
  }

  [[nodiscard]] auto Bool(bool value) const -> mir::ExprId {
    return BuildMachineBool(Unit(), Block(), value);
  }
  [[nodiscard]] auto Machine(std::int64_t value) const -> mir::ExprId {
    return mir::BuildMachineIntLiteral(Unit(), Block(), value);
  }

  // `value` held in a local of the body, so the steps after it may name it more
  // than once.
  [[nodiscard]] auto Bind(mir::ExprId value) const -> mir::LocalId {
    return DeclareLocal(frame_, value);
  }

  [[nodiscard]] auto ReadTerm(mir::LocalId term) const -> mir::ExprId {
    return Block().ReadLocal(term, Unit().builtins.machine_int64);
  }

  // `value` written over what the local `local`, of type `type`, holds.
  void Assign(mir::LocalId local, mir::TypeId type, mir::ExprId value) const {
    mir::Builder block = Block();
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    Unit().builtins, block.LocalPlace(local, type), value))});
  }

  // `value` written over the term the local `term` holds.
  void AssignTerm(mir::LocalId term, mir::ExprId value) const {
    Assign(term, Unit().builtins.machine_int64, value);
  }

 private:
  ExprLowerer* lowerer_;
  WalkFrame frame_;
  std::vector<hir::ProceduralVarId> loop_vars_;
  std::vector<Iteration> iterations_;
};

auto HirExpr(const ConstraintWriter& w, hir::ExprId id) -> const hir::Expr&;
auto MirTypeOf(const ConstraintWriter& w, hir::ExprId id) -> mir::TypeId;
auto IsIntegralType(const ConstraintWriter& w, mir::TypeId type) -> bool;
auto IsIntegral(const ConstraintWriter& w, hir::ExprId id) -> bool;
auto WidthOfType(const ConstraintWriter& w, mir::TypeId type) -> std::int64_t;
auto WidthOf(const ConstraintWriter& w, hir::ExprId id) -> std::int64_t;
auto IsSignedType(const ConstraintWriter& w, mir::TypeId type) -> bool;
auto IsSigned(const ConstraintWriter& w, hir::ExprId id) -> bool;

// Whether a value of the HIR type `type` is one the call may choose, or holds
// parts that may be: an integral or real value; a dynamic array or a queue,
// whose size the call may choose whatever its elements (LRM 18.4); another
// array whose elements may be; or a structure with a member its type declares
// random, whether the structure is declared random or a call lists it. A
// string, a handle, a chandle, an event and a packed tagged union never is
// (LRM 18.4); what a handle leads to is its object's members, each named
// through it.
auto MayHoldChosenValue(const ConstraintWriter& w, hir::TypeId type) -> bool;

// Whether the HIR type `type` is a dynamic array or a queue whose elements are
// integral or real values, each a variable an ordering may name (LRM 18.5.9).
auto IsDynamicArrayOrQueueOfNumbers(const ConstraintWriter& w, hir::TypeId type)
    -> bool;

// Whether anything under the expression is a variable of the problem, which
// is what makes it more than a value to evaluate where the constraint is.
auto MentionsVariable(const ConstraintWriter& w, hir::ExprId id) -> bool;

// A position a select is taken at, and whether the call may choose it: an
// integral one that reads a variable of the problem. A key that is not integral
// is a string or a handle, neither a value the call chooses (LRM 7.8, 18.4);
// any other position is held by the description, read as it is stated.
struct Position {
  hir::ExprId expr;
  bool chosen = false;
};

// The positions `projection` is taken at.
auto PositionsOf(const ConstraintWriter& w, const hir::Projection& projection)
    -> std::vector<Position>;

// The select `id` is where a constraint reads it, where it is one. A name a
// view computes is read through a virtual interface as one it gives storage is:
// a component of the instance, which the answer may pick (LRM 18.4, 25.5.4).
// The source calls no function there, so none is called before the constraint
// is solved (LRM 18.5.11).
auto SelectOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::Projection>;

// Whether `projection` takes a part of the value it selects from -- an element,
// a member, a slice -- rather than bits of an integral value, which are bits
// of that value's term.
auto SelectsPart(const ConstraintWriter& w, const hir::Projection& projection)
    -> bool;

// Where the selects of a name begin, as rustc's `PlaceBase` is where a place
// does, each kind told apart here once: storage a variable of the problem may
// be, named by the text or by a reference the frame binds; a value held already
// -- a literal, a loop variable, a `with` clause's index, a value the frame
// binds -- which the constraint reads as the call states it (LRM 18.3, 18.5.7);
// a value computed there -- a parameter's, what a function returns -- which is
// evaluated and held before a part of it is read, as clang materializes a
// temporary before a member of it is; and the element a `with` clause names,
// which is the array's own element at the index the clause binds (LRM 7.12.4),
// so a part of it is a part of the array.
struct StorageRoot {};
struct HeldValueRoot {};
struct TemporaryRoot {
  hir::ExprId expr;
};
struct IterationElementRoot {
  hir::WithClauseDepth clause;
};
using Root = std::variant<
    StorageRoot, HeldValueRoot, TemporaryRoot, IterationElementRoot>;

// The way to the part `name` reaches where `w` is: the place the name names,
// with its base told apart as a root, and cut short where the frame binds an
// expression on the way, since that expression stands for a value or a
// reference already evaluated and nothing under it is evaluated again. The
// value a static member is named through is evaluated before the way begins,
// for the error evaluating it may meet (LRM 18.5.12).
struct Reach {
  Root root;
  std::vector<hir::Projection> projections;
  std::optional<hir::ExprId> ignored;
};

auto ReachOf(const ConstraintWriter& w, hir::ExprId name) -> Reach;

// The positions the selects of `reach` are taken at, the outermost first.
auto PositionsOf(const ConstraintWriter& w, const Reach& reach)
    -> std::vector<Position>;

// The value the selects of `name` begin from where it is computed there, which
// reaching a part of needs evaluated and held first.
auto TemporaryOf(const ConstraintWriter& w, hir::ExprId name)
    -> std::optional<hir::ExprId>;

// Whether the expression names storage a variable of the problem is.
auto NamesVariable(const ConstraintWriter& w, hir::ExprId id) -> bool;

// The array `id` asks the size of, where it is `size()` of an array that is a
// variable of the problem (LRM 18.5.7.1): a size the call may choose.
auto SizedArray(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId>;

// The method the call `id` names, the operator it folds by and the array it
// reduces, where it is a reduction (LRM 7.12.3) of an array that is a variable
// of the problem, or whose `with` clause reads one (LRM 18.5.7.2): a value the
// choices of `randomize()` decide, stated element by element.
struct Reduction {
  const hir::ArrayIteratorMethodRef* method = nullptr;
  hir::BinaryOp op{};
  hir::ExprId array;
};

auto ReducedArray(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<Reduction>;

// The expressions `id` evaluates where it stands, in the order it names them.
// What an array method's `with` clause holds is evaluated for each element in
// a body of its own (LRM 7.12), as a function's body is, and is not among
// them.
auto OperandsEvaluated(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId>;

// The expressions directly under `id` a variable of the problem may stand in:
// what it evaluates where it stands, but that a call reads of the value its
// method acts on only how that value is reached, and reads whatever an array
// method's `with` clause names beside the element and the index it binds; that
// a property reads only how it is reached too, the positions on the way and the
// value the way begins from where that is computed; and that a member of an
// interface names the storage it reaches.
auto Operands(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId>;

// The storage `at` names, bound to a reference at the type it holds, as a
// `ref` formal of that type takes one (LRM 13.5.2).
auto ReferenceBound(const ConstraintWriter& w, const AccessPath& at)
    -> NamedReference;

// Whether `id` is a slice of an unpacked array, which is several elements
// rather than storage of its own (LRM 7.4.5), so that no reference names it.
auto IsArraySlice(const ConstraintWriter& w, hir::ExprId id) -> bool;

// The place the name `name` reaches, where the value its selects begin from is
// named or held already: the one way a constraint's operand becomes a place. A
// name a `with` clause's element begins is reached from the element's place,
// and every other from its own text.
auto PlaceOf(const ConstraintWriter& w, hir::ExprId name)
    -> diag::Result<Place>;

// The place of the variable of the problem `name` names.
auto VariablePlaceOf(const ConstraintWriter& w, hir::ExprId name)
    -> diag::Result<VariablePlace>;

// The place `array`'s element at `index`, a value of the array's index type
// named in `w`'s block, settled there: a part of the same kind as the array,
// since each element of an array that is a variable is a variable of its own
// (LRM 18.4).
auto ElementPlace(
    const ConstraintWriter& w, const Place& array, hir::TypeId array_type,
    mir::ExprId index, mir::TypeId element_type) -> Place;

// The place of the member `field` of the unpacked structure `structure`, of the
// HIR type `structure_type`, settled where `w` is: a part of the same kind as
// the structure.
auto FieldPlace(
    const ConstraintWriter& w, const Place& structure,
    hir::TypeId structure_type, base::ComponentIndex field,
    hir::TypeId field_type) -> Place;

// A reference to the storage of the variable `place` names.
auto ReferenceTo(const ConstraintWriter& w, const VariablePlace& place)
    -> NamedReference;

// The storage the part `at` reaches lies in, which a constraint's primary is
// placed in, so two primaries naming parts of one storage are found to
// overlap: the property or the variable it begins from, through each member of
// a structure on the way, up to the first element of an array.
auto DeclaredVariableOf(const AccessPath& at) -> AccessPath;

// The parts the part `at`, of the HIR type `type`, stands for where a
// constraint reads it whole: itself, or, where it is an unpacked structure,
// each member at any depth, each of which the constraint then reads.
auto VariablesNamed(
    const ConstraintWriter& w, const AccessPath& at, hir::TypeId type)
    -> std::vector<AccessPath>;

// Whether `id` names a variable of the problem, or a part of one its selects
// reach: an element, a member, or bits.
auto NamesPartOfVariable(const ConstraintWriter& w, hir::ExprId id) -> bool;

// A select at a position: the select, the value it selects from, and the
// position it is taken at, one of the two a slice has.
struct PositionedElement {
  hir::ExprId select;
  hir::ExprId from;
  Position index;
};

// The select of an element of an unpacked array, or a character of a string,
// under the name `id`, at an index nothing the frame binds stands for, the one
// nearest the value the selects begin from. Which part the name reaches is
// settled by that index, which the call may choose (LRM 18.4) and the value
// may not hold (LRM 6.16, 7.4.5, 7.8.6).
auto PositionedElementOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<PositionedElement>;

// The select of an associative array's element on the way to `name`, the one
// nearest where that way begins. The array may hold no entry at its key, and
// naming the element there shall add none (LRM 7.8.7).
auto EntrySelectOf(const ConstraintWriter& w, hir::ExprId name)
    -> std::optional<PositionedElement>;

// The select under the name `name`, of an element or of bits, at a position the
// call may choose, the one nearest where the way to it begins. What lies past
// it depends on what the call chooses.
auto ChosenSelectOf(const ConstraintWriter& w, hir::ExprId name)
    -> std::optional<PositionedElement>;

// `then`, written where `w` is, with the expression `expr` standing for
// `value`, a value of its type evaluated there. The binding lasts as long as
// `then` runs.
template <class Then>
auto WithBound(
    const ConstraintWriter& w, hir::ExprId expr, mir::ExprId value,
    const Then& then) {
  std::vector<BoundExpr> bound(
      w.Frame().bound_exprs.begin(), w.Frame().bound_exprs.end());
  bound.push_back(
      BoundExpr{
          .expr = expr,
          .origin =
              DeclareSynthesizedLocal(w.Lowerer().Owner(), w.Frame(), value)});
  return then(w.At(w.Frame().WithBoundExprs(bound)));
}

// The index `element`, selected from `array`, is selected at, read as the
// description is stated.
auto PositionReadNow(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> diag::Result<mir::ExprId>;

// The position the frame binds the index of `element` to, as a machine count.
auto BoundPosition(const ConstraintWriter& w, const PositionedElement& element)
    -> diag::Result<mir::ExprId>;

// Whether `array` holds the position the frame binds the index of `element` to
// (LRM 7.4.5, 7.8.6), as a condition of the body.
auto HoldsBoundPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> diag::Result<mir::ExprId>;

// What a term of a part is made by, written where the writer it is handed is.
using PartForm =
    std::function<diag::Result<mir::ExprId>(const ConstraintWriter&)>;

// What a construct states of a part, written where the writer it is handed is.
using PartStatement =
    std::function<diag::Result<void>(const ConstraintWriter&)>;

auto StatesNothing() -> PartStatement;

// The statement writing the term `form` makes over the term the local `result`
// holds.
auto Assigning(mir::LocalId result, const PartForm& form) -> PartStatement;

// `then` written where `condition`, a reduced predicate, holds, and
// `otherwise` where it does not.
auto WhereHolds(
    const ConstraintWriter& w, mir::ExprId condition, const PartStatement& then,
    const PartStatement& otherwise) -> diag::Result<void>;

// What `element` selects from `array` at `position`, a value of its index's
// type the description holds: `held`, written with the index standing for
// `position`, where the selected value holds that position, and `not_held`
// where it does not, which names no storage (LRM 7.4.5, 7.8.6, 7.8.7).
auto AtHeldPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::ExprId position, const PartStatement& held,
    const PartStatement& not_held) -> diag::Result<void>;

// What is stated of the part `element` selects from `array` where the array
// holds no element at its position: `state` with the element standing for
// what a read of the select gives (LRM 7.4.5, 7.8.6) -- unless the call
// chooses the array's elements and either does not choose its size or is
// stating a `foreach` over it, so that what reads one past them cannot be
// evaluated, and `missing` is stated instead (LRM 18.5.7.1, 18.5.12).
auto WithoutElement(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const PartStatement& state,
    const PartStatement& missing) -> diag::Result<void>;

// The term `form` makes of the part reached through `element`, selected from
// `array`, at `position`, a value the description holds: of the part there
// where the selected value holds the position, and otherwise of what the
// array gives there. Where the call may choose the array's size, the part is
// the one there where the answer's size holds the position and what a read
// past the array gives where it does not (LRM 7.4.5), and past what the array
// holds now it is a value nothing constrains until the array is grown.
auto TermAtHeldPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::ExprId position, const PartForm& form)
    -> diag::Result<mir::ExprId>;

// What is written of a part at one position, handed the position as a value of
// the index's type.
using PositionStatement =
    std::function<diag::Result<void>(const ConstraintWriter&, mir::ExprId)>;

// The term of the index `element`, selected from `array`, is selected at,
// which a variable of the problem decides, held in a local.
auto IndexTerm(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> diag::Result<mir::LocalId>;

// What a construct states of a term it is handed, written where the writer it
// is handed is. A construct is handed one for a value it cannot read: the error
// reading it meets (LRM 18.5.12), or an unknown value standing for it until
// what it follows from is chosen (LRM 18.5.11).
using TermStatement =
    std::function<diag::Result<void>(const ConstraintWriter&, mir::ExprId)>;

// The term standing, `width` bits wide, for a part no name can reach yet, since
// which part it is follows from the value whose term is `why`: the error `why`
// is, or a value not known until that value is.
auto UnnamedPart(const ConstraintWriter& w, mir::ExprId why, std::int64_t width)
    -> mir::ExprId;

// `then` written where the term the local `term` holds reads no value not known
// yet (LRM 18.5.11), and `unknown` where it reads one.
auto WhereKnown(
    const ConstraintWriter& w, mir::LocalId term, const PartStatement& then,
    const PartStatement& unknown) -> diag::Result<void>;

// `chosen` written where the call chooses some bit of the position `position`,
// whose term `term` holds; `held` where it chooses none, handed the one
// position it then is (LRM 18.4); and `cannot` where the position is not known,
// handed what stands, `width` bits wide, for the part there.
auto ByIndexChoice(
    const ConstraintWriter& w, hir::ExprId position, mir::LocalId term,
    std::int64_t width, const PartStatement& chosen,
    const PositionStatement& held, const TermStatement& cannot)
    -> diag::Result<void>;

// The loop over each index the array `settled` names, of `type`, holds, as a
// `foreach` over it visits them, each left in the local `index`, of
// `index_type`, while `body` runs.
auto EachIndexLoop(
    const ConstraintWriter& w, hir::TypeId type, const SettledPath& settled,
    mir::LocalId index, mir::TypeId index_type, mir::BlockId body) -> mir::Stmt;

// `each` written once for each position `array`, the value `element` selects
// from, holds, as a `foreach` over it visits them, with the index standing for
// the position. A position the index's type cannot hold is one the index never
// takes, and is skipped.
auto AtEachPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const PartStatement& each) -> diag::Result<void>;

// `then` written with `element`, selected from the associative array `array`,
// standing for a reference to the entry at the key the frame holds, where
// `held`, a machine boolean, says the array holds one, and otherwise to
// `absent`, a local holding what a read of a key it does not hold gives. Either
// is one storage, so what is written of it is written once.
auto WithEntryOrAbsent(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::LocalId absent, mir::ExprId held,
    const PartStatement& then) -> diag::Result<void>;

// What `element`, selected from `array`, gives at a position the array does not
// hold: the element type's default, or an associative array's own (LRM 7.4.5,
// 7.8.6, 7.9.11).
auto AbsentElement(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> mir::ExprId;

// What is written of one element an answer's key may name, handed the machine
// boolean local that says whether it is an entry the array holds.
using EntryStatement =
    std::function<diag::Result<void>(const ConstraintWriter&, mir::LocalId)>;

// `each` written once, for each entry the associative array `array` holds, in
// the order a `foreach` visits them, and last for a key it does not hold, with
// `element` standing for a reference to what a read there names and, at an
// entry, its index for the entry's key. An entry whose key the index's type
// cannot hold is one the index never takes, and is skipped.
auto AtEachEntryAndAbsent(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const EntryStatement& each) -> diag::Result<void>;

// The statement writing the term it is handed over the one the local `result`
// holds.
auto AssigningTerm(mir::LocalId result) -> TermStatement;

// The statement stating nothing of the term it is handed, for a construct
// whose error another construct reading the same expression meets.
auto IgnoringTerm() -> TermStatement;

// The term of `condition` as a constraint under `guard`, where there is one:
// one that holds wherever the guard is false.
auto Guarded(
    const ConstraintWriter& w, std::optional<mir::LocalId> guard,
    mir::ExprId condition) -> mir::ExprId;

// The statement requiring the term it is handed where `guard`, if there is one,
// holds: an error fails the call there (LRM 18.5.12), and a value not known yet
// asks nothing.
auto Failing(std::optional<mir::LocalId> guard) -> TermStatement;

// Whether evaluating `id` where it stands may meet an evaluation error (LRM
// 18.5.12): a read or a call through a handle that may name no object (LRM
// 8.4), or a member read of a tagged union whose tag may name another member
// (LRM 11.9). A value the frame binds is evaluated already.
auto MayMeetError(const ConstraintWriter& w, hir::ExprId id) -> bool;

// Whether reaching the part `name` names, as far as the first position the call
// may choose, evaluates something that may not be there to read: a read on the
// way that may meet an error, or a value computed from random variables or held
// before a part of it is read.
auto ReachingEvaluates(const ConstraintWriter& w, hir::ExprId name) -> bool;

// `then` written where `id` can be evaluated as the source wrote it, and
// `cannot` where it cannot (LRM 18.5.12). Where a handle `id` reads a property
// through or calls a method on names no object (LRM 8.4), or a tagged union
// `id` reads a member of has a tag naming another (LRM 11.9), that read or
// call is not carried out, nor anything consuming what it would give. Each
// such handle or union is evaluated once and bound for `then`, so the value
// tested is the one read.
auto WhereEvaluable(
    const ConstraintWriter& w, hir::ExprId id, const PartStatement& then,
    const TermStatement& cannot) -> diag::Result<void>;

// The value of `id` evaluated where `w` is; a value the frame binds is read
// from where it is held.
auto Evaluated(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId>;

// `then` written where the name `name` reaches storage, `missing` where a read
// on the way names none -- through a handle that names no object (LRM 8.4), of
// a member of a tagged union its tag does not name (LRM 11.9) -- handed the
// error that read is, and `cannot` where a value the way is taken by -- the one
// it begins from, the one a static member is named through, an index or a key
// -- cannot be read, handed what stands, `width` bits wide, for the part: an
// error where evaluating it meets one (LRM 18.5.12), and a value not known
// while the random variables it is computed from are not all chosen
// (LRM 18.5.11). A value the selects begin from that is computed rather than
// named is evaluated once and held for `then`, so every part of it `then` reads
// is a part of that one value. The way is taken up to the first position the
// call may choose; what lies past one depends on the position, and is left to
// `then`.
auto WhereNamed(
    const ConstraintWriter& w, hir::ExprId name, std::int64_t width,
    const PartStatement& then, const TermStatement& missing,
    const TermStatement& cannot) -> diag::Result<void>;

// The same up to the element nearest where the way begins whose position the
// call may choose or the description may not hold, where there is one: that
// element's array is reached, and its index can be read where the call does not
// choose it. A name with no such element is reached whole.
auto WhereReachable(
    const ConstraintWriter& w, hir::ExprId name, std::int64_t width,
    const PartStatement& then, const TermStatement& missing,
    const TermStatement& cannot) -> diag::Result<void>;

// The term `stating` writes over the local it is handed, read once the
// statements it writes have run.
auto TermStated(
    const ConstraintWriter& w,
    const std::function<diag::Result<void>(mir::LocalId)>& stating)
    -> diag::Result<mir::ExprId>;

// The term `form` makes where `id` can be evaluated where the constraint is,
// and the error it meets where it cannot (LRM 18.5.12).
auto EvaluatedTerm(
    const ConstraintWriter& w, hir::ExprId id, const PartForm& form)
    -> diag::Result<mir::ExprId>;

// The term `form` makes of the part the name `name` reaches, the error of a
// read on the way that finds nothing to read -- a handle naming no object, a
// tag naming another member -- and the error it meets where a position it is
// reached at cannot be evaluated (LRM 8.4, 11.9, 18.5.12). Where the way is
// taken by a value the program computes, which part it reaches, and whether it
// reaches one at all, follow from that value, so the term is an unknown value
// `width` bits wide until the value is computed (LRM 18.5.11).
auto ReachedTerm(
    const ConstraintWriter& w, hir::ExprId name, std::int64_t width,
    const PartForm& form) -> diag::Result<mir::ExprId>;

// The term of the expression `id`. One the frame binds to a value is that
// value, a constant, whatever it would otherwise name.
auto TermOf(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId>;

// The term of a value that cannot be evaluated, `id` reading a member or
// calling a method through a handle that is null (LRM 8.4, 18.5.12), reported
// where `id` is.
auto NoObjectTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId;

// The term of a value that cannot be evaluated, `id` reading a component
// through a virtual interface that is null, which ends the run where the
// constraint needs the value (LRM 25.9), reported where `id` is.
auto NoInterfaceTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId;

// The term of a value that cannot be evaluated, `id` selecting an element the
// call chooses past those the array holds (LRM 18.5.12), reported where `id`
// is.
auto NoElementTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId;

// The term of a value that cannot be evaluated, `id` reading a member of a
// tagged union whose tag names another (LRM 11.9, 18.5.12), reported where
// `id` is.
auto WrongTagTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId;

// What the term `read` reads -- random variables, and what a value it reads
// that is not known waits for -- added to what the computation `computation`
// reads.
void AddRead(
    const ConstraintWriter& w, mir::LocalId computation, mir::ExprId read);

// The same of each variable of the problem the operands of `id` name or read
// (LRM 18.5.11).
auto AddReadsOfOperands(
    const ConstraintWriter& w, mir::LocalId computation, hir::ExprId id)
    -> diag::Result<void>;

// `then` written where each variable of the problem the operands of `id` name
// or read is chosen, so that the program computes `id` of the values the
// constraint reads it at. Where one is not yet, they are named to a computation
// of the problem, which has them chosen first and the description stated again
// (LRM 18.5.11), and `cannot` is handed the unknown value, `width` bits wide,
// that stands for `id` until then. A value computed on the way to a variable
// `id` reads is computed once and bound for `then`, so the variable named is
// the one read, and where it cannot be evaluated `cannot` is handed the error
// (LRM 18.5.12). One that may meet an error, within an operand `id` may leave
// unevaluated, is computed again where that operand is evaluated.
auto WhereComputed(
    const ConstraintWriter& w, hir::ExprId id, std::int64_t width,
    const PartStatement& then, const TermStatement& cannot)
    -> diag::Result<void>;

// A constant term of 64 bits, signed, holding `value`, for the arithmetic a
// select does on a position.
auto NumberTerm(const ConstraintWriter& w, std::int64_t value) -> mir::ExprId;

// The constant term holding `value` in each of `width` bits, as the same value
// taken to that width keeps its sign.
auto NumberTermOfWidth(
    const ConstraintWriter& w, std::int64_t value, std::int64_t width)
    -> mir::ExprId;

// The term of the singular value `place` holds: a variable of the problem,
// through a reference to its storage, with the value it holds now, or a value
// no variable is, read where the constraint is stated.
auto PlaceTerm(const ConstraintWriter& w, const Place& place) -> mir::ExprId;

// Whether the description holds the term `term` at the truth `truth`, as a
// condition of the body.
auto HeldAs(const ConstraintWriter& w, mir::ExprId term, bool truth)
    -> mir::ExprId;

// The answer of a search through terms, and each term as the search settled
// it: its own where it was evaluated, the answer before it where it was not.
struct SearchedTerms {
  mir::LocalId answer;
  std::vector<mir::LocalId> operands;
};

// `terms` searched in order under `rule` (LRM 11.4.7, 12.6.2): a term after
// another is evaluated only where the answer so far does not decide the
// search, whatever else that answer is, an evaluation error included, which a
// later term may yet decide (LRM 11.3.5, 18.5.12, Figure 18-3).
auto SearchTerms(
    const ConstraintWriter& w, SettledBy rule, std::span<const Predicate> terms)
    -> diag::Result<SearchedTerms>;

// The array `array` names, of the HIR type `type`, where the call may choose
// its size: a dynamic array or a queue that is a variable of the problem (LRM
// 18.4).
auto SizeChosenIn(
    const ConstraintWriter& w, const Place& array, hir::TypeId type)
    -> const VariablePlace*;

// What is written of an array whose size the call may choose, handed it.
using SizedStatement = std::function<diag::Result<void>(
    const ConstraintWriter&, const VariablePlace&)>;

// `open` written where the size of the array `array`, of the HIR type `type`,
// is open in this statement, so what the array holds now is not what the
// answer gives it (LRM 18.4), and `closed` where it is not. Whether it is
// open is known only as the call runs; an array whose size the call cannot
// choose is closed.
auto WhereSizeIsOpen(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    const SizedStatement& open, const PartStatement& closed)
    -> diag::Result<void>;

// The term of the size of `array`, an array whose size the call may choose.
auto SizeTerm(const ConstraintWriter& w, const VariablePlace& array)
    -> mir::ExprId;

// One bit: whether the size the answer gives `array`, an array whose size the
// call may choose, holds `position`, a machine count -- the problem's own term,
// which reads no variable a constraint states, and a constant where the size
// is closed. And whether it passes what the array holds now, past which a
// position reads a value nothing constrains until the array is grown.
auto HoldsTerm(
    const ConstraintWriter& w, const VariablePlace& array, mir::ExprId position)
    -> mir::ExprId;
auto PastStorageTerm(const ConstraintWriter& w, const VariablePlace& array)
    -> mir::ExprId;

// The term a read of `array` past what it holds now gives, the local `absent`
// holding what a read past the array gives (LRM 7.4.5): a value nothing
// constrains where the answer's size passes what the array holds, so the
// constraints reading it do not hold the size back before the array is grown.
auto PastStorageRead(
    const ConstraintWriter& w, const VariablePlace& array, mir::LocalId absent)
    -> mir::ExprId;

// A `foreach` or a reduction over `array`, whose size is open, waits until a
// step has chosen and held it (LRM 18.5.7.1).
void IterationWaits(const ConstraintWriter& w, const VariablePlace& array);

// What the name `id` reaches, settled: the path, the storage of its own it
// lies in (LRM 18.4), and, where it selects bits of that storage, the run it
// selects, or an unnumbered part where those lie at no position.
struct StorageNamed {
  AccessPath settled;
  AccessPath storage;
  std::optional<std::expected<PositionsOfPart, UnnumberedPart>> bits;
};

auto NameStorage(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<StorageNamed>;

// The primaries the name `id` stands for in an ordering, a `disable soft` or a
// soft constraint's own text (LRM 18.5.9, 18.5.13.2), each held in a local:
// the size of an array, which an ordering may name as a variable (LRM 18.5.9);
// the bits of integral storage of its own the name reaches, within the
// variable the source declares; for a whole dynamic array or queue of integral
// or real values, its size and each element it holds, however many the call
// makes it hold; and otherwise every part of each declared variable it
// reaches -- a whole array, each member of a structure -- or of the one it
// lies in. Where a position on the way is one the call chooses, `id` stands for
// one primary the call places, which may turn out to be the part any position
// reaches, since the part is settled only once the call's answer is. A name
// reached through a read that finds nothing -- a handle that is null, a tag
// naming another member -- names no part (LRM 8.4, 11.9), and where a value the
// way is taken by cannot be read, it names none and `cannot` is handed what
// stands for it, as reaching any name hands it.
auto PrimariesOf(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out,
    const TermStatement& cannot) -> diag::Result<void>;

// The primaries the expression `id` names directly (LRM 18.5.13.2): each
// variable of the problem it reads or part of one it selects; an array's
// size; and every part of an array it reduces, with what the reduction's
// `with` clause reads, where a part selected at a position the clause binds
// stands for the value it is selected from. Each also names what the
// positions it is reached at read.
// An error met in reaching one is the constraint's own, met where its value
// is, so none is stated here.
auto NamedDirectly(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out)
    -> diag::Result<void>;

// The terms of the least and the greatest value the distribution item `value`
// of a distribution over `subject` holds, at the width the distribution
// compares at (LRM 18.5.3): a single value is both, and a range's open side is
// the subject's own extreme, so an item counts the values the subject can take.
auto DistItemBounds(
    const ConstraintWriter& w, hir::ExprId subject, hir::ExprId value)
    -> diag::Result<std::pair<mir::ExprId, mir::ExprId>>;

// One element of an array a walk visits, as a `foreach` visits it, written
// where `writer` is: its place, of the HIR type `element_type`, and its index,
// of `index_type` -- a position in the coordinates the array was declared
// with, or a key, which is what `item.index` is (LRM 7.12.4, 12.7.3).
struct WalkedElement {
  const ConstraintWriter* writer = nullptr;
  Place element;
  hir::TypeId element_type;
  mir::LocalId index;
  mir::TypeId index_type;
};
using ElementStatement =
    std::function<diag::Result<void>(const WalkedElement&)>;

// `each` written once for each element the array `array`, of the HIR type
// `type`, holds where `w` is; `span` is where the source names the array.
auto AtEachElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    source::SpanId span, const ElementStatement& each) -> diag::Result<void>;

// What is written of one element, handed the bit saying whether the answer
// holds it.
using PresentElementStatement =
    std::function<diag::Result<void>(const WalkedElement&, mir::ExprId)>;

// What is written of the elements an array whose size the call chooses may
// hold past what it holds now, handed the bit saying whether the answer holds
// any of them.
using PastElementsStatement =
    std::function<diag::Result<void>(const ConstraintWriter&, mir::ExprId)>;

// `each` written once for each singular element the array `array`, of the HIR
// type `type`, holds where `w` is: an element that is itself an unpacked array
// stands for each of its own, at any depth, as an array in a set does (LRM
// 11.4.13) and one a uniqueness constraint names (LRM 18.5.4). Each is handed
// whether the answer holds it: where the term the local `present` holds says
// it holds the array, and at every level whose size the call chooses, where
// that size holds its position (LRM 18.4). `past` is written once for each
// such level, where `w` is for the array itself and once for each element of
// the level above.
auto AtEachSingularElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    source::SpanId array_at, mir::LocalId present,
    const PresentElementStatement& each, const PastElementsStatement& past)
    -> diag::Result<void>;

// The term of the condition `id`: its value, where the solver holds it, and
// otherwise the truth the program computes of it.
auto ConditionTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId>;

// The series of `clauses` as conditions, for a lowering that carries out no
// pattern match, since the identifiers a pattern introduces need storage only
// a body a program runs has.
template <typename Lowerer>
auto SeriesWithoutPatterns(
    const Lowerer& lowerer, const WalkFrame& declared_in,
    std::span<const hir::ConditionClause> clauses) -> Predicate {
  std::vector<Predicate> terms;
  terms.reserve(clauses.size());
  for (const hir::ConditionClause& clause : clauses) {
    if (!clause.pattern.has_value()) {
      terms.push_back(ExpressionPredicate(lowerer, clause.expr));
      continue;
    }
    terms.push_back(
        Predicate{
            .type = lowerer.Owner().Unit().builtins.bit1,
            .evaluate = [span = lowerer.HirExprs().Get(clause.expr).span](
                            const WalkFrame&) -> diag::Result<mir::ExprId> {
              return Unsupported(
                  span,
                  "a pattern-matching condition in a constraint is not yet "
                  "supported");
            }});
  }
  return lowerer.DomainAt(declared_in).Series(std::move(terms));
}

// A constraint (LRM 18.5, 18.7) is stated to the problem of the call of
// `randomize()` that reaches it, as the calls describing it: each operand that
// names storage is a variable of the problem, each operator one of its
// operations, and each constraint a requirement or a preference. A value the
// constraint reads that names no storage is evaluated where the constraint is
// and handed over as a constant. The constraints under `id` are appended to
// the writer's block, each holding where `guard` does where one is: a
// constraint under an implication or a condition holds where that condition
// does.
auto LowerConstraintInto(
    const ConstraintWriter& w, hir::ConstraintId id,
    std::optional<mir::LocalId> guard) -> diag::Result<void>;

}  // namespace lyra::lowering::hir_to_mir
