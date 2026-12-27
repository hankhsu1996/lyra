#include "lyra/mir_transform/outline_writes.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/codec.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/caller_location.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/evaluation_order.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/linkage.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/verify.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/movability.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::mir_transform {

namespace {

// Whether a value of `type` is a write in progress, or a place designated
// within one.
auto IsWriteInProgress(const mir::Type& type) -> bool {
  return type.IsDeclaredBy(support::LibraryDecl::kOpenWrite) ||
         type.IsDeclaredBy(support::LibraryDecl::kObjectWrite) ||
         type.IsDeclaredBy(support::LibraryDecl::kDesignation);
}

// Whether `expr` opens a write: on what keeps a value, or on an object for a
// property of it.
auto OpensAWrite(const mir::CompilationUnit& unit, const mir::Expr& expr)
    -> bool {
  if (mir::BuiltinCallOf(expr, support::BuiltinFn::kOpenForWrite) != nullptr) {
    return true;
  }
  const auto* call = std::get_if<mir::CallExpr>(&expr.data);
  return call != nullptr &&
         std::holds_alternative<mir::Construct>(call->callee) &&
         unit.types.Get(expr.type).IsDeclaredBy(
             support::LibraryDecl::kObjectWrite);
}

// The operand `data` reaches what it acts on through: where a write lands, the
// object a call is made on, and what a step of a place is taken on. Nothing for
// a node that acts on no storage.
auto ReachedThrough(const mir::ExprData& data) -> std::optional<mir::ExprId> {
  if (const auto* write = std::get_if<mir::AssignExpr>(&data)) {
    return write->target;
  }
  if (const auto* call = std::get_if<mir::CallExpr>(&data)) {
    const auto* direct = std::get_if<mir::Direct>(&call->callee);
    return direct != nullptr ? direct->receiver : std::nullopt;
  }
  if (const auto* deref = std::get_if<mir::DerefExpr>(&data)) {
    return deref->pointer;
  }
  if (const auto* borrow = std::get_if<mir::BorrowExpr>(&data)) {
    return borrow->operand;
  }
  if (const auto* address = std::get_if<mir::AddressOfExpr>(&data)) {
    return address->operand;
  }
  if (const auto* slice = std::get_if<mir::SliceExpr>(&data)) {
    return slice->receiver;
  }
  if (const auto* field = std::get_if<mir::FieldAccessExpr>(&data)) {
    return field->receiver;
  }
  return std::nullopt;
}

// The opening of the write the node `id` of `block` is made through, where it
// is made through one opened within it.
auto OpeningOf(
    const mir::CompilationUnit& unit, const mir::Block& block, mir::ExprId id)
    -> std::optional<mir::ExprId> {
  std::optional<mir::ExprId> at = id;
  while (at.has_value() && !OpensAWrite(unit, block.exprs.Get(*at))) {
    at = ReachedThrough(block.exprs.Get(*at).data);
  }
  return at;
}

// Whether the node `id` of `block` is a whole write: what opens the write lies
// within it, and what it answers is neither a place nor a way to reach one, so
// the write ends with it.
auto IsWholeWrite(
    const mir::CompilationUnit& unit, const mir::Block& block, mir::ExprId id)
    -> bool {
  const mir::Expr& expr = block.exprs.Get(id);
  if (!std::holds_alternative<mir::AssignExpr>(expr.data) &&
      !std::holds_alternative<mir::CallExpr>(expr.data)) {
    return false;
  }
  const mir::Type& type = unit.types.Get(expr.type);
  return !IsWriteInProgress(type) && !type.IsReferenceOrPointerLike() &&
         OpeningOf(unit, block, id).has_value();
}

// Whether the node `id` of `block` is the position an index names, or
// arithmetic on one.
auto ConvertsAnIndex(const mir::Block& block, mir::ExprId id) -> bool {
  const mir::Expr& expr = block.exprs.Get(id);
  if (mir::BuiltinCallOf(expr, support::BuiltinFn::kToPosition) != nullptr) {
    return true;
  }
  const auto* sum = std::get_if<mir::BinaryExpr>(&expr.data);
  return sum != nullptr &&
         (ConvertsAnIndex(block, sum->lhs) || ConvertsAnIndex(block, sum->rhs));
}

// Appends to `handed` what a write reaching a part at `id` is handed for it:
// the value itself, or, for the position an index names, the index. What shifts
// and scales the index follows from the type indexed, so it is the same for
// every write of one shape and stays with the function.
void AppendHanded(
    const mir::Block& block, mir::ExprId id, std::vector<mir::ExprId>& handed) {
  if (!ConvertsAnIndex(block, id)) {
    handed.push_back(id);
    return;
  }
  const mir::Expr& expr = block.exprs.Get(id);
  if (const mir::CallExpr* converted =
          mir::BuiltinCallOf(expr, support::BuiltinFn::kToPosition)) {
    handed.push_back(converted->arguments.at(0));
    return;
  }
  const auto& sum = std::get<mir::BinaryExpr>(expr.data);
  for (const mir::ExprId side : {sum.lhs, sum.rhs}) {
    if (!mir::IsConstant(block.exprs.Get(side).data)) {
      AppendHanded(block, side, handed);
    }
  }
}

// How a function takes something the write is handed: as the value, copied in
// or handed over for good; by a read-only reference to where the value lies;
// or by the address of storage.
enum class PassedAs : std::uint8_t {
  kValue,
  kHandedOver,
  kReference,
  kAddress
};

// Something evaluated before a write opens, which the write is handed: a node
// of the body, its type, and how it is handed over.
struct Operand {
  const mir::Block* block = nullptr;
  mir::ExprId node{};
  mir::TypeId type{};
  PassedAs passed{};
};

using NodeIn = std::pair<const mir::Block*, mir::ExprId>;

// One write into part of what something holds, from its opening to its end:
// steps of `block`, then a value they lead to, either of which may be absent.
struct WriteRegion {
  const mir::Block* block = nullptr;
  // The declarations ahead of the opening that hold a position for the write
  // alone, each made from the index it is handed.
  std::vector<mir::StmtId> positions;
  std::span<const mir::StmtId> steps;
  std::optional<mir::ExprId> value;
  mir::TypeId result{};
  // The node opening the write, a node of `block`.
  mir::ExprId opening{};
  // What the write is handed, in the order it is evaluated, and which of them
  // each node naming one names.
  std::vector<Operand> operands;
  std::map<NodeIn, std::size_t> operand_at;
};

// Whether a value of `type` is one quantity a machine operates on as a value of
// its own, which a call hands over as cheaply as an address of it.
auto IsOneQuantity(const mir::CompilationUnit& unit, mir::TypeId type) -> bool {
  return !unit.types.Get(type).IsAggregateOrLibraryValue() &&
         !mir::IsExpandedIntegral(unit.types, type);
}

// Whether a function may be handed a value of `type` at all. A list the
// lowering builds for one call, code that has captured something, and an
// execution belong where they are made.
auto MayBeHanded(const mir::CompilationUnit& unit, mir::TypeId type) -> bool {
  const mir::Type& of = unit.types.Get(type);
  return !of.Is<mir::MachineArrayType>() && !of.Is<mir::ClosureType>() &&
         !of.Is<mir::ErasedCallableType>() && !of.Is<mir::CoroutineType>() &&
         !of.Is<mir::VoidType>() && !IsWriteInProgress(of);
}

// Reads the write the node `root` of `block` is, a whole write: every operand
// it takes beside what it is reached through, and what it is opened on.
class WholeWriteReader {
 public:
  WholeWriteReader(
      const mir::CompilationUnit& unit, mir::EvaluationOrder& order,
      const mir::Block& block, mir::ExprId root)
      : unit_(&unit), order_(&order), block_(&block), root_(root) {
  }

  auto Read() -> std::optional<WriteRegion> {
    WriteRegion region{
        .block = block_,
        .positions = {},
        .steps = {},
        .value = root_,
        .result = block_->exprs.Get(root_).type,
        .opening = *OpeningOf(*unit_, *block_, root_),
        .operands = {},
        .operand_at = {}};
    const std::vector<mir::ExprId> handed = Handed(region.opening);
    const std::vector<mir::OperandOrder> orders =
        order_->OperandsNeedingTemporaries(
            *block_, block_->exprs.Get(root_), handed, mir::OperandEffects{});
    for (std::size_t at = 0; at < handed.size(); ++at) {
      const std::optional<PassedAs> passed =
          PassedAsAt(handed[at], region.opening, orders[at].needs_temporary);
      if (!passed.has_value()) {
        return std::nullopt;
      }
      region.operand_at.emplace(NodeIn{block_, handed[at]}, at);
      region.operands.push_back(
          Operand{
              .block = block_,
              .node = handed[at],
              .type = block_->exprs.Get(handed[at]).type,
              .passed = *passed});
    }
    return region;
  }

 private:
  // The nodes evaluated before `opening` runs, in the order they are: the
  // operands of each node on the way to it, what the node is reached through
  // last, and then the opening's own.
  [[nodiscard]] auto Handed(mir::ExprId opening) const
      -> std::vector<mir::ExprId> {
    std::vector<mir::ExprId> handed;
    for (mir::ExprId at = root_;;) {
      const mir::ExprData& data = block_->exprs.Get(at).data;
      const std::optional<mir::ExprId> through =
          at == opening ? std::nullopt : ReachedThrough(data);
      mir::ForEachOperand(data, [&](mir::ExprId operand, mir::OperandUse) {
        if (operand != through) {
          AppendHanded(*block_, operand, handed);
        }
      });
      if (!through.has_value()) {
        return handed;
      }
      at = *through;
    }
  }

  [[nodiscard]] auto PassedAsAt(
      mir::ExprId node, mir::ExprId opening, bool read_ahead) const
      -> std::optional<PassedAs> {
    const mir::Expr& expr = block_->exprs.Get(node);
    if (const mir::CallExpr* opened = mir::BuiltinCallOf(
            block_->exprs.Get(opening), support::BuiltinFn::kOpenForWrite);
        opened != nullptr && mir::ReceiverOf(*opened) == node) {
      return mir::IsPlace(expr.data) ? std::optional{PassedAs::kAddress}
                                     : std::nullopt;
    }
    if (!MayBeHanded(*unit_, expr.type) || mir::IsPlace(expr.data)) {
      return std::nullopt;
    }
    if (IsOneQuantity(*unit_, expr.type)) {
      return PassedAs::kValue;
    }
    // What the call evaluates after it may change where it lies, and then what
    // is handed is what was read.
    if (mir::ValueLiesInStorage(*block_, node) && !read_ahead) {
      return PassedAs::kReference;
    }
    switch (mir::ValueMovability(unit_->types, expr.type)) {
      case support::Movability::kCopyable:
        return PassedAs::kHandedOver;
      case support::Movability::kMovable:
      case support::Movability::kImmovable:
        return std::nullopt;
    }
    throw InternalError("mir_transform: unknown movability");
  }

  const mir::CompilationUnit* unit_;
  mir::EvaluationOrder* order_;
  const mir::Block* block_;
  mir::ExprId root_;
};

// Whether evaluating the node `id` of `block` names `local`.
auto NamesLocal(const mir::Block& block, mir::ExprId id, mir::LocalId local)
    -> bool {
  const mir::ExprData& data = block.exprs.Get(id).data;
  if (const auto* steps = std::get_if<mir::BlockExpr>(&data)) {
    return mir::AnyExpr(
        block.child_scopes.Get(steps->scope),
        [&](const mir::Block&, mir::ExprId, const mir::Expr& expr) {
          return mir::ReferencedLocal(expr.data) == local;
        });
  }
  bool names = mir::ReferencedLocal(data) == local;
  mir::ForEachOperand(data, [&](mir::ExprId operand, mir::OperandUse) {
    names = names || NamesLocal(block, operand, local);
  });
  return names;
}

// The same of running `step` of `block`, answered yes for a step that runs
// others.
auto NamesLocal(
    const mir::Block& block, const mir::Stmt& step, mir::LocalId local)
    -> bool {
  if (const auto* declared = std::get_if<mir::LocalDeclStmt>(&step.data)) {
    return declared->init.has_value() &&
           NamesLocal(block, *declared->init, local);
  }
  if (const auto* run = std::get_if<mir::ExprStmt>(&step.data)) {
    return NamesLocal(block, run->expr, local);
  }
  return !std::holds_alternative<mir::EmptyStmt>(step.data);
}

// Reads the write a local of `block` holds: every step from the one declaring
// it to the block's end, and what the block yields. Everything such a write is
// handed was held by a local of the body before it opened, since nothing of the
// design runs while it is open, so its operands are those locals, and the
// constants its steps are handed. Where such a local holds a position and only
// the write names it, what is handed is the index it was made from.
class HeldWriteReader {
 public:
  HeldWriteReader(
      const mir::CompilationUnit& unit, const mir::CallableCode& code,
      const mir::Block& block, std::optional<mir::ExprId> value,
      mir::TypeId result)
      : unit_(&unit),
        code_(&code),
        region_{
            .block = &block,
            .positions = {},
            .steps = {},
            .value = value,
            .result = result,
            .opening = {},
            .operands = {},
            .operand_at = {}} {
  }

  // The write, where the block holds one from its step `first` on.
  auto Read(std::size_t first) -> std::optional<WriteRegion> {
    const mir::Block& block = *region_.block;
    region_.steps = std::span(block.root_stmts).subspan(first);
    const auto& opened =
        std::get<mir::LocalDeclStmt>(block.stmts.Get(region_.steps[0]).data);
    if (!opened.init.has_value() ||
        !OpensAWrite(*unit_, block.exprs.Get(*opened.init))) {
      return std::nullopt;
    }
    region_.opening = *opened.init;
    ReadPositions(std::span(block.root_stmts).first(first));
    for (const mir::StmtId step : region_.steps) {
      Step(block, block.stmts.Get(step));
    }
    if (region_.value.has_value()) {
      Node(block, *region_.value);
    }
    if (!readable_) {
      return std::nullopt;
    }
    return std::move(region_);
  }

 private:
  // Takes each declaration of `ahead`, the steps before the write opens, that
  // holds a position no other of them names.
  void ReadPositions(std::span<const mir::StmtId> ahead) {
    const mir::Block& block = *region_.block;
    for (const mir::StmtId at : ahead) {
      const auto* declared =
          std::get_if<mir::LocalDeclStmt>(&block.stmts.Get(at).data);
      if (declared == nullptr || !declared->init.has_value() ||
          !ConvertsAnIndex(block, *declared->init) ||
          std::ranges::any_of(ahead, [&](mir::StmtId step) {
            return NamesLocal(block, block.stmts.Get(step), declared->target);
          })) {
        continue;
      }
      std::vector<mir::ExprId> indices;
      AppendHanded(block, *declared->init, indices);
      for (const mir::ExprId index : indices) {
        const mir::TypeId type = block.exprs.Get(index).type;
        region_.operand_at.emplace(
            NodeIn{&block, index}, region_.operands.size());
        region_.operands.push_back(
            Operand{
                .block = &block,
                .node = index,
                .type = type,
                .passed = PassedAsLocal(type)});
      }
      region_.positions.push_back(at);
      within_.insert(declared->target);
    }
  }

  void Step(const mir::Block& block, const mir::Stmt& stmt) {
    if (const auto* declared = std::get_if<mir::LocalDeclStmt>(&stmt.data)) {
      within_.insert(declared->target);
      if (declared->init.has_value()) {
        HandedValue(block, *declared->init);
      }
    } else if (const auto* run = std::get_if<mir::ExprStmt>(&stmt.data)) {
      Node(block, run->expr);
    } else if (!std::holds_alternative<mir::EmptyStmt>(stmt.data)) {
      readable_ = false;
    }
  }

  // The node `id` of `block`, taken as a value something keeps or is handed,
  // where a constant is as good as any other value.
  void HandedValue(const mir::Block& block, mir::ExprId id) {
    const mir::Expr& expr = block.exprs.Get(id);
    const auto* named = std::get_if<mir::ReferenceExpr>(&expr.data);
    const auto* constant = named != nullptr
                               ? std::get_if<mir::ConstantRef>(&named->target)
                               : nullptr;
    if (constant == nullptr || !unit_->types.Get(expr.type).IsIntegral()) {
      Node(block, id);
      return;
    }
    Name(
        block, id, constants_, constant->constant,
        IsOneQuantity(*unit_, expr.type) ? PassedAs::kValue
                                         : PassedAs::kReference);
  }

  void Node(const mir::Block& block, mir::ExprId id) {
    const mir::Expr& expr = block.exprs.Get(id);
    if (const std::optional<mir::LocalId> local =
            mir::ReferencedLocal(expr.data)) {
      if (!within_.contains(*local)) {
        Name(block, id, locals_, *local, PassedAsLocal(expr.type));
      }
      return;
    }
    if (std::holds_alternative<mir::ClosureExpr>(expr.data) ||
        std::holds_alternative<mir::AwaitExpr>(expr.data) ||
        std::holds_alternative<mir::WaitExpr>(expr.data)) {
      readable_ = false;
      return;
    }
    if (ChangesWhatItIsHanded(block, expr)) {
      readable_ = false;
      return;
    }
    if (const auto* steps = std::get_if<mir::BlockExpr>(&expr.data)) {
      const mir::Block& nested = block.child_scopes.Get(steps->scope);
      for (const mir::StmtId step : nested.root_stmts) {
        Step(nested, nested.stmts.Get(step));
      }
      Node(nested, steps->value);
      return;
    }
    const std::optional<mir::ExprId> through = ReachedThrough(expr.data);
    const bool hands_values =
        std::holds_alternative<mir::CallExpr>(expr.data) ||
        std::holds_alternative<mir::AssignExpr>(expr.data);
    mir::ForEachOperand(expr.data, [&](mir::ExprId operand, mir::OperandUse) {
      if (hands_values && operand != through) {
        HandedValue(block, operand);
      } else {
        Node(block, operand);
      }
    });
  }

  // Whether `expr` changes a local of the body declared ahead of the write, or
  // takes what it holds away, which the body would then have to see.
  [[nodiscard]] auto ChangesWhatItIsHanded(
      const mir::Block& block, const mir::Expr& expr) const -> bool {
    const auto of_the_body = [&](mir::ExprId place) {
      const std::optional<mir::PlaceBase> base =
          mir::BaseOfPlace(unit_->types, block, place);
      const auto* local =
          base.has_value() ? std::get_if<mir::LocalId>(&*base) : nullptr;
      return local != nullptr && !within_.contains(*local) &&
             PassedAsLocal(code_->locals.Get(*local).type) !=
                 PassedAs::kAddress;
    };
    if (const auto* write = std::get_if<mir::AssignExpr>(&expr.data)) {
      return of_the_body(write->target);
    }
    if (const auto* move = std::get_if<mir::MoveExpr>(&expr.data)) {
      return of_the_body(move->operand);
    }
    if (const auto* address = std::get_if<mir::AddressOfExpr>(&expr.data)) {
      return of_the_body(address->operand);
    }
    if (const auto* borrow = std::get_if<mir::BorrowExpr>(&expr.data)) {
      switch (
          unit_->types.Get(expr.type).Get<mir::ReferenceType>().mutability) {
        case support::Mutability::kMutable:
          return of_the_body(borrow->operand);
        case support::Mutability::kReadOnly:
          return false;
      }
      throw InternalError("mir_transform: unknown mutability");
    }
    return false;
  }

  // Storage that has no value to read, or whose value has one owner, is handed
  // by where it lies.
  [[nodiscard]] auto PassedAsLocal(mir::TypeId type) const -> PassedAs {
    if (unit_->types.Get(type).IsAddressOnly()) {
      return PassedAs::kAddress;
    }
    switch (mir::ValueMovability(unit_->types, type)) {
      case support::Movability::kCopyable:
        return IsOneQuantity(*unit_, type) ? PassedAs::kValue
                                           : PassedAs::kReference;
      case support::Movability::kMovable:
      case support::Movability::kImmovable:
        return PassedAs::kAddress;
    }
    throw InternalError("mir_transform: unknown movability");
  }

  // The node `id` of `block` names the operand `of`, which is handed once
  // however many nodes name it.
  template <typename Named>
  void Name(
      const mir::Block& block, mir::ExprId id,
      std::map<Named, std::size_t>& named, Named of, PassedAs passed) {
    const mir::TypeId type = block.exprs.Get(id).type;
    if (!MayBeHanded(*unit_, type)) {
      readable_ = false;
      return;
    }
    const auto [found, added] = named.emplace(of, region_.operands.size());
    if (added) {
      region_.operands.push_back(
          Operand{.block = &block, .node = id, .type = type, .passed = passed});
    }
    region_.operand_at.emplace(NodeIn{&block, id}, found->second);
  }

  const mir::CompilationUnit* unit_;
  const mir::CallableCode* code_;
  WriteRegion region_;
  // The locals the steps read so far declare.
  std::set<mir::LocalId> within_;
  std::map<mir::LocalId, std::size_t> locals_;
  std::map<mir::ConstantId, std::size_t> constants_;
  bool readable_ = true;
};

// The first step of `block` declaring a local that holds a write in progress.
auto FirstHeldWrite(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    const mir::Block& block) -> std::optional<std::size_t> {
  for (std::size_t at = 0; at < block.root_stmts.size(); ++at) {
    const auto* declared = std::get_if<mir::LocalDeclStmt>(
        &block.stmts.Get(block.root_stmts[at]).data);
    if (declared != nullptr && IsWriteInProgress(unit.types.Get(
                                   code.locals.Get(declared->target).type))) {
      return at;
    }
  }
  return std::nullopt;
}

// What the function takes for one operand of the write: the parameter, what it
// stands for and how it arrives.
struct Parameter {
  mir::LocalId local{};
  mir::TypeId declared{};
  mir::TypeId type{};
  PassedAs passed{};
};

// The type a parameter arrives as.
auto DeclaredAs(
    const mir::CompilationUnit& unit, mir::TypeId type, PassedAs passed)
    -> mir::TypeId {
  switch (passed) {
    case PassedAs::kValue:
    case PassedAs::kHandedOver:
      return type;
    case PassedAs::kReference:
      return unit.types.Intern(
          mir::Type{mir::ReferenceType{
              .referent = type, .mutability = support::Mutability::kReadOnly}});
    case PassedAs::kAddress:
      return mir::BorrowedPointerTo(
          unit.types, type, support::Mutability::kMutable);
  }
  throw InternalError("mir_transform: unknown way to hand a value over");
}

// The storage a parameter stands for.
auto PlaceOf(
    const mir::CompilationUnit& unit, mir::Builder block,
    const Parameter& parameter) -> mir::Expr {
  switch (parameter.passed) {
    case PassedAs::kValue:
    case PassedAs::kHandedOver:
      return mir::MakeLocalRefExpr(parameter.local, parameter.type);
    case PassedAs::kReference:
    case PassedAs::kAddress:
      return mir::MakeDerefExpr(
          block.DerefOperand(
              unit.types,
              block.LocalPlace(parameter.local, parameter.declared)),
          parameter.type);
  }
  throw InternalError("mir_transform: unknown way to hand a value over");
}

// Whether a step of `region` holds a designation of a tagged union's member, or
// of a component of one. The tag is checked for the write as such a step runs
// (LRM 11.9), and the member lies at no address of its own that a pointer could
// hold in the designation's place. An element of the member does.
auto HoldsATaggedMember(const WriteRegion& region) -> bool {
  const mir::Block& block = *region.block;
  const auto designates_one = [&](mir::ExprId id) {
    for (;;) {
      const mir::Expr& expr = block.exprs.Get(id);
      if (mir::RequiredTagOf(expr).has_value()) {
        return true;
      }
      const auto* call = std::get_if<mir::CallExpr>(&expr.data);
      const auto* direct =
          call != nullptr ? std::get_if<mir::Direct>(&call->callee) : nullptr;
      if (direct == nullptr || !direct->part.has_value()) {
        return false;
      }
      id = *direct->receiver;
    }
  };
  return std::ranges::any_of(region.steps, [&](mir::StmtId step) {
    const auto* declared =
        std::get_if<mir::LocalDeclStmt>(&block.stmts.Get(step).data);
    return declared != nullptr && declared->init.has_value() &&
           designates_one(*declared->init);
  });
}

// A function of a write being built: its parameters, one for each operand of
// `region`, and the locals of the region it declares again as its own.
class RegionFunction {
 public:
  RegionFunction(
      const mir::CompilationUnit& unit, const mir::CallableCode& from,
      const WriteRegion& region, std::span<const PassedAs> passed)
      : unit_(&unit),
        from_(&from),
        region_(&region),
        code_(mir::CallableCode::Defined(source::SpanId{})) {
    code_.result_type = region.result;
    for (std::size_t at = 0; at < region.operands.size(); ++at) {
      const mir::TypeId type = region.operands[at].type;
      const mir::TypeId declared = DeclaredAs(unit, type, passed[at]);
      const mir::LocalId local = code_.AddLocal(declared);
      code_.params.push_back(local);
      parameters_.push_back(
          Parameter{
              .local = local,
              .declared = declared,
              .type = type,
              .passed = passed[at]});
    }
  }

  // `expr`, a node of the block `rebuild` builds from, with each operand that
  // computes nothing built for it alone. Nodes of the write may share such an
  // operand, and what stands for it here may read a parameter that says where a
  // value lies, which is an evaluation and so belongs to one node.
  [[nodiscard]] auto WithOperandsOfItsOwn(
      BlockRebuild& rebuild, const mir::Expr& expr) const -> mir::Expr {
    return mir::Expr{
        .data = rebuild.WithOperandsTaken(
            expr.data,
            [&](mir::ExprId operand) {
              return mir::EvaluatesNothing(*unit_, rebuild.From(), operand)
                         ? rebuild.Afresh(operand)
                         : rebuild.Expr(operand);
            }),
        .type = expr.type};
  }

  // What stands for the node `id` of the block `rebuild` builds from, where it
  // names an operand of the write or a local the function declares again.
  auto Named(BlockRebuild& rebuild, mir::ExprId id)
      -> std::optional<mir::Expr> {
    const mir::Expr& expr = rebuild.From().exprs.Get(id);
    if (const Parameter* parameter = ParameterFor(rebuild.From(), id)) {
      mir::Expr place = PlaceOf(*unit_, rebuild.Builder(), *parameter);
      if (mir::IsPlace(expr.data)) {
        return place;
      }
      const mir::ExprId held = rebuild.Add(std::move(place));
      if (parameter->passed == PassedAs::kHandedOver) {
        return mir::Expr{
            .data = mir::MoveExpr{.operand = held}, .type = parameter->type};
      }
      return mir::MakeCopyExpr(held, parameter->type);
    }
    // One node may name a constant both for its value and to be borrowed, and
    // what is borrowed is the parameter, never the value read out of it.
    if (const auto* borrow = std::get_if<mir::BorrowExpr>(&expr.data)) {
      if (const Parameter* parameter =
              ParameterFor(rebuild.From(), borrow->operand)) {
        const mir::ExprId place =
            rebuild.Add(PlaceOf(*unit_, rebuild.Builder(), *parameter));
        return mir::Expr{
            .data = mir::BorrowExpr{.operand = place}, .type = expr.type};
      }
    }
    if (const std::optional<mir::LocalId> local =
            mir::ReferencedLocal(expr.data)) {
      return mir::MakeLocalRefExpr(declared_.at(*local), expr.type);
    }
    return std::nullopt;
  }

  // The declaration of a local of the region as one of the function's.
  auto Declaration(BlockRebuild& rebuild, const mir::LocalDeclStmt& stmt)
      -> mir::StmtData {
    mir::LocalDeclStmt declared{.target = {}, .init = std::nullopt};
    if (stmt.init.has_value()) {
      declared.init = rebuild.Evaluation(*stmt.init);
    }
    declared.target = AddLocal(from_->locals.Get(stmt.target).type);
    declared_.emplace(stmt.target, declared.target);
    return declared;
  }

  auto AddLocal(mir::TypeId type) -> mir::LocalId {
    return code_.AddLocal(type);
  }

  // The region's steps, and its value returned where it has one, appended to
  // `stmts`.
  void AppendRegion(BlockRebuild& rebuild, std::vector<mir::StmtId>& stmts) {
    std::ranges::copy(
        rebuild.Stmts(region_->positions), std::back_inserter(stmts));
    std::ranges::copy(rebuild.Stmts(region_->steps), std::back_inserter(stmts));
    if (!region_->value.has_value()) {
      return;
    }
    const mir::ExprId value = rebuild.Evaluation(*region_->value);
    stmts.push_back(
        ReturnsNothing() ? rebuild.Add(mir::ExprStmt{.expr = value})
                         : rebuild.Add(mir::ReturnStmt{.value = value}));
  }

  [[nodiscard]] auto ReturnsNothing() const -> bool {
    return unit_->types.Get(region_->result).Is<mir::VoidType>();
  }

  [[nodiscard]] auto Parameters() const -> std::span<const Parameter> {
    return parameters_;
  }

  auto Finish(BlockRebuild&& rebuild, std::vector<mir::StmtId> stmts)
      -> mir::CallableCode {
    code_.body = std::move(rebuild).Finish(std::move(stmts));
    return std::move(code_);
  }

 private:
  // The parameter standing for the node `id` of `block`, where that names an
  // operand of the write.
  [[nodiscard]] auto ParameterFor(const mir::Block& block, mir::ExprId id) const
      -> const Parameter* {
    const auto operand = region_->operand_at.find(NodeIn{&block, id});
    return operand != region_->operand_at.end()
               ? &parameters_.at(operand->second)
               : nullptr;
  }

  const mir::CompilationUnit* unit_;
  const mir::CallableCode* from_;
  const WriteRegion* region_;
  mir::CallableCode code_;
  std::vector<Parameter> parameters_;
  std::map<mir::LocalId, mir::LocalId> declared_;
};

// The function that makes the write as the program states it, opening it on
// what it is written through, which then hears of it.
auto TellingFunction(
    const mir::CompilationUnit& unit, const mir::CallableCode& from,
    const WriteRegion& region, std::span<const PassedAs> passed)
    -> mir::CallableCode {
  RegionFunction function(unit, from, region, passed);
  const RebuildRules rules{
      .expr = [&](BlockRebuild& rebuild,
                  mir::ExprId id) -> std::optional<mir::Expr> {
        std::optional<mir::Expr> named = function.Named(rebuild, id);
        return named.has_value() ? std::move(named)
                                 : function.WithOperandsOfItsOwn(
                                       rebuild, rebuild.From().exprs.Get(id));
      },
      .stmt = [&](BlockRebuild& rebuild,
                  const mir::Stmt& stmt) -> std::optional<mir::StmtData> {
        const auto* declared = std::get_if<mir::LocalDeclStmt>(&stmt.data);
        return declared != nullptr
                   ? std::optional{function.Declaration(rebuild, *declared)}
                   : std::nullopt;
      }};
  BlockRebuild rebuild(unit.types, *region.block, rules, source::SpanId{});
  std::vector<mir::StmtId> stmts;
  function.AppendRegion(rebuild, stmts);
  return function.Finish(std::move(rebuild), std::move(stmts));
}

// Where a part a write designated lies in a variable nothing watches: the
// storage a pointer held by a local reaches, then fields of it.
struct HeldPlace {
  mir::LocalId pointer{};
  mir::TypeId pointer_type{};
  mir::TypeId referent{};
  std::vector<std::pair<mir::FieldRef, mir::TypeId>> fields;
};

// The write made on the storage of a variable nothing watches, as a write of a
// variable that nothing could watch is: each place it designated is the part
// of that storage the designation names.
class InPlaceWrite {
 public:
  // `held` is the local holding where the variable's value of `value` lies.
  InPlaceWrite(
      const mir::CompilationUnit& unit, RegionFunction& function,
      mir::LocalId held, mir::TypeId value)
      : unit_(&unit),
        function_(&function),
        whole_{
            .pointer = held,
            .pointer_type = mir::BorrowedPointerTo(
                unit.types, value, support::Mutability::kMutable),
            .referent = value,
            .fields = {}} {
  }

  auto Node(BlockRebuild& rebuild, mir::ExprId id) -> std::optional<mir::Expr> {
    const mir::Block& from = rebuild.From();
    const mir::Expr& expr = from.exprs.Get(id);
    if (IsWriteInProgress(unit_->types.Get(expr.type))) {
      throw InternalError(
          "mir_transform: a write uses itself where no place stands for it -- "
          "please report this as a bug");
    }
    if (std::optional<mir::Expr> named = function_->Named(rebuild, id)) {
      return named;
    }
    if (const auto* landed = std::get_if<mir::DerefExpr>(&expr.data);
        landed != nullptr && IsDesignation(from, landed->pointer)) {
      return Designated(rebuild, landed->pointer);
    }
    if (const auto* bits = std::get_if<mir::SliceExpr>(&expr.data);
        bits != nullptr && IsDesignation(from, bits->receiver)) {
      const mir::ExprId start = rebuild.Expr(bits->start);
      return mir::MakeSliceExpr(
          rebuild.Add(Designated(rebuild, bits->receiver)), start, expr.type,
          bits->required_tag);
    }
    if (const auto* call = std::get_if<mir::CallExpr>(&expr.data)) {
      const auto* direct = std::get_if<mir::Direct>(&call->callee);
      if (mir::DirectBuiltinFn(*call) == support::BuiltinFn::kSet &&
          IsDesignation(from, mir::ReceiverOf(*call))) {
        const mir::ExprId value = rebuild.Expr(call->arguments.at(0));
        return mir::MakeAssignExpr(
            unit_->builtins,
            rebuild.Add(Designated(rebuild, mir::ReceiverOf(*call))), value);
      }
      if (direct != nullptr &&
          mir::RunWrittenOnDesignation(*unit_, from, *direct) != nullptr) {
        return RunWritten(rebuild, *call, *direct, expr.type);
      }
    }
    return function_->WithOperandsOfItsOwn(rebuild, expr);
  }

  // The write itself needs no local once nothing hears of it, and a place it
  // designated is held as where that place lies.
  auto Statement(BlockRebuild& rebuild, const mir::Stmt& stmt)
      -> std::optional<mir::StmtData> {
    const auto* declared = std::get_if<mir::LocalDeclStmt>(&stmt.data);
    if (declared == nullptr || !declared->init.has_value()) {
      return std::nullopt;
    }
    const mir::Block& from = rebuild.From();
    if (OpensAWrite(*unit_, from.exprs.Get(*declared->init))) {
      return mir::EmptyStmt{};
    }
    if (IsDesignation(from, *declared->init)) {
      designated_.emplace(declared->target, Held(rebuild, *declared->init));
      return mir::EmptyStmt{};
    }
    return function_->Declaration(rebuild, *declared);
  }

 private:
  [[nodiscard]] auto IsDesignation(const mir::Block& from, mir::ExprId id) const
      -> bool {
    return unit_->types.Get(from.exprs.Get(id).type).DereferencesToLanding();
  }

  // One step a designation takes within what it is taken on: the element an
  // entry reaches, or a field.
  struct ElementStep {
    support::BuiltinFn entry;
    mir::ExprId coordinate;
  };
  using Step = std::variant<ElementStep, mir::FieldRef>;

  // The step the call `call` designates its part by.
  static auto StepOf(const mir::CallExpr& call) -> Step {
    if (const std::optional<mir::CallPart>& part =
            std::get<mir::Direct>(call.callee).part) {
      return std::visit(
          Overloaded{
              [](const base::ComponentIndex& position) -> Step {
                return mir::FieldRef{
                    mir::ComponentFieldTarget{.position = position}};
              },
              [](const mir::TagCheckedMemberTarget& member) -> Step {
                return mir::FieldRef{member};
              },
              [](const mir::ClassFieldTarget&) -> Step {
                throw InternalError(
                    "mir_transform: a write into a variable designates a "
                    "property of an object -- please report this as a bug");
              }},
          *part);
    }
    const std::optional<support::BuiltinFn> designates =
        mir::DirectBuiltinFn(call);
    if (designates == support::BuiltinFn::kDesignateElement ||
        designates == support::BuiltinFn::kDynamicArrayDesignateElement ||
        designates == support::BuiltinFn::kQueueDesignateElement) {
      return ElementStep{
          .entry = support::BuiltinFn::kElementMut,
          .coordinate = call.arguments.at(0)};
    }
    if (designates == support::BuiltinFn::kAssocDesignateElement) {
      return ElementStep{
          .entry = support::BuiltinFn::kAssocElementMut,
          .coordinate = call.arguments.at(0)};
    }
    throw InternalError(
        "mir_transform: a write designates a part by an entry reaching no "
        "element -- please report this as a bug");
  }

  // The place `held` is.
  auto PlaceAt(BlockRebuild& rebuild, const HeldPlace& held) const
      -> mir::Expr {
    mir::Builder block = rebuild.Builder();
    mir::Expr place = mir::MakeDerefExpr(
        block.DerefOperand(
            unit_->types, block.LocalPlace(held.pointer, held.pointer_type)),
        held.referent);
    for (const auto& [field, type] : held.fields) {
      place =
          mir::MakeFieldAccessExpr(block.Add(std::move(place)), field, type);
    }
    return place;
  }

  // Where the element `step` of the place `whole` lies.
  auto ElementAt(
      BlockRebuild& rebuild, const ElementStep& step, mir::Expr whole,
      mir::TypeId element) const -> mir::Expr {
    const mir::ExprId coordinate = rebuild.Expr(step.coordinate);
    return mir::MakeElementAccess(
        *unit_, rebuild.Builder(),
        mir::ElementAccess{
            .entry = step.entry,
            .coordinate = coordinate,
            .mutability = support::Mutability::kMutable},
        rebuild.Add(std::move(whole)), element);
  }

  // The place the designation `id` designates.
  auto Designated(BlockRebuild& rebuild, mir::ExprId id) -> mir::Expr {
    const mir::Expr& expr = rebuild.From().exprs.Get(id);
    const std::optional<DesignatedBy> by = DesignatedByAt(expr);
    if (!by.has_value()) {
      return PlaceAt(rebuild, WholeOrHeldBy(expr));
    }
    const mir::TypeId part = unit_->types.Get(expr.type).ValueType();
    mir::Expr whole = Designated(rebuild, by->taken_on);
    return std::visit(
        Overloaded{
            [&](const ElementStep& step) {
              return mir::MakeDerefExpr(
                  rebuild.Add(ElementAt(rebuild, step, std::move(whole), part)),
                  part);
            },
            [&](const mir::FieldRef& field) {
              return mir::MakeFieldAccessExpr(
                  rebuild.Add(std::move(whole)), field, part);
            }},
        by->step);
  }

  // The same place reached once and held: where an element lies is found, and
  // an entry it names made, as the declaration of the designation runs.
  auto Held(BlockRebuild& rebuild, mir::ExprId id) -> HeldPlace {
    const mir::Expr& expr = rebuild.From().exprs.Get(id);
    const std::optional<DesignatedBy> by = DesignatedByAt(expr);
    if (!by.has_value()) {
      return WholeOrHeldBy(expr);
    }
    const mir::TypeId part = unit_->types.Get(expr.type).ValueType();
    HeldPlace whole = Held(rebuild, by->taken_on);
    return std::visit(
        Overloaded{
            [&](const ElementStep& step) {
              const mir::ExprId element = rebuild.Add(
                  ElementAt(rebuild, step, PlaceAt(rebuild, whole), part));
              const mir::TypeId pointer = rebuild.To().exprs.Get(element).type;
              const mir::LocalId held = function_->AddLocal(pointer);
              rebuild.Precede(rebuild.Add(
                  mir::StmtData{
                      mir::LocalDeclStmt{.target = held, .init = element}}));
              return HeldPlace{
                  .pointer = held,
                  .pointer_type = pointer,
                  .referent = part,
                  .fields = {}};
            },
            [&](const mir::FieldRef& field) {
              whole.fields.emplace_back(field, part);
              return std::move(whole);
            }},
        by->step);
  }

  // What a designation designates by a step taken on another: the other, and
  // the step. Nothing for one that is the whole or that a local holds.
  struct DesignatedBy {
    mir::ExprId taken_on{};
    Step step;
  };
  static auto DesignatedByAt(const mir::Expr& expr)
      -> std::optional<DesignatedBy> {
    const auto* call = std::get_if<mir::CallExpr>(&expr.data);
    if (call == nullptr ||
        mir::DirectBuiltinFn(*call) == support::BuiltinFn::kDesignateWhole) {
      return std::nullopt;
    }
    return DesignatedBy{
        .taken_on = mir::ReceiverOf(*call), .step = StepOf(*call)};
  }

  // The place of the whole, or the one a local of the region holds.
  [[nodiscard]] auto WholeOrHeldBy(const mir::Expr& expr) const -> HeldPlace {
    if (mir::BuiltinCallOf(expr, support::BuiltinFn::kDesignateWhole) !=
        nullptr) {
      return whole_;
    }
    const std::optional<mir::LocalId> local = mir::ReferencedLocal(expr.data);
    if (!local.has_value()) {
      throw InternalError(
          "mir_transform: a place a write designates is reached through no "
          "step and held by no local -- please report this as a bug");
    }
    return designated_.at(*local);
  }

  // The write of a run of elements, made on the array where it lies.
  auto RunWritten(
      BlockRebuild& rebuild, const mir::CallExpr& call,
      const mir::Direct& direct, mir::TypeId type) -> mir::Expr {
    std::vector<mir::ExprId> arguments;
    for (const mir::ExprId argument : call.arguments) {
      arguments.push_back(rebuild.Expr(argument));
    }
    mir::Expr array = Designated(rebuild, *direct.receiver);
    const mir::TypeId reference = unit_->types.Intern(
        mir::Type{mir::ReferenceType{
            .referent = array.type,
            .mutability = support::Mutability::kMutable}});
    return mir::MakeCallExpr(
        mir::Direct{
            .target = direct.target,
            .receiver = rebuild.Add(
                mir::Expr{
                    .data =
                        mir::BorrowExpr{
                            .operand = rebuild.Add(std::move(array))},
                    .type = reference})},
        std::move(arguments), type);
  }

  const mir::CompilationUnit* unit_;
  RegionFunction* function_;
  HeldPlace whole_;
  std::map<mir::LocalId, HeldPlace> designated_;
};

// The function that makes the write where the variable's value lies while
// nothing watches it, and hands it whole to `telling` otherwise.
auto AskingFunction(
    const mir::CompilationUnit& unit, const mir::CallableCode& from,
    const WriteRegion& region, std::span<const PassedAs> passed,
    mir::CallableId telling, std::span<const PassedAs> told_passed)
    -> mir::CallableCode {
  RegionFunction function(unit, from, region, passed);
  const mir::ExprId owner = mir::ReceiverOf(
      std::get<mir::CallExpr>(region.block->exprs.Get(region.opening).data));
  const mir::TypeId value =
      unit.types.Get(region.block->exprs.Get(owner).type).ValueType();
  const mir::TypeId pointer =
      mir::BorrowedPointerTo(unit.types, value, support::Mutability::kMutable);
  const mir::LocalId held = function.AddLocal(pointer);
  InPlaceWrite in_place(unit, function, held, value);
  const RebuildRules rules{
      .expr = [&](BlockRebuild& rebuild,
                  mir::ExprId id) { return in_place.Node(rebuild, id); },
      .stmt =
          [&](BlockRebuild& rebuild, const mir::Stmt& stmt) {
            return in_place.Statement(rebuild, stmt);
          }};
  BlockRebuild rebuild(unit.types, *region.block, rules, source::SpanId{});

  std::vector<mir::StmtId> stmts;
  const mir::ExprId variable = rebuild.Expr(owner);
  stmts.push_back(rebuild.Add(
      mir::StmtData{mir::LocalDeclStmt{
          .target = held,
          .init = rebuild.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kUnwatchedContents,
                      .receiver = variable},
                  {}, pointer))}}));

  mir::Block watched;
  mir::Builder arm(watched, source::SpanId{});
  std::vector<mir::ExprId> handed;
  for (std::size_t at = 0; at < told_passed.size(); ++at) {
    const Parameter& parameter = function.Parameters()[at];
    if (parameter.passed == told_passed[at]) {
      handed.push_back(arm.ReadLocal(parameter.local, parameter.declared));
    } else {
      handed.push_back(
          mir::Borrow(
              unit, arm, arm.LocalPlace(parameter.local, parameter.declared)));
    }
  }
  const mir::ExprId told = arm.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = mir::CallableTarget{.callable = telling}},
          std::move(handed), region.result));
  if (function.ReturnsNothing()) {
    arm.AppendStmt(mir::ExprStmt{.expr = told});
    arm.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  } else {
    arm.AppendStmt(mir::ReturnStmt{.value = told});
  }
  mir::Builder body = rebuild.Builder();
  const mir::ExprId is_watched = body.Add(
      mir::Expr{
          .data =
              mir::BinaryExpr{
                  .op = mir::BinaryOp::kEquality,
                  .lhs = body.ReadLocal(held, pointer),
                  .rhs = body.Add(
                      mir::Expr{.data = mir::NullLiteral{}, .type = pointer})},
          .type = unit.builtins.machine_bool});
  stmts.push_back(rebuild.Add(
      mir::StmtData{mir::IfStmt{
          .condition = is_watched,
          .then_scope = rebuild.Add(std::move(watched)),
          .else_scope = std::nullopt}}));
  function.AppendRegion(rebuild, stmts);
  return function.Finish(std::move(rebuild), std::move(stmts));
}

// Every piece of source `block`, or a block nested in it, names for something
// that reports where it was written. A store made from no text names none, and
// reports nowhere.
void CollectReports(
    const mir::CompilationUnit& unit, const mir::Block& block,
    std::set<source::SpanId>& reports) {
  mir::VisitExprs(block, [&](mir::ExprId, const mir::Expr& expr) {
    if (const std::optional<source::SpanId> at =
            mir::ReportSpan(unit, block, expr);
        at.has_value() && at->IsValid()) {
      reports.insert(*at);
    }
  });
  for (const mir::Block& nested : block.child_scopes) {
    CollectReports(unit, nested, reports);
  }
}

// `block`, naming no piece of source: what stands for every write of one shape
// was written at none of them.
auto WithoutSpans(const mir::Block& block) -> mir::Block {
  mir::Block stripped;
  for (const mir::Expr& expr : block.exprs) {
    stripped.exprs.Add(mir::Expr{.data = expr.data, .type = expr.type});
  }
  for (const mir::Stmt& stmt : block.stmts) {
    stripped.stmts.Add(mir::Stmt{.data = stmt.data});
  }
  for (const mir::Block& nested : block.child_scopes) {
    stripped.child_scopes.Add(WithoutSpans(nested));
  }
  stripped.root_stmts = block.root_stmts;
  return stripped;
}

// Writes the code of a function as bytes two functions share exactly where
// they do the same, so equal shapes are found by looking the bytes up. Every id
// in it is one the unit gives out once for each thing it names, or a position
// in the function's own pools.
class ShapeEncoder : public base::Encoder {
 public:
  using base::Encoder::Interpret;

  void Interpret(const mir::FloatingLiteral& literal) {
    AddNumber(std::bit_cast<std::uint64_t>(literal.value));
  }
};

// A call standing for one write: the function, and how it takes each operand.
struct OutlinedWrite {
  mir::CallableId function{};
  std::vector<PassedAs> passed;
  // The piece of source the call stands at, where the write reports what goes
  // wrong in it.
  std::optional<source::SpanId> reports_at;
};

// The functions the unit declares for its writes, one for each shape a write
// has among the code that may name it.
class WriteFunctions {
 public:
  explicit WriteFunctions(mir::CompilationUnit& unit) : unit_(&unit) {
  }

  // The function for `region`, a write of the code `from`, declared by the
  // class `owner` or by the unit's namespace where there is none. Nothing for a
  // write that reports at more than one piece of source, which one call cannot
  // hand on.
  auto For(
      const mir::CallableCode& from, const WriteRegion& region,
      std::optional<mir::ClassId> owner) -> std::optional<OutlinedWrite> {
    std::vector<PassedAs> passed;
    for (const Operand& operand : region.operands) {
      passed.push_back(operand.passed);
    }
    const bool asks = MayAsk(region);
    std::vector<PassedAs> told_passed = passed;
    if (asks) {
      std::ranges::replace(
          told_passed, PassedAs::kHandedOver, PassedAs::kReference);
    }
    mir::CallableCode told = TellingFunction(*unit_, from, region, told_passed);
    std::set<source::SpanId> reports;
    CollectReports(*unit_, told.Body(), reports);
    if (reports.size() > 1) {
      return std::nullopt;
    }
    MakeShareable(told, !reports.empty());

    ShapeEncoder shape;
    base::Encode(shape, passed);
    base::Encode(shape, told);
    const auto [found, added] =
        functions_[owner].try_emplace(shape.Bytes(), mir::CallableId{});
    if (added) {
      // Beside a function that asks first, this one is what seldom runs, and
      // repeated where that one is called it would be most of the caller.
      told.never_inline = asks;
      found->second = Declare(owner, std::move(told));
      if (asks) {
        mir::CallableCode asking = AskingFunction(
            *unit_, from, region, passed, found->second, told_passed);
        MakeShareable(asking, !reports.empty());
        found->second = Declare(owner, std::move(asking));
      }
    }
    return OutlinedWrite{
        .function = found->second,
        .passed = std::move(passed),
        .reports_at =
            reports.empty() ? std::nullopt : std::optional{*reports.begin()}};
  }

 private:
  // Whether what `region` is opened on answers whether anything watches it, and
  // the write can then be made where the value lies.
  [[nodiscard]] auto MayAsk(const WriteRegion& region) const -> bool {
    const mir::CallExpr* opened = mir::BuiltinCallOf(
        region.block->exprs.Get(region.opening),
        support::BuiltinFn::kOpenForWrite);
    return opened != nullptr && !HoldsATaggedMember(region) &&
           unit_->types
               .Get(region.block->exprs.Get(mir::ReceiverOf(*opened)).type)
               .Defines(support::BuiltinFn::kUnwatchedContents);
  }

  // Makes `code` what every write of its shape shares, taking where the write
  // was written from its caller where something in it reports there.
  void MakeShareable(mir::CallableCode& code, bool reports) const {
    code.body = WithoutSpans(code.Body());
    if (reports) {
      const mir::LocalId location =
          code.AddLocal(unit_->builtins.source_location);
      code.params.push_back(location);
      code.caller_location = location;
    }
  }

  auto Declare(std::optional<mir::ClassId> owner, mir::CallableCode code)
      -> mir::CallableId {
    return owner.has_value()
               ? unit_->AddClassCallable(*owner, std::nullopt, std::move(code))
               : unit_->AddNamespaceCallable(std::move(code));
  }

  mir::CompilationUnit* unit_;
  std::map<
      std::optional<mir::ClassId>,
      std::unordered_map<std::string, mir::CallableId>>
      functions_;
};

// The rewrite of one body: each write into part of something becomes a call.
class WriteOutliner {
 public:
  WriteOutliner(
      const mir::CompilationUnit& unit, WriteFunctions& functions,
      const mir::CallableCode& code, std::optional<mir::ClassId> owner)
      : unit_(&unit),
        functions_(&functions),
        code_(&code),
        owner_(owner),
        order_(unit.types, code.Body()),
        locals_(code.locals) {
  }

  auto Rewritten() -> mir::CallableCode {
    const RebuildRules rules{
        .expr = [this](
                    BlockRebuild& rebuild,
                    mir::ExprId id) { return Node(rebuild, id); },
        .stmt =
            [this](BlockRebuild& rebuild, const mir::Stmt& stmt) {
              return Statement(rebuild, stmt);
            }};
    mir::CallableCode rewritten = RebuildCode(unit_->types, *code_, rules);
    rewritten.locals = std::move(locals_);
    return rewritten;
  }

 private:
  auto Statement(BlockRebuild& rebuild, const mir::Stmt& stmt)
      -> std::optional<mir::StmtData> {
    const auto* steps = std::get_if<mir::BlockStmt>(&stmt.data);
    if (steps == nullptr) {
      return std::nullopt;
    }
    std::optional<CalledAfter> made = HeldWrite(
        rebuild, steps->scope, std::nullopt, unit_->builtins.void_type);
    if (!made.has_value()) {
      return std::nullopt;
    }
    made->steps.push_back(
        made->ahead.Add(mir::StmtData{mir::ExprStmt{.expr = made->call}}));
    return mir::BlockStmt{
        .scope =
            rebuild.Add(std::move(made->ahead).Finish(std::move(made->steps))),
        .break_label = steps->break_label};
  }

  auto Node(BlockRebuild& rebuild, mir::ExprId id) -> std::optional<mir::Expr> {
    const mir::Block& from = rebuild.From();
    const mir::Expr& expr = from.exprs.Get(id);
    if (const auto* steps = std::get_if<mir::BlockExpr>(&expr.data)) {
      std::optional<CalledAfter> made =
          HeldWrite(rebuild, steps->scope, steps->value, expr.type);
      if (!made.has_value()) {
        return std::nullopt;
      }
      return mir::Expr{
          .data =
              mir::BlockExpr{
                  .scope = rebuild.Add(
                      std::move(made->ahead).Finish(std::move(made->steps))),
                  .value = made->call},
          .type = expr.type};
    }
    if (!IsWholeWrite(*unit_, from, id)) {
      return std::nullopt;
    }
    const std::optional<WriteRegion> region =
        WholeWriteReader(*unit_, order_, from, id).Read();
    if (!region.has_value()) {
      return std::nullopt;
    }
    return CallFor(rebuild, *region, [&](const Operand& operand) {
      return rebuild.Expr(operand.node);
    });
  }

  // A block being built whose last act is the call of a write: the steps ahead
  // of the call, and the call.
  struct CalledAfter {
    BlockRebuild ahead;
    std::vector<mir::StmtId> steps;
    mir::ExprId call{};
  };

  // The block `at`, which yields `value` of `type` where it yields one, with
  // the write one of its locals holds made by a call.
  auto HeldWrite(
      BlockRebuild& rebuild, mir::BlockId at, std::optional<mir::ExprId> value,
      mir::TypeId type) -> std::optional<CalledAfter> {
    const mir::Block& scope = rebuild.From().child_scopes.Get(at);
    const std::optional<std::size_t> first =
        FirstHeldWrite(*unit_, *code_, scope);
    if (!first.has_value()) {
      return std::nullopt;
    }
    const std::optional<WriteRegion> region =
        HeldWriteReader(*unit_, *code_, scope, value, type).Read(*first);
    if (!region.has_value()) {
      return std::nullopt;
    }
    BlockRebuild ahead = rebuild.Within(scope);
    std::vector<mir::StmtId> stmts;
    std::map<mir::ExprId, mir::LocalId> indices;
    for (const mir::StmtId step : std::span(scope.root_stmts).first(*first)) {
      if (!std::ranges::contains(region->positions, step)) {
        std::ranges::copy(
            ahead.Stmts(std::span(&step, 1)), std::back_inserter(stmts));
        continue;
      }
      // The index is evaluated where the position it names was.
      std::vector<mir::ExprId> handed;
      AppendHanded(
          scope, *std::get<mir::LocalDeclStmt>(scope.stmts.Get(step).data).init,
          handed);
      for (const mir::ExprId index : handed) {
        const mir::LocalId held =
            locals_.Add(mir::LocalDecl{.type = scope.exprs.Get(index).type});
        indices.emplace(index, held);
        stmts.push_back(ahead.AddInPlaceOf(
            step, mir::LocalDeclStmt{
                      .target = held, .init = ahead.Evaluation(index)}));
      }
    }
    std::optional<mir::Expr> call =
        CallFor(ahead, *region, [&](const Operand& operand) {
          if (const auto held = indices.find(operand.node);
              operand.block == &scope && held != indices.end()) {
            return ahead.Builder().LocalPlace(held->second, operand.type);
          }
          const mir::Expr& named = operand.block->exprs.Get(operand.node);
          return ahead.Add(mir::Expr{.data = named.data, .type = named.type});
        });
    if (!call.has_value()) {
      return std::nullopt;
    }
    const mir::ExprId called = ahead.Add(*std::move(call));
    return CalledAfter{
        .ahead = std::move(ahead), .steps = std::move(stmts), .call = called};
  }

  // The call making the write `region`, `named` answering each operand's node
  // in the block being built.
  auto CallFor(
      BlockRebuild& rebuild, const WriteRegion& region, const auto& named)
      -> std::optional<mir::Expr> {
    const std::optional<OutlinedWrite> outlined =
        functions_->For(*code_, region, owner_);
    if (!outlined.has_value()) {
      return std::nullopt;
    }
    std::vector<mir::ExprId> handed;
    for (std::size_t at = 0; at < region.operands.size(); ++at) {
      handed.push_back(ArgumentFor(
          rebuild, named(region.operands[at]), outlined->passed[at]));
    }
    mir::Expr call = mir::MakeCallExpr(
        mir::Direct{
            .target = mir::CallableTarget{.callable = outlined->function}},
        std::move(handed), region.result);
    if (outlined->reports_at.has_value()) {
      call.span = *outlined->reports_at;
    }
    return call;
  }

  // What the call hands over for `operand`, a node of the block being built.
  auto ArgumentFor(BlockRebuild& rebuild, mir::ExprId operand, PassedAs passed)
      -> mir::ExprId {
    mir::Builder block = rebuild.Builder();
    switch (passed) {
      case PassedAs::kValue:
      case PassedAs::kHandedOver:
        return block.AsValue(unit_->types, operand);
      case PassedAs::kReference:
        return mir::Borrow(*unit_, block, operand);
      case PassedAs::kAddress:
        return block.Add(
            mir::MakeAddressOfExpr(
                operand, mir::BorrowedPointerTo(
                             unit_->types, block.Get(operand).type,
                             support::Mutability::kMutable)));
    }
    throw InternalError("mir_transform: unknown way to hand a value over");
  }

  const mir::CompilationUnit* unit_;
  WriteFunctions* functions_;
  const mir::CallableCode* code_;
  std::optional<mir::ClassId> owner_;
  mir::EvaluationOrder order_;
  // The body's locals, then those holding an index a write is handed.
  base::Arena<mir::LocalDecl, mir::LocalId> locals_;
};

// Whether `code` opens a write.
auto OpensAnyWrite(
    const mir::CompilationUnit& unit, const mir::CallableCode& code) -> bool {
  return code.body.has_value() &&
         mir::AnyExpr(
             *code.body,
             [&](const mir::Block&, mir::ExprId, const mir::Expr& expr) {
               return OpensAWrite(unit, expr);
             });
}

// Where a function the code of `callable` calls is declared: a definition
// several artifacts share may name nothing one of them keeps to itself, so what
// a class's shared code calls is the class's own, and any other code calls one
// of the unit's namespace. Nothing for shared code no class declares.
struct FunctionHome {
  std::optional<mir::ClassId> owner;
};
auto FunctionHomeOf(const mir::CompilationUnit& unit, mir::CallableId callable)
    -> std::optional<FunctionHome> {
  switch (mir::LinkageOf(
      unit, mir::CodeSource{mir::CallableTarget{.callable = callable}})) {
    case support::Linkage::kInternal:
    case support::Linkage::kExternal:
      return FunctionHome{.owner = std::nullopt};
    case support::Linkage::kShared:
      break;
  }
  return std::visit(
      Overloaded{
          [](const mir::DeclaredByClass& by) -> std::optional<FunctionHome> {
            return FunctionHome{.owner = by.cls};
          },
          [](const mir::ConstructsClass& by) -> std::optional<FunctionHome> {
            return FunctionHome{.owner = by.cls};
          },
          [](const mir::DeclaredByNamespace&) -> std::optional<FunctionHome> {
            return std::nullopt;
          },
          [](const mir::DeclaredByRecord&) -> std::optional<FunctionHome> {
            return std::nullopt;
          },
          [](const mir::DeclaredByClosure&) -> std::optional<FunctionHome> {
            return std::nullopt;
          }},
      unit.OwnerOf(callable));
}

}  // namespace

auto OutlineWrites(mir::CompilationUnit unit) -> mir::CompilationUnit {
  // The callables the unit declares before any function of this rewrite, whose
  // own writes are what it keeps.
  std::vector<mir::CallableId> writers;
  mir::ForEachCode(
      unit, [&](const mir::CodeSource& at, const mir::CallableCode& code) {
        const auto* named = std::get_if<mir::CallableTarget>(&at);
        if (named != nullptr && OpensAnyWrite(unit, code)) {
          writers.push_back(named->callable);
        }
      });
  WriteFunctions functions(unit);
  std::unordered_map<mir::CallableId, mir::CallableCode> rewritten;
  for (const mir::CallableId writer : writers) {
    const std::optional<FunctionHome> home = FunctionHomeOf(unit, writer);
    if (!home.has_value()) {
      continue;
    }
    const mir::CallableCode& code = unit.callables.Get(writer).code;
    const diag::FailureContext declared_at(code.span);
    rewritten.emplace(
        writer, WriteOutliner(unit, functions, code, home->owner).Rewritten());
  }
  return mir::RewriteEachCode(
      std::move(unit),
      [&](const mir::CompilationUnit&, const mir::CodeSource& at,
          const mir::CallableCode&) -> std::optional<mir::CallableCode> {
        const auto* named = std::get_if<mir::CallableTarget>(&at);
        if (named == nullptr) {
          return std::nullopt;
        }
        const auto found = rewritten.find(named->callable);
        return found != rewritten.end()
                   ? std::optional{std::move(found->second)}
                   : std::nullopt;
      });
}

}  // namespace lyra::mir_transform
