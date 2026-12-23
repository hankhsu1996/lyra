#include "lyra/mir_transform/state_caller_locations.hpp"

#include <format>
#include <optional>
#include <string>
#include <utility>
#include <variant>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/caller_location.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::mir_transform {

namespace {

// Where the text a bind directive wrote into the object `code` runs on lies,
// read where the read is written: what a closure captured of it, or the member
// of the object the body is entered on.
auto ReadSuppliedPositions(
    const mir::CompilationUnit& unit, const mir::SuppliedPositions& supplied,
    const mir::CodeSource& at, const mir::CallableCode& code,
    BlockRebuild& rebuild) -> mir::ExprId {
  const mir::TypeId pointer =
      mir::SuppliedPositionsPointerType(unit.types, supplied.pieces.size());
  if (code.supplied_positions.has_value()) {
    return rebuild.Add(
        mir::MakeCopyExpr(
            rebuild.Add(
                mir::MakeLocalRefExpr(*code.supplied_positions, pointer)),
            pointer));
  }
  const mir::ClassFieldTarget& member = supplied.member;
  if (code.receiver.has_value()) {
    const mir::TypeId receiver = code.locals.Get(*code.receiver).type;
    const auto* reaches = unit.types.Get(receiver).As<mir::PointerType>();
    const auto* object =
        reaches != nullptr
            ? unit.types.Get(reaches->pointee).As<mir::ObjectType>()
            : nullptr;
    if (object != nullptr && object->of == member.owner) {
      const mir::ExprId self = rebuild.Add(
          mir::MakeCopyExpr(
              rebuild.Add(mir::MakeLocalRefExpr(*code.receiver, receiver)),
              receiver));
      return rebuild.Add(
          mir::MakeCopyExpr(
              rebuild.Add(
                  mir::MakeFieldAccessExpr(
                      rebuild.Add(mir::MakeDerefExpr(self, reaches->pointee)),
                      member, pointer)),
              pointer));
    }
  }
  throw InternalError(
      std::format(
          "mir_transform: {} reports at text a bind directive wrote into the "
          "object, and runs on no object of the scope holding where that lies "
          "-- please report this as a bug",
          mir::Describe(unit, at)));
}

// Where what `code` does at `piece` is reported, added to `rebuild`: the
// location `code` was handed, where it reports at its caller itself, and
// otherwise the static datum recording `piece`.
auto BuildLocation(
    const mir::CompilationUnit& unit, const mir::CodeSource& at,
    const mir::CallableCode& code, source::SpanId piece, BlockRebuild& rebuild)
    -> mir::ExprId {
  if (code.caller_location.has_value()) {
    const mir::TypeId location_type = unit.builtins.source_location;
    return rebuild.Add(
        mir::MakeCopyExpr(
            rebuild.Add(
                mir::MakeLocalRefExpr(*code.caller_location, location_type)),
            location_type));
  }
  return mir::BuildSourceLocation(
      unit, piece,
      [&] {
        return ReadSuppliedPositions(
            unit, *unit.supplied_positions, at, code, rebuild);
      },
      rebuild);
}

// The rewrite of one body, which states where each call handing over where it
// was written was written, and binds the place around each store that reports.
class LocationRewriter {
 public:
  LocationRewriter(
      const mir::CompilationUnit& unit, const mir::CodeSource& at,
      const mir::CallableCode& code)
      : unit_(&unit), at_(&at), code_(&code), locals_(code.locals) {
  }

  auto Rewrite() -> mir::CallableCode {
    const RebuildRules rules{
        .expr = [this](BlockRebuild& rebuild, mir::ExprId id)
            -> std::optional<mir::Expr> { return Expression(rebuild, id); }};
    mir::CallableCode stated = RebuildCode(unit_->types, *code_, rules);
    stated.locals = std::move(locals_);
    return stated;
  }

 private:
  // `expr` with each operand carried over where it stands.
  static auto Carried(BlockRebuild& rebuild, const mir::Expr& expr)
      -> mir::ExprData {
    return rebuild.WithOperandsTaken(
        expr.data, [&](mir::ExprId operand) { return rebuild.Expr(operand); });
  }

  auto Expression(BlockRebuild& rebuild, mir::ExprId id)
      -> std::optional<mir::Expr> {
    const mir::Expr& expr = rebuild.From().exprs.Get(id);
    if (NeedsLocationScope(rebuild.From(), id)) {
      return InLocationScope(rebuild, expr);
    }
    const auto* call = std::get_if<mir::CallExpr>(&expr.data);
    if (call == nullptr ||
        !mir::TakesCallerLocation(*unit_, *call, expr.type)) {
      return std::nullopt;
    }
    mir::ExprData carried = Carried(rebuild, expr);
    std::get<mir::CallExpr>(carried).arguments.push_back(
        BuildCallLocation(*unit_, *at_, *code_, *call, expr.span, rebuild));
    return mir::Expr{.data = std::move(carried), .type = expr.type};
  }

  // Whether `id`, a node of `from`, is a store whose place is bound around it:
  // one that reports, where there is a place to say. A type's own operation
  // stores the parts of a value where the one asking for it said where.
  [[nodiscard]] auto NeedsLocationScope(
      const mir::Block& from, mir::ExprId id) const -> bool {
    const mir::Expr& expr = from.exprs.Get(id);
    return mir::StoreMayDropElements(*unit_, from, expr) &&
           (code_->caller_location.has_value() ||
            mir::ReportSpan(*unit_, from, expr)->IsValid());
  }

  // The store `expr`, a node of the block `rebuild` builds from, run by a block
  // expression after the step binding its place, which stays bound for as long
  // as the block expression runs. No suspension falls in it: what an execution
  // answers is held by a statement of its own before it is stored.
  auto InLocationScope(BlockRebuild& rebuild, const mir::Expr& expr)
      -> mir::Expr {
    BlockRebuild block = rebuild.Within(rebuild.From());
    const mir::TypeId scope = mir::LibraryTypeOf(
        unit_->types, support::LibraryDecl::kSourceLocationScope);
    const mir::ExprId location = BuildLocation(
        *unit_, *at_, *code_, *mir::ReportSpan(*unit_, rebuild.From(), expr),
        block);
    const mir::StmtId place_bound = block.Add(
        mir::StmtData{mir::LocalDeclStmt{
            .target = locals_.Add(mir::LocalDecl{.type = scope}),
            .init = block.Add(
                mir::Expr{
                    .data =
                        mir::CallExpr{
                            .callee = mir::Construct{},
                            .arguments = {location}},
                    .type = scope})}});
    const mir::ExprId store =
        block.Add(mir::Expr{.data = Carried(block, expr), .type = expr.type});
    return mir::Expr{
        .data =
            mir::BlockExpr{
                .scope = rebuild.Add(std::move(block).Finish({place_bound})),
                .value = store},
        .type = expr.type};
  }

  const mir::CompilationUnit* unit_;
  const mir::CodeSource* at_;
  const mir::CallableCode* code_;
  base::Arena<mir::LocalDecl, mir::LocalId> locals_;
};

}  // namespace

auto BuildCallLocation(
    const mir::CompilationUnit& unit, const mir::CodeSource& at,
    const mir::CallableCode& code, const mir::CallExpr& call,
    source::SpanId call_at, BlockRebuild& rebuild) -> mir::ExprId {
  if (!code.caller_location.has_value() && !call_at.IsValid()) {
    if (std::holds_alternative<mir::TypeOperationTarget>(at)) {
      return mir::BuildNoSourceLocation(unit, rebuild);
    }
    const std::optional<support::BuiltinFn> entry = mir::DirectBuiltinFn(call);
    throw InternalError(
        std::format(
            "mir_transform: {} calls {}, which reports where it was written, "
            "and names no piece of the source for the call -- please report "
            "this as a bug",
            mir::Describe(unit, at),
            entry.has_value() ? std::format(
                                    "the library's '{}'",
                                    support::RuntimeEntryOf(*entry).name)
                              : std::string("a body of the program")));
  }
  return BuildLocation(unit, at, code, call_at, rebuild);
}

auto StateCallerLocationsOnBody(
    const PassContext& context, const mir::CallableCode& code)
    -> std::optional<mir::CallableCode> {
  const mir::CompilationUnit& unit = *context.unit;
  if (!code.body.has_value() ||
      !mir::AnyExpr(
          *code.body,
          [&](const mir::Block& block, mir::ExprId, const mir::Expr& expr) {
            return mir::ReportSpan(unit, block, expr).has_value();
          })) {
    return std::nullopt;
  }
  return LocationRewriter(unit, *context.at, code).Rewrite();
}

}  // namespace lyra::mir_transform
