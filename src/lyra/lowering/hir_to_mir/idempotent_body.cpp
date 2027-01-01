#include "lyra/lowering/hir_to_mir/idempotent_body.hpp"

#include <optional>
#include <set>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Follows a body in the order it runs, keeping which variables some path to
// where it stands has read or stored.
class Walk {
 public:
  explicit Walk(const hir::ProceduralBody& body) : body_(&body) {
  }

  void Stmt(hir::StmtId id) {
    const hir::StmtData& data = body_->stmts.Get(id).data;
    if (const auto* decl = std::get_if<hir::VarDeclStmt>(&data)) {
      const std::optional<hir::ExprId>& init =
          body_->code.procedural_vars.Get(decl->var).init;
      if (init.has_value()) Expr(*init);
      return;
    }
    const bool repeats = Repeats(data);
    loops_ += repeats ? 1 : 0;
    const auto operand = [&](hir::ExprId expr) { Expr(expr); };
    hir::ForEachExpr(data, Evaluated(operand));
    std::vector<hir::StmtId> children;
    hir::ForEachChildStmt(
        data, [&](hir::StmtId child) { children.push_back(child); });
    if (RunsOneOfItsStatements(data)) {
      OneOf(children);
    } else {
      for (const hir::StmtId child : children) Stmt(child);
    }
    loops_ -= repeats ? 1 : 0;
  }

  [[nodiscard]] auto Holds() const -> bool {
    return holds_;
  }

 private:
  using Cells = std::set<hir::PrefixCell>;

  static auto Repeats(const hir::StmtData& data) -> bool {
    return std::holds_alternative<hir::ForStmt>(data) ||
           std::holds_alternative<hir::ForeachStmt>(data) ||
           std::holds_alternative<hir::WhileStmt>(data) ||
           std::holds_alternative<hir::RepeatStmt>(data) ||
           std::holds_alternative<hir::DoWhileStmt>(data) ||
           std::holds_alternative<hir::ForeverStmt>(data);
  }

  static auto RunsOneOfItsStatements(const hir::StmtData& data) -> bool {
    return std::holds_alternative<hir::IfStmt>(data) ||
           std::holds_alternative<hir::CaseStmt>(data) ||
           std::holds_alternative<hir::PatternCaseStmt>(data);
  }

  void OneOf(std::span<const hir::StmtId> branches) {
    const Cells accessed = accessed_;
    Cells after = accessed;
    for (const hir::StmtId branch : branches) {
      accessed_ = accessed;
      Stmt(branch);
      after.merge(accessed_);
    }
    accessed_ = std::move(after);
  }

  template <typename Visit>
  [[nodiscard]] auto Evaluated(const Visit& visit) const
      -> hir::EvaluatedOperands<Visit> {
    return {.trees = body_->Trees(), .visit = &visit};
  }

  void Expr(hir::ExprId id) {
    const hir::Expr& expr = body_->code.exprs.Get(id);
    if (const auto* assign = std::get_if<hir::AssignExpr>(&expr.data)) {
      if (!std::holds_alternative<hir::ImmediateEffect>(assign->timing)) {
        holds_ = false;
        return;
      }
      Expr(assign->rhs);
      if (assign->compound.has_value()) Expr(assign->lhs);
      Stored(assign->lhs);
      return;
    }
    if (const auto* step = std::get_if<hir::IncDecExpr>(&expr.data)) {
      Expr(step->target);
      Stored(step->target);
      return;
    }
    if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
      Read(expr, *primary);
      return;
    }
    const auto operand = [&](hir::ExprId held) { Expr(held); };
    hir::ForEachOperand(expr.data, Evaluated(operand));
  }

  void Read(const hir::Expr& expr, const hir::PrimaryExpr& primary) {
    if (const std::optional<hir::PrefixCell> cell = CellNamedWhole(expr)) {
      if (!std::holds_alternative<hir::ProceduralVarRef>(*cell)) {
        accessed_.insert(*cell);
      }
      return;
    }
    holds_ = holds_ && NamesNoStorage(primary.data);
  }

  // Whether a name standing for no one variable is no name of storage at all,
  // so reading it reads nothing the body could store.
  static auto NamesNoStorage(const hir::Primary& primary) -> bool {
    return std::holds_alternative<hir::IntegerLiteral>(primary) ||
           std::holds_alternative<hir::StringLiteral>(primary) ||
           std::holds_alternative<hir::RealLiteral>(primary) ||
           std::holds_alternative<hir::NullLiteral>(primary) ||
           std::holds_alternative<hir::IterationBindingRef>(primary) ||
           std::holds_alternative<hir::PatternVarRef>(primary) ||
           std::holds_alternative<hir::OpaqueValueRef>(primary);
  }

  // A store to what `target` names, after whatever its selects read.
  void Stored(hir::ExprId target) {
    const hir::Expr& expr = body_->code.exprs.Get(target);
    if (const auto* joined = std::get_if<hir::ConcatExpr>(&expr.data)) {
      for (const hir::ExprId part : joined->operands) Stored(part);
      return;
    }
    const hir::Place place = hir::PlaceOf(body_->code.exprs, target);
    for (const hir::Projection& projection : place.projections) {
      const auto operand = [&](hir::ExprId held) {
        if (held != projection.from) Expr(held);
      };
      hir::ForEachOperand(
          body_->code.exprs.Get(projection.select).data, Evaluated(operand));
    }
    const std::optional<hir::PrefixCell> cell =
        CellNamedWhole(body_->code.exprs.Get(place.base));
    if (!cell.has_value() || place.ignored.has_value()) {
      holds_ = false;
      return;
    }
    if (std::holds_alternative<hir::ProceduralVarRef>(*cell)) return;
    holds_ = holds_ && loops_ == 0 && accessed_.insert(*cell).second;
  }

  const hir::ProceduralBody* body_;
  Cells accessed_;
  int loops_ = 0;
  bool holds_ = true;
};

}  // namespace

auto IsIdempotent(const ProcessLowerer& process, hir::StmtId from) -> bool {
  Walk walk(process.HirBody());
  walk.Stmt(from);
  return walk.Holds();
}

}  // namespace lyra::lowering::hir_to_mir
