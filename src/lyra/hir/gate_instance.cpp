#include "lyra/hir/gate_instance.hpp"

#include <string_view>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"

namespace lyra::hir {

namespace {

auto KeywordOf(NInputGateType type) -> std::string_view {
  switch (type) {
    case NInputGateType::kAnd:
      return "and";
    case NInputGateType::kNand:
      return "nand";
    case NInputGateType::kOr:
      return "or";
    case NInputGateType::kNor:
      return "nor";
    case NInputGateType::kXor:
      return "xor";
    case NInputGateType::kXnor:
      return "xnor";
  }
  throw InternalError("KeywordOf: unknown hir::NInputGateType");
}

auto KeywordOf(NOutputGateType type) -> std::string_view {
  switch (type) {
    case NOutputGateType::kBuf:
      return "buf";
    case NOutputGateType::kNot:
      return "not";
  }
  throw InternalError("KeywordOf: unknown hir::NOutputGateType");
}

auto KeywordOf(EnableGateType type) -> std::string_view {
  switch (type) {
    case EnableGateType::kBufif0:
      return "bufif0";
    case EnableGateType::kBufif1:
      return "bufif1";
    case EnableGateType::kNotif0:
      return "notif0";
    case EnableGateType::kNotif1:
      return "notif1";
  }
  throw InternalError("KeywordOf: unknown hir::EnableGateType");
}

auto KeywordOf(PullGateType type) -> std::string_view {
  switch (type) {
    case PullGateType::kPullup:
      return "pullup";
    case PullGateType::kPulldown:
      return "pulldown";
  }
  throw InternalError("KeywordOf: unknown hir::PullGateType");
}

}  // namespace

auto KeywordOf(const GateKind& kind) -> std::string_view {
  return std::visit(
      Overloaded{
          [](const NInputGate& gate) { return KeywordOf(gate.type); },
          [](const NOutputGate& gate) { return KeywordOf(gate.type); },
          [](const EnableGate& gate) { return KeywordOf(gate.type); },
          [](const PullGate& gate) { return KeywordOf(gate.type); }},
      kind);
}

}  // namespace lyra::hir
