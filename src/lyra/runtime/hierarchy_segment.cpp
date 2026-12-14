#include "lyra/runtime/hierarchy_segment.hpp"

#include <cstdint>
#include <span>
#include <string>
#include <utility>

#include "lyra/abi/records.hpp"
#include "lyra/base/output_stream.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::runtime {

const abi::ElaboratedScopeRecord kDesignRootRecord{
    .name = support::kDesignRootName,
    .kind =
        static_cast<std::uint8_t>(support::ElaboratedScopeKind::kDesignRoot),
    .implicitly_named = 0};

HierarchySegment::HierarchySegment() : declaration_(&kDesignRootRecord) {
}

HierarchySegment::HierarchySegment(
    const abi::ElaboratedScopeRecord* declaration,
    std::span<const std::int64_t> indices)
    : declaration_(declaration), indices_(indices.begin(), indices.end()) {
}

HierarchySegment::HierarchySegment(const HierarchySegment&) = default;
auto HierarchySegment::operator=(const HierarchySegment&)
    -> HierarchySegment& = default;
HierarchySegment::HierarchySegment(HierarchySegment&&) noexcept = default;
auto HierarchySegment::operator=(HierarchySegment&&) noexcept
    -> HierarchySegment& = default;
HierarchySegment::~HierarchySegment() = default;

auto HierarchySegment::Display() const -> std::string {
  base::StringOutputStream out;
  Print(out);
  return std::move(out).Text();
}

void HierarchySegment::Print(base::OutputStream& out) const {
  out.Write(declaration_->name);
  for (const std::int64_t index : indices_) {
    out.Write("[");
    out.WriteDecimal(index);
    out.Write("]");
  }
}

}  // namespace lyra::runtime
