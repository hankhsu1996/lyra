#include "lyra/support/dpi_abi.hpp"

#include <format>
#include <optional>
#include <string>
#include <variant>

#include "lyra/base/overloaded.hpp"

namespace lyra::support {

auto CScalarOf(const DpiRepresentation& rep) -> std::optional<DpiScalarAbi> {
  if (!rep.dimensions.empty()) return std::nullopt;
  return std::visit(
      Overloaded{
          [](DpiScalarAbi abi) -> std::optional<DpiScalarAbi> { return abi; },
          [](const DpiCanonical&) -> std::optional<DpiScalarAbi> {
            return std::nullopt;
          },
          [](const DpiStruct&) -> std::optional<DpiScalarAbi> {
            return std::nullopt;
          }},
      rep.element);
}

auto CrossesAtFormalType(const DpiPassing& passing) -> bool {
  return std::visit(
      Overloaded{
          [](const DpiByValue&) { return true; },
          [](const DpiByReference&) { return true; },
          [](const DpiByHandle&) { return false; }},
      passing);
}

auto DpiRepresentationName(const DpiRepresentation& rep) -> std::string {
  std::string out = std::visit(
      Overloaded{
          [](DpiScalarAbi abi) { return std::string{DpiScalarAbiName(abi)}; },
          [](const DpiCanonical& c) {
            return std::format(
                "{}vec[{}]", c.four_state ? "logic" : "bit",
                c.width.has_value() ? std::to_string(*c.width) : "");
          },
          [](const DpiStruct& s) {
            std::string members;
            for (const DpiRepresentation& member : s.members) {
              if (!members.empty()) members += ", ";
              members += DpiRepresentationName(member);
            }
            return std::format(
                "struct {}{{{}}}",
                s.name.has_value() ? *s.name + " " : std::string{}, members);
          }},
      rep.element);
  for (const DpiRange& dim : rep.dimensions) {
    out += std::format("[{}:{}]", dim.left, dim.right);
  }
  return out;
}

auto DpiPassingName(const DpiPassing& passing) -> std::string {
  return std::visit(
      Overloaded{
          [](const DpiByValue&) -> std::string { return "by value"; },
          [](const DpiByReference&) -> std::string { return "by reference"; },
          [](const DpiByHandle& h) {
            std::string out = "by handle";
            for (const std::optional<DpiRange>& dim : h.unpacked) {
              out += dim.has_value()
                         ? std::format("[{}:{}]", dim->left, dim->right)
                         : std::string{"[]"};
            }
            return h.addressable ? out + " addressable" : out;
          }},
      passing);
}

}  // namespace lyra::support
