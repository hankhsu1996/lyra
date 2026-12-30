#include "lyra/backend/cpp/naming.hpp"

#include <algorithm>
#include <array>
#include <cctype>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <variant>

#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::backend::cpp {

namespace {

constexpr std::string_view kHexDigits = "0123456789abcdef";

// The names the emitted text writes unqualified for a declaration a header
// makes at the global scope: the namespaces `std` and `lyra`, as in
// `std::move` and `lyra::runtime::Scope`, and the types the header the
// standard gives DPI-C declares (LRM Annex H) that a value crosses to C as.
// Text inside a unit's namespace or a class finds a declaration of the same
// name there first ([basic.lookup.unqual], [basic.lookup.qual]), so a source
// name equal to one is escaped, everywhere, since a name is spelled alike
// wherever it stands.
constexpr auto kUnqualifiedHostNames = std::to_array<std::string_view>(
    {"std", "lyra", "svBitVecVal", "svLogicVecVal", "svOpenArrayHandle"});

auto IsPlainCppName(std::string_view name) -> bool {
  const auto is_word = [](char c) {
    return std::isalnum(static_cast<unsigned char>(c)) != 0 || c == '_';
  };
  return !name.empty() &&
         std::isdigit(static_cast<unsigned char>(name[0])) == 0 &&
         !name.starts_with(kMintedPrefix) &&
         std::ranges::all_of(name, is_word) &&
         !std::ranges::contains(kCppReservedWords, name) &&
         !std::ranges::contains(kUnqualifiedHostNames, name);
}

}  // namespace

void WriteOne(TargetText& out, SourceName name) {
  if (IsPlainCppName(name.name)) {
    out += name.name;
    return;
  }
  Write(out, kMintedPrefix, "esc_");
  // A letter or a digit stays itself, an underscore is doubled, and any other
  // byte is an underscore and its two hex digits; what follows an underscore
  // says where each byte ends, so no two names escape to one, and the name
  // still reads.
  for (const char c : name.name) {
    const auto byte = static_cast<unsigned char>(c);
    if (c == '_') {
      out += "__";
    } else if (std::isalnum(byte) != 0) {
      out += std::string_view{&c, 1};
    } else {
      const std::array<char, 3> digits{
          '_', kHexDigits[byte >> 4U], kHexDigits[byte & 0xFU]};
      out += std::string_view{digits.data(), digits.size()};
    }
  }
}

namespace {

// A digest as sixteen hex digits, so it has one width wherever it is written.
void WriteDigest(TargetText& out, std::uint64_t digest) {
  for (int shift = 60; shift >= 0; shift -= 4) {
    const char digit = kHexDigits[(digest >> shift) & 0xFU];
    out += std::string_view{&digit, 1};
  }
}

}  // namespace

void WriteOne(TargetText& out, const MintedName& name) {
  Write(out, kMintedPrefix, name.what, "_", name.ordinal);
  if (name.source.has_value()) {
    Write(out, "_", SourceName{.name = *name.source});
  }
}

void WriteOne(TargetText& out, MintedWord name) {
  Write(out, kMintedPrefix, name.word);
}

void WriteOne(TargetText& out, VerbatimName name) {
  out += name.text;
}

namespace {

// Each step of `steps` as the letter of its kind and what tells it from its
// siblings, each part opened by `_`.
void WriteSteps(TargetText& out, std::span<const support::DefPathData> steps) {
  const auto named = [&](std::string_view kind, std::string_view source) {
    const std::string identifier = TextOf(SourceName{.name = source});
    Write(out, "_", kind, identifier.size(), "_", identifier);
  };
  const auto placed = [&](std::string_view kind, std::uint32_t position) {
    Write(out, "_", kind, position);
  };
  const auto bound = [&](const std::optional<std::uint64_t>& arguments) {
    if (arguments.has_value()) {
      Write(out, "_h");
      WriteDigest(out, *arguments);
    }
  };
  for (const support::DefPathData& step : steps) {
    std::visit(
        Overloaded{
            [&](const support::GenerateBlockStep& block) {
              named("b", block.label);
              if (block.disambiguator != 0) {
                Write(out, "_x", block.disambiguator);
              }
              bound(block.distinguisher);
            },
            [&](const support::ClassStep& cls) {
              named("c", cls.name);
              bound(cls.arguments);
            },
            [&](const support::SubroutineStep& subroutine) {
              named("s", subroutine.name);
            },
            [&](const support::NamedBlockStep& block) {
              named("n", block.name);
            },
            [&](const support::ClockingBlockStep& block) {
              named("k", block.name);
            },
            [&](const support::UnnamedBlockStep& block) {
              placed("u", block.position);
            },
            [&](const support::TypeStep& type) { named("t", type.name); },
            [&](const support::UnnamedTypeStep& type) {
              placed("a", type.position);
            },
            [&](const support::StaticsStep&) { Write(out, "_S"); },
            [&](const support::ForeignLayoutStep& layout) {
              placed("F", layout.position);
            },
            [&](const support::CoverCrossStep& cross) {
              placed("x", cross.position);
            }},
        step);
  }
}

}  // namespace

void WriteOne(TargetText& out, MintedPathName name) {
  Write(out, kMintedPrefix, name.what);
  WriteSteps(out, name.steps);
}

void WriteOne(TargetText& out, MintedStaticName name) {
  Write(out, kMintedPrefix, "static");
  WriteSteps(out, name.steps);
  const std::string identifier = TextOf(SourceName{.name = name.variable});
  Write(out, "_v", identifier.size(), "_", identifier);
}

// The digest is sixteen hex digits and the number at most ten decimal ones, so
// which of them follows the word is told by its length; and a source name as a
// C++ identifier never starts with a digit, so a number after the digest is
// never read as the start of one.
void WriteOne(TargetText& out, const MintedSourceName& name) {
  Write(out, kMintedPrefix, name.what, "_");
  if (name.arguments.has_value()) {
    WriteDigest(out, *name.arguments);
    Write(out, "_");
  }
  if (name.disambiguator != 0) {
    Write(out, name.disambiguator, "_");
  }
  Write(out, SourceName{.name = name.source});
}

void WriteOne(TargetText& out, const EntryName& name) {
  Write(out, kMintedPrefix, "entry_");
  std::visit([&out](auto method) { WriteOne(out, method); }, name.method);
}

void WriteOne(TargetText& out, const DefinitionName& name) {
  Write(out, kMintedPrefix, "definition_", std::string_view{name.of_class});
}

void WriteOne(TargetText& out, const AccessSummaryName& name) {
  Write(out, kMintedPrefix, "summary_", std::string_view{name.of_body});
}

void WriteOne(TargetText& out, StaticDataName name) {
  Write(
      out, kMintedPrefix, "data_", name.piece.owner.value, "_",
      name.piece.local_id.value);
}

void WriteOne(TargetText& out, RunTimeClassName name) {
  const std::string identifier =
      TextOf(SourceName{.name = name.specialization});
  Write(
      out, kMintedPrefix, name.what, "_n", identifier.size(), "_", identifier);
  WriteSteps(out, name.steps);
}

void WriteOne(TargetText& out, const CppName& name) {
  std::visit(
      Overloaded{
          [&out](SourceName n) { WriteOne(out, n); },
          [&out](const MintedName& n) { WriteOne(out, n); },
          [&out](MintedWord n) { WriteOne(out, n); },
          [&out](VerbatimName n) { WriteOne(out, n); },
          [&out](MintedPathName n) { WriteOne(out, n); },
          [&out](MintedStaticName n) { WriteOne(out, n); },
          [&out](const MintedSourceName& n) { WriteOne(out, n); },
          [&out](const EntryName& n) { WriteOne(out, n); },
          [&out](const DefinitionName& n) { WriteOne(out, n); },
          [&out](const AccessSummaryName& n) { WriteOne(out, n); },
          [&out](StaticDataName n) { WriteOne(out, n); },
          [&out](RunTimeClassName n) { WriteOne(out, n); }},
      name);
}

void WriteOne(TargetText& out, UnitScope scope) {
  Write(out, "::", UnitNamespaceOf(scope.unit_name));
}

void WriteOne(TargetText& out, BodyScope scope) {
  Write(
      out, CppUnitScope(scope.unit_name),
      "::", BodyNamespaceOf(scope.body_name));
}

}  // namespace lyra::backend::cpp
