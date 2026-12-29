#pragma once

#include <algorithm>
#include <compare>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"

namespace lyra::support {

// One application of a generate block (LRM 27.3). Three things tell it from
// every other block of the scope holding it, and each is a field of its own,
// since an escaped label may hold any character one of the others could be
// written with (LRM 5.6.1).
//
// `label` is the label the source wrote. Alternatives may share one, those of
// one conditional and those of two of which a scope builds only one (LRM
// 27.5), so `disambiguator` says which this is among the generate blocks of
// its scope carrying that label, in the order the source wrote them: zero for
// the first, and so for every label nothing shares. `distinguisher` is what
// tells the block instances of one construct apart in the naming that wrote
// the step -- where a block stands, by the index a loop's block was built at
// (LRM 27.4), or which class a block is inside its unit, by that class's
// digest -- and is absent where that naming tells them apart by nothing.
struct GenerateBlockStep {
  std::string label;
  std::uint32_t disambiguator = 0;
  std::optional<std::uint64_t> distinguisher;

  auto operator==(const GenerateBlockStep&) const -> bool = default;
  auto operator<=>(const GenerateBlockStep&) const
      -> std::strong_ordering = default;
};

// A class the source declared (LRM 8.3), under the name it was declared by.
// `arguments` is the digest of what a specialization of a generic class bound
// its parameters to (LRM 8.25), absent for a class that is no specialization or
// binds nothing.
struct ClassStep {
  std::string name;
  std::optional<std::uint64_t> arguments;

  auto operator==(const ClassStep&) const -> bool = default;
  auto operator<=>(const ClassStep&) const -> std::strong_ordering = default;
};

// A task or a function (LRM 13), under the name it was declared by.
struct SubroutineStep {
  std::string name;

  auto operator==(const SubroutineStep&) const -> bool = default;
  auto operator<=>(const SubroutineStep&) const
      -> std::strong_ordering = default;
};

// A `begin ... end` or `fork ... join` the source labelled (LRM 9.3.4).
struct NamedBlockStep {
  std::string name;

  auto operator==(const NamedBlockStep&) const -> bool = default;
  auto operator<=>(const NamedBlockStep&) const
      -> std::strong_ordering = default;
};

// A clocking block (LRM 14.3), under its name. It is a scope of its declaring
// module, interface or program, local to it and instanced with it (LRM 14.7),
// so what it declares is storage of that scope's object, reached under this
// step as a named block's static variables are.
struct ClockingBlockStep {
  std::string name;

  auto operator==(const ClockingBlockStep&) const -> bool = default;
  auto operator<=>(const ClockingBlockStep&) const
      -> std::strong_ordering = default;
};

// A block the source gave no label, which nothing tells from the others of its
// scope but where it stands among that scope's declarations.
struct UnnamedBlockStep {
  std::uint32_t position = 0;

  auto operator==(const UnnamedBlockStep&) const -> bool = default;
  auto operator<=>(const UnnamedBlockStep&) const
      -> std::strong_ordering = default;
};

// A typedef (LRM 6.18) under the name it declares, or an enumeration, a
// structure or a union (LRM 6.19, 7.2, 7.3) under the name it answers to in the
// scope declaring it: the typedef naming it, or the first data object its
// declaration statement declares (LRM 6.22.1 c).
struct TypeStep {
  std::string name;

  auto operator==(const TypeStep&) const -> bool = default;
  auto operator<=>(const TypeStep&) const -> std::strong_ordering = default;
};

// An enumeration, a structure or a union nothing in its scope declares by name,
// told from the others of that scope by where it stands among its declarations.
struct UnnamedTypeStep {
  std::uint32_t position = 0;

  auto operator==(const UnnamedTypeStep&) const -> bool = default;
  auto operator<=>(const UnnamedTypeStep&) const
      -> std::strong_ordering = default;
};

// The class of the object each run-time class of the class the path steps
// through keeps its static properties in (LRM 8.9, 8.25), which the compiler
// makes and the source declares nothing of, as rustc's `DefPathData` names an
// item the compiler makes for one the source wrote. A class has at most one, so
// nothing tells it from a sibling.
struct StaticsStep {
  auto operator==(const StaticsStep&) const -> bool = default;
  auto operator<=>(const StaticsStep&) const -> std::strong_ordering = default;
};

// The C structure the DPI-C boundary presents an unpacked structure as (LRM
// Annex H.7.8), which the compiler makes for the unit crossing it, told from
// the others the unit made by the order it made them in.
struct ForeignLayoutStep {
  std::uint32_t position = 0;

  auto operator==(const ForeignLayoutStep&) const -> bool = default;
  auto operator<=>(const ForeignLayoutStep&) const
      -> std::strong_ordering = default;
};

// A cross of a covergroup (LRM 19.6), which declares the types of its value
// tuples in a scope of its own (LRM 19.6.1.3), told from the others of its
// covergroup by where it stands among that covergroup's declarations, since a
// cross need not be labelled.
struct CoverCrossStep {
  std::uint32_t position = 0;

  auto operator==(const CoverCrossStep&) const -> bool = default;
  auto operator<=>(const CoverCrossStep&) const
      -> std::strong_ordering = default;
};

// One scope on the way from a compilation unit down to a declaration: what
// kind of scope it is, and what tells it from the others of that kind in the
// scope holding it. The kind is part of the step because one scope may give a
// type and a value the same name (LRM 6.22.1 c).
using DefPathData = std::variant<
    GenerateBlockStep, ClassStep, SubroutineStep, NamedBlockStep,
    ClockingBlockStep, UnnamedBlockStep, TypeStep, UnnamedTypeStep, StaticsStep,
    ForeignLayoutStep, CoverCrossStep>;

// Which declaration of a compilation unit one is, as the scopes the source
// nests it in, outermost first, the declaration itself last. Every identifier
// has a unique hierarchical path name (LRM 23.6), and this is that path rooted
// at the unit rather than at the top of the design, so it is the same for
// every instance of the unit. SystemVerilog leaves no character free to join
// the steps with (LRM 5.6.1), so nothing compares or finds a declaration by a
// spelling of them. The path of no steps is the unit's own scope, and the
// class an instance of the unit is.
struct DefPath {
  std::vector<DefPathData> data;

  auto operator==(const DefPath&) const -> bool = default;
  auto operator<=>(const DefPath&) const -> std::strong_ordering = default;
};

// The path one step further in than `path`.
[[nodiscard]] inline auto Extended(DefPath path, DefPathData step) -> DefPath {
  path.data.push_back(std::move(step));
  return path;
}

// The path `further` steps in from `path`.
[[nodiscard]] inline auto Extended(
    DefPath path, std::span<const DefPathData> further) -> DefPath {
  path.data.insert(path.data.end(), further.begin(), further.end());
  return path;
}

// The path of the scope `path`'s last step is written in. A unit's own scope
// stands in none, so asking it is a caller's defect.
[[nodiscard]] inline auto EnclosingPath(const DefPath& path) -> DefPath {
  if (path.data.empty()) {
    throw InternalError(
        "support::EnclosingPath: a unit's own scope stands in no other "
        "declaration");
  }
  return DefPath{.data = {path.data.begin(), path.data.end() - 1}};
}

// Whether the path names a scope of the design hierarchy -- an instance of the
// unit, or a generate block inside one (LRM 23.6) -- as against anything the
// source declared inside such a scope.
[[nodiscard]] inline auto NamesScopeClass(const DefPath& path) -> bool {
  if (path.data.empty()) return true;
  return std::visit(
      Overloaded{
          [](const GenerateBlockStep&) { return true; },
          [](const ClassStep&) { return false; },
          [](const SubroutineStep&) { return false; },
          [](const NamedBlockStep&) { return false; },
          [](const ClockingBlockStep&) { return false; },
          [](const UnnamedBlockStep&) { return false; },
          [](const TypeStep&) { return false; },
          [](const UnnamedTypeStep&) { return false; },
          [](const StaticsStep&) { return false; },
          [](const ForeignLayoutStep&) { return false; },
          [](const CoverCrossStep&) { return false; }},
      path.data.back());
}

// Whether a name the source writes can spell the path: whether it passes no
// block and no type the source left unnamed, which no name reaches through
// (LRM 6.21, 9.3.4), and nothing the compiler made.
[[nodiscard]] inline auto ReachedByName(const DefPath& path) -> bool {
  const auto spelled = [](const DefPathData& step) {
    return std::visit(
        Overloaded{
            [](const GenerateBlockStep&) { return true; },
            [](const ClassStep&) { return true; },
            [](const SubroutineStep&) { return true; },
            [](const NamedBlockStep&) { return true; },
            [](const ClockingBlockStep&) { return true; },
            [](const UnnamedBlockStep&) { return false; },
            [](const TypeStep&) { return true; },
            [](const UnnamedTypeStep&) { return false; },
            [](const StaticsStep&) { return false; },
            [](const ForeignLayoutStep&) { return false; },
            [](const CoverCrossStep&) { return false; }},
        step);
  };
  return std::ranges::all_of(path.data, spelled);
}

// The scope of the design hierarchy a declaration at `path` is declared in:
// the innermost generate block on the path, or the unit's own scope.
[[nodiscard]] inline auto DeclaringScopeClassOf(DefPath path) -> DefPath {
  while (!NamesScopeClass(path)) path.data.pop_back();
  return path;
}

// The path as a person reads it, in a dump or a diagnostic. Nothing compares
// or looks a declaration up through it: two paths may read alike here.
[[nodiscard]] inline auto DisplayOf(const DefPath& path) -> std::string {
  if (path.data.empty()) return "<instance>";
  const auto with_arguments = [](std::string text,
                                 const std::optional<std::uint64_t>& digest) {
    if (digest.has_value()) text += std::format("__{:016x}", *digest);
    return text;
  };
  std::string text;
  for (const DefPathData& step : path.data) {
    if (!text.empty()) text += "::";
    text += std::visit(
        Overloaded{
            [&](const GenerateBlockStep& block) {
              std::string shown = block.label;
              if (block.disambiguator != 0) {
                shown += std::format("#{}", block.disambiguator);
              }
              return with_arguments(std::move(shown), block.distinguisher);
            },
            [&](const ClassStep& cls) {
              return with_arguments(cls.name, cls.arguments);
            },
            [](const SubroutineStep& subroutine) { return subroutine.name; },
            [](const NamedBlockStep& block) { return block.name; },
            [](const ClockingBlockStep& block) { return block.name; },
            [](const UnnamedBlockStep& block) {
              return std::format("<block {}>", block.position);
            },
            [](const TypeStep& type) { return type.name; },
            [](const UnnamedTypeStep& type) {
              return std::format("<type {}>", type.position);
            },
            [](const StaticsStep&) { return std::string{"<statics>"}; },
            [](const ForeignLayoutStep& layout) {
              return std::format("<C structure {}>", layout.position);
            },
            [](const CoverCrossStep& cross) {
              return std::format("<cross {}>", cross.position);
            }},
        step);
  }
  return text;
}

// A variable as the scope that keeps its storage names it: the scopes between
// that scope and the variable, outermost first, then the identifier it was
// declared by, as clang qualifies a name by the contexts it is nested in. A
// class's static property or a package's variable is named with no scope
// between; a static variable of a subroutine is named through the subroutine
// and every block between (LRM 6.21, 23.6), `visit.count` as the subroutine
// step `visit` and `count`. The scopes are steps rather than text, so no
// identifier, an escaped one included, can spell what a path spells
// (LRM 5.6.1).
struct QualifiedName {
  DefPath within;
  std::string name;

  auto operator==(const QualifiedName&) const -> bool = default;
  auto operator<=>(const QualifiedName&) const
      -> std::strong_ordering = default;
};

// The name of a variable the scope keeping it declares itself, with no scope
// between: a static property, or a package's own variable.
[[nodiscard]] inline auto UnqualifiedName(std::string name) -> QualifiedName {
  return QualifiedName{.within = {}, .name = std::move(name)};
}

// The qualified name as a person reads it, in a dump or a diagnostic.
[[nodiscard]] inline auto DisplayOf(const QualifiedName& name) -> std::string {
  if (name.within.data.empty()) return name.name;
  return std::format("{}::{}", DisplayOf(name.within), name.name);
}

// A declaration's path in its unit as an identity: each step as its kind and
// then the length of its name and the name, or the position it stands at and a
// terminator, and after a name whatever else tells the step from its siblings,
// each behind a mark no kind is written with. So two paths that differ anywhere
// never answer alike whatever characters a name holds (LRM 5.6.1).
[[nodiscard]] inline auto DefPathIdentity(const DefPath& path) -> std::string {
  const auto named = [](char kind, std::string_view name) {
    return std::format("{}{}:{}", kind, name.size(), name);
  };
  const auto placed = [](char kind, std::uint32_t position) {
    return std::format("{}{};", kind, position);
  };
  const auto bound = [](const std::optional<std::uint64_t>& arguments) {
    return arguments.has_value() ? std::format("#{:016x};", *arguments)
                                 : std::string{};
  };
  std::string out;
  for (const DefPathData& step : path.data) {
    out += std::visit(
        Overloaded{
            [&](const GenerateBlockStep& block) {
              std::string step = named('b', block.label);
              if (block.disambiguator != 0) {
                step += std::format("~{};", block.disambiguator);
              }
              return step + bound(block.distinguisher);
            },
            [&](const ClassStep& cls) {
              return named('c', cls.name) + bound(cls.arguments);
            },
            [&](const SubroutineStep& subroutine) {
              return named('s', subroutine.name);
            },
            [&](const NamedBlockStep& block) { return named('n', block.name); },
            [&](const ClockingBlockStep& block) {
              return named('k', block.name);
            },
            [&](const UnnamedBlockStep& block) {
              return placed('u', block.position);
            },
            [&](const TypeStep& type) { return named('t', type.name); },
            [&](const UnnamedTypeStep& type) {
              return placed('a', type.position);
            },
            [](const StaticsStep&) { return std::string{"S;"}; },
            [&](const ForeignLayoutStep& layout) {
              return placed('F', layout.position);
            },
            [&](const CoverCrossStep& cross) {
              return placed('x', cross.position);
            }},
        step);
  }
  return out;
}

}  // namespace lyra::support

template <>
struct std::hash<lyra::support::DefPath> {
  auto operator()(const lyra::support::DefPath& path) const noexcept
      -> std::size_t {
    using lyra::base::HashField;
    std::size_t seed = path.data.size();
    for (const lyra::support::DefPathData& step : path.data) {
      HashField(seed, step.index());
      std::visit(
          lyra::Overloaded{
              [&](const lyra::support::GenerateBlockStep& block) {
                HashField(seed, block.label);
                HashField(seed, block.disambiguator);
                HashField(seed, block.distinguisher);
              },
              [&](const lyra::support::ClassStep& cls) {
                HashField(seed, cls.name);
                HashField(seed, cls.arguments);
              },
              [&](const lyra::support::SubroutineStep& subroutine) {
                HashField(seed, subroutine.name);
              },
              [&](const lyra::support::NamedBlockStep& block) {
                HashField(seed, block.name);
              },
              [&](const lyra::support::ClockingBlockStep& block) {
                HashField(seed, block.name);
              },
              [&](const lyra::support::UnnamedBlockStep& block) {
                HashField(seed, block.position);
              },
              [&](const lyra::support::TypeStep& type) {
                HashField(seed, type.name);
              },
              [&](const lyra::support::UnnamedTypeStep& type) {
                HashField(seed, type.position);
              },
              [](const lyra::support::StaticsStep&) {},
              [&](const lyra::support::ForeignLayoutStep& layout) {
                HashField(seed, layout.position);
              },
              [&](const lyra::support::CoverCrossStep& cross) {
                HashField(seed, cross.position);
              }},
          step);
    }
    return seed;
  }
};

template <>
struct std::hash<lyra::support::QualifiedName> {
  auto operator()(const lyra::support::QualifiedName& name) const noexcept
      -> std::size_t {
    std::size_t seed = std::hash<lyra::support::DefPath>{}(name.within);
    lyra::base::HashField(seed, name.name);
    return seed;
  }
};
