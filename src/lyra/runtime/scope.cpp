#include "lyra/runtime/scope.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>

#include "lyra/abi/records.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/output_stream.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/runtime/hierarchical_name.hpp"
#include "lyra/runtime/hierarchy_segment.hpp"
#include "lyra/runtime/interface_port_connections.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/positions_by_name.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

class Scope::ChildrenByName {
 public:
  struct Name {
    std::string_view identifier;
    std::span<const std::int64_t> indices;

    auto operator==(const Name& other) const -> bool {
      return identifier == other.identifier &&
             std::ranges::equal(indices, other.indices);
    }

    struct Hash {
      auto operator()(const Name& name) const -> std::size_t {
        std::size_t seed = 0;
        base::HashField(seed, name.identifier);
        for (const std::int64_t index : name.indices) {
          base::HashField(seed, index);
        }
        return seed;
      }
    };
  };

  explicit ChildrenByName(std::span<const OwnedObject<Scope>> children)
      : children_(children),
        positions_(children.size(), [this](std::uint32_t position) {
          return NameAt(position);
        }) {
  }

  [[nodiscard]] auto Find(const Name& name) const -> Scope* {
    const std::optional<std::uint32_t> position =
        positions_.Find(name, [this](std::uint32_t at) { return NameAt(at); });
    return position.has_value() ? children_[*position].get() : nullptr;
  }

 private:
  [[nodiscard]] auto NameAt(std::uint32_t position) const -> Name {
    const HierarchySegment& segment = children_[position]->Segment();
    return {
        .identifier = IdentifierOf(segment.Declaration().name),
        .indices = segment.Indices()};
  }

  std::span<const OwnedObject<Scope>> children_;
  PositionsByName<Name, Name::Hash> positions_;
};

Scope::Scope() : initialization_seeds_(CurrentRuntime().Seed()) {
}

Scope::~Scope() = default;

// Placing a scope is the first thing its construction does, and handing it to
// its parent the last, so what runs between -- its own construction and that
// of its children -- is what building it took.
void Scope::SetPlace(Scope* parent, HierarchySegment segment) {
  parent_ = parent;
  segment_ = std::move(segment);
  if constexpr (kKeepsStatistics) {
    TheKeptWork().BuildingBegins(*this);
  }
}

auto Scope::Attach(OwnedObject<Scope> child) -> Scope* {
  Scope* parent = child->parent_;
  if (parent == nullptr) {
    throw InternalError(
        "Scope::Attach: a scope was attached that was placed under no parent "
        "-- please report this as a bug");
  }
  if (parent->children_by_name_ != nullptr) {
    throw InternalError(
        "Scope::Attach: a scope was attached after one beside it was looked up "
        "by name -- please report this as a bug");
  }
  if constexpr (kKeepsStatistics) {
    TheKeptWork().BuildingEnds(*child);
  }
  Scope* handle = child.get();
  parent->attached_children_.push_back(std::move(child));
  return handle;
}

void Scope::ForEachChild(const ChildVisitor& fn) {
  for (const auto& child : attached_children_) {
    fn(*child);
  }
}

auto Scope::ChildNamed(
    std::string_view identifier, std::span<const std::int64_t> indices)
    -> Scope* {
  if (children_by_name_ == nullptr) {
    children_by_name_ =
        std::make_unique<const ChildrenByName>(attached_children_);
  }
  return children_by_name_->Find(
      {.identifier = identifier, .indices = indices});
}

auto Scope::Segment() const -> const HierarchySegment& {
  return segment_;
}

auto Scope::DisplaySegment() const -> std::string {
  return segment_.Display();
}

auto Scope::HierarchicalPath() const -> lyra::value::String {
  return HierarchicalPathOf(lyra::value::String(""));
}

auto Scope::HierarchicalPathOf(const lyra::value::String& below) const
    -> lyra::value::String {
  base::StringOutputStream out;
  PrintHierarchicalPath(out);
  std::string path = std::move(out).Text();
  if (!below.View().empty()) {
    if (!path.empty()) {
      path.push_back('.');
    }
    path.append(below.View());
  }
  return lyra::value::String::FromLiteralText(path);
}

// Each segment is the scope's own LRM 27.6 display form, indices included.
// Written outermost first by recursing up the tree, so writing the path asks
// for no memory.
void Scope::PrintHierarchicalPath(base::OutputStream& out) const {
  if (parent_ == nullptr) {
    return;
  }
  if (parent_->parent_ != nullptr) {
    parent_->PrintHierarchicalPath(out);
    out.Write(".");
  }
  segment_.Print(out);
}

void Scope::Enter(abi::ScopePhase abi::ScopeInfo::* phase) {
  const ChargedTo<kKeepsStatistics> charged(*this);
  (Info().*phase)(this);
}

void Scope::ConnectChildPorts() {
  if (Info().bind_child_ports == nullptr) return;
  Enter(&abi::ScopeInfo::bind_child_ports);
}

auto Scope::WithPortBound(std::int64_t port) -> Scope* {
  if (parent_ != nullptr) {
    CurrentRuntime().InterfacePorts().Connect(*parent_, *this, port);
  }
  return this;
}

void Scope::Resolve() {
  Enter(&abi::ScopeInfo::resolve);
}

void Scope::Initialize() {
  Enter(&abi::ScopeInfo::initialize);
}

void Scope::CreateProcesses() {
  Enter(&abi::ScopeInfo::create_processes);
}

auto Scope::EnclosingScope(
    const abi::ObjectDefinition* cls, std::int64_t passed) -> Scope* {
  std::int64_t to_pass = passed;
  for (Scope* level = parent_; level != nullptr; level = level->parent_) {
    if (IsOfClass(level->definition, cls)) {
      if (to_pass == 0) return level;
      --to_pass;
    }
    if (level->parent_ != nullptr) continue;
    for (const auto& top : level->attached_children_) {
      if (IsOfClass(top->definition, cls)) return top.get();
    }
  }
  throw InternalError(
      std::format(
          "Scope::EnclosingScope: '{}' stands in no scope of the class its "
          "name was resolved against",
          HierarchicalPath().CStr()));
}

auto Scope::InitializationSeeds() -> InitializationRng& {
  return initialization_seeds_;
}

}  // namespace lyra::runtime
