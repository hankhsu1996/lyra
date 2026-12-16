#include "lyra/runtime/scope.hpp"

#include <cstdint>
#include <format>
#include <string>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/output_stream.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/run_work.hpp"

namespace lyra::runtime {

Scope::Scope() = default;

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
