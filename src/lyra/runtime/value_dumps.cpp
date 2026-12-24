#include "lyra/runtime/value_dumps.hpp"

#include <algorithm>
#include <atomic>
#include <charconv>
#include <cstddef>
#include <cstdint>
#include <exception>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/dump_writer.hpp"
#include "lyra/runtime/hierarchical_name.hpp"
#include "lyra/runtime/name_lookup.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/signal_watcher.hpp"
#include "lyra/runtime/sim_time.hpp"
#include "lyra/runtime/value_dump.hpp"
#include "lyra/support/region.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

namespace {

constexpr std::string_view kFileOption = "lyra+dump=";
constexpr std::string_view kScopeOption = "lyra+dump+scope=";
constexpr std::string_view kWindowOption = "lyra+dump+window=";
constexpr std::string_view kForceOption = "lyra+dump+force";
constexpr std::string_view kNoneOption = "lyra+dump+none";

// LRM 21.7.1.1: the file a dump is written to where nothing names one.
constexpr std::string_view kDefaultFile = "dump.vcd";

// `writer`, or, where it could not open `file`, the failure of whoever asked
// for the dump at `asked_at`.
auto Opened(
    std::unique_ptr<DumpWriter> writer, const std::string& file,
    base::SourceLocation asked_at) -> std::unique_ptr<DumpWriter> {
  if (writer == nullptr) {
    RaiseForWhoeverAsked(
        asked_at,
        base::DiagMessage("the dump file '{}' could not be opened", file));
  }
  return writer;
}

// A count of a unit (`2200ns`) as a count of the design's precision, none
// where the text is not one or is finer than the precision can state.
auto TicksOf(std::string_view text, std::int8_t precision_power)
    -> std::optional<SimTime> {
  std::uint64_t count = 0;
  const char* const last = std::to_address(text.end());
  const auto [rest, error] =
      std::from_chars(std::to_address(text.begin()), last, count);
  if (error != std::errc{}) {
    return std::nullopt;
  }
  const std::string_view unit(rest, last);
  int unit_power = 0;
  if (unit == "s") {
    unit_power = 0;
  } else if (unit == "ms") {
    unit_power = -3;
  } else if (unit == "us") {
    unit_power = -6;
  } else if (unit == "ns") {
    unit_power = -9;
  } else if (unit == "ps") {
    unit_power = -12;
  } else if (unit == "fs") {
    unit_power = -15;
  } else {
    return std::nullopt;
  }
  if (unit_power > precision_power) {
    count = MultiplyByPowerOfTen(count, unit_power - precision_power);
  }
  for (int power = unit_power; power < precision_power; ++power) {
    if (count % 10 != 0) {
      return std::nullopt;
    }
    count /= 10;
  }
  return count;
}

}  // namespace

ValueDumps::ValueDumps(std::span<const std::string> plusargs) {
  for (const std::string& argument : plusargs) {
    const std::string_view text(argument);
    if (text.starts_with(kFileOption)) {
      option_file_ = std::string(text.substr(kFileOption.size()));
    } else if (text.starts_with(kScopeOption)) {
      const std::string_view named = text.substr(kScopeOption.size());
      const std::size_t colon = named.rfind(':');
      std::int64_t levels = 0;
      std::string_view path = named;
      if (colon != std::string_view::npos) {
        const std::string_view count = named.substr(colon + 1);
        const char* const last = std::to_address(count.end());
        const auto [end, error] =
            std::from_chars(std::to_address(count.begin()), last, levels);
        if (error == std::errc{} && end == last) {
          path = named.substr(0, colon);
        } else {
          levels = 0;
        }
      }
      option_scopes_.push_back({.path = std::string(path), .levels = levels});
    } else if (text.starts_with(kWindowOption)) {
      option_windows_.emplace_back(text.substr(kWindowOption.size()));
    } else if (text == kForceOption) {
      force_ = true;
    } else if (text == kNoneOption) {
      none_ = true;
    }
  }
}

namespace {

// The dumps an ending finishes: the run's, once it has begun. A handler is
// handed nothing but the signal's number, so they are found here.
auto FinishingDumps() noexcept -> std::atomic<ValueDumps*>& {
  static constinit std::atomic<ValueDumps*> dumps = nullptr;
  return dumps;
}

}  // namespace

ValueDumps::~ValueDumps() {
  // A second run begun in the same process before this one ended has taken
  // the endings' attention; it keeps it.
  ValueDumps* expected = this;
  FinishingDumps().compare_exchange_strong(expected, nullptr);
}

void ValueDumps::Begin(
    RuntimeEffects& runtime, Scope& root, std::int8_t precision_power) {
  runtime_ = &runtime;
  root_ = &root;
  precision_power_ = precision_power;
  FinishingDumps().store(this);
  for (const std::string& window : option_windows_) {
    const std::size_t colon = window.find(':');
    const std::optional<SimTime> from =
        colon == std::string::npos
            ? std::nullopt
            : TicksOf(
                  std::string_view(window).substr(0, colon), precision_power);
    const std::optional<SimTime> to =
        colon == std::string::npos
            ? std::nullopt
            : TicksOf(
                  std::string_view(window).substr(colon + 1), precision_power);
    if (!from.has_value() || !to.has_value() || *to < *from) {
      // An option of the run's own command line, which no statement wrote.
      runtime.Diagnostic().Report(
          base::kNoSourceLocation, Severity::kWarning,
          base::DiagMessage(
              "the dump window '{}' is not two times such as '2200ns:2400ns'; "
              "it is ignored",
              window));
      continue;
    }
    windows_.push_back({.from = *from, .to = *to});
  }
  // Windows that overlap or meet are one stretch the dump is on, so each one
  // ends before the next one starts.
  std::ranges::sort(windows_, {}, &Window::from);
  std::vector<Window> joined;
  for (const Window& window : windows_) {
    if (!joined.empty() && window.from <= joined.back().to) {
      joined.back().to = std::max(joined.back().to, window.to);
    } else {
      joined.push_back(window);
    }
  }
  windows_ = std::move(joined);
  const bool asked = option_file_.has_value() || !option_scopes_.empty() ||
                     !windows_.empty() || force_;
  if (none_ || !asked) {
    return;
  }
  // The options' dump starts with the run, or where its first window opens,
  // at the end of that time step, unless the design's own `$dumpvars` has run
  // by then and so starts the dump itself.
  const SimTime start = windows_.empty() ? 0 : windows_.front().from;
  runtime.Submit(start, support::Region::kPostponed, [this, start] {
    if (!design_selected_at_.has_value()) {
      Start(DumpFileName(), base::SourceLocation{}, start, OptionSelection());
    }
  });
}

// Every file is ended, and the first that could not be written is reported
// once all are.
void ValueDumps::End() {
  const SimTime now = runtime_->Now();
  std::exception_ptr failed;
  const auto close = [&](ValueDump& dump) {
    try {
      dump.Close(now);
    } catch (const SimulationError&) {
      if (failed == nullptr) {
        failed = std::current_exception();
      }
    }
  };
  if (dump_ != nullptr) {
    close(*dump_);
  }
  for (PortDump& ports : port_dumps_) {
    if (ports.dump != nullptr) {
      close(*ports.dump);
    }
  }
  if (failed != nullptr) {
    std::rethrow_exception(failed);
  }
}

void BeginFinishingDumps(SimTime at) noexcept {
  if (ValueDumps* dumps = FinishingDumps().load(); dumps != nullptr) {
    dumps->BeginFinishingAtEnding(at);
  }
}

void AwaitFinishedDumps() noexcept {
  if (ValueDumps* dumps = FinishingDumps().load(); dumps != nullptr) {
    dumps->AwaitFinishedAtEnding();
  }
}

// The dumps are walked as they stand: each change to what holds them is an
// output operation, which a stop never finds half made, and the ending that
// asks them is the one that waits on them.
void ValueDumps::BeginFinishingAtEnding(SimTime at) noexcept {
  if (dump_ != nullptr) {
    dump_->BeginFinishing(at);
  }
  for (const PortDump& ports : port_dumps_) {
    if (ports.dump != nullptr) {
      ports.dump->BeginFinishing(at);
    }
  }
}

void ValueDumps::AwaitFinishedAtEnding() noexcept {
  if (dump_ != nullptr) {
    dump_->AwaitFinished();
  }
  for (const PortDump& ports : port_dumps_) {
    if (ports.dump != nullptr) {
      ports.dump->AwaitFinished();
    }
  }
}

void ValueDumps::DumpFile(const value::String& name) {
  if (!DesignActs()) {
    return;
  }
  if (dump_ != nullptr) {
    runtime_->Diagnostic().Report(
        Severity::kWarning,
        base::DiagMessage(
            "a '$dumpfile' call after the dump started is ignored"));
    return;
  }
  design_file_ = std::string(name.View());
}

// Levels alone count from the design's tops, and take in whole each package
// and compilation unit's scope beside them, which hold no level below.
void ValueDumps::DumpVarsLevels(std::int64_t levels) {
  if (!DesignActs()) {
    return;
  }
  SelectFromTops(design_selection_, levels);
  Select(runtime_->Now());
}

void ValueDumps::SelectFromTops(DumpSelection& selection, std::int64_t levels) {
  root_->ForEachChild([&](Scope& top) {
    selection.instances.push_back({.scope = &top, .levels = levels});
  });
  std::ranges::copy(
      AsRuntime(*runtime_).Namespaces(),
      std::back_inserter(selection.namespaces));
}

void ValueDumps::DumpVarsOf(std::int64_t levels, Scope& instance) {
  if (!DesignActs()) {
    return;
  }
  design_selection_.instances.push_back({.scope = &instance, .levels = levels});
  Select(runtime_->Now());
}

void ValueDumps::DumpVarsOfVariable(const Trigger& variable) {
  if (!DesignActs()) {
    return;
  }
  design_selection_.variables.push_back(DumpIdentityOf(variable));
  Select(runtime_->Now());
}

template <typename Act>
void ValueDumps::OnceStarted(Act act) {
  if (!DesignActs()) {
    return;
  }
  if (dump_ != nullptr) {
    act(*dump_);
    return;
  }
  const SimTime now = runtime_->Now();
  if (design_selected_at_ == now) {
    // The file may have failed to open by then.
    runtime_->Submit(now, support::Region::kPostponed, [this, act] {
      if (dump_ != nullptr) {
        act(*dump_);
      }
    });
  }
}

void ValueDumps::DumpOff() {
  OnceStarted([this](ValueDump& dump) { dump.Off(runtime_->Now()); });
}

void ValueDumps::DumpOn() {
  OnceStarted([this](ValueDump& dump) { dump.On(runtime_->Now()); });
}

void ValueDumps::DumpAll() {
  OnceStarted([this](ValueDump& dump) { dump.All(runtime_->Now()); });
}

void ValueDumps::DumpLimit(std::int64_t bytes) {
  if (!DesignActs() || bytes < 0) {
    return;
  }
  limit_ = static_cast<std::uint64_t>(bytes);
  if (dump_ != nullptr) {
    dump_->Limit(*limit_);
  }
}

void ValueDumps::DumpFlush() {
  OnceStarted([](ValueDump& dump) { dump.Flush(); });
}

// LRM 21.7.3.1: every `$dumpports` executes at one simulation time, each file
// starts at the end of it, and a file is named by one call only.
void ValueDumps::DumpPortsOf(Scope& instance, const value::String& name) {
  if (!DesignActs()) {
    return;
  }
  const SimTime now = runtime_->Now();
  if (ports_selected_at_.has_value() && *ports_selected_at_ != now) {
    runtime_->Diagnostic().Report(
        Severity::kWarning,
        base::DiagMessage(
            "a '$dumpports' call at a later time than the first one is "
            "ignored"));
    return;
  }
  ports_selected_at_ = now;
  const std::string file(name.View());
  const auto named = std::ranges::find(port_dumps_, file, &PortDump::file);
  if (named != port_dumps_.end()) {
    named->selection.instances.push_back(&instance);
    return;
  }
  const OutputOperation operation;
  if (operation.OutputCut()) {
    return;
  }
  PortDump& added = port_dumps_.emplace_back(
      PortDump{
          .file = file,
          .selection = {.instances = {&instance}},
          .limit = std::nullopt,
          .dump = nullptr});
  const base::SourceLocation at = base::BoundSourceLocation("$dumpports");
  runtime_->Submit(
      now, support::Region::kPostponed, [this, &ports = added, now, at] {
        const base::SourceLocationScope bound(at);
        const OutputOperation operation;
        if (operation.OutputCut()) {
          return;
        }
        ports.dump = std::make_unique<ValueDump>(
            Opened(OpenExtendedVcdWriter(ports.file), ports.file, at),
            precision_power_, ports.file, at);
        if (ports.limit.has_value()) {
          ports.dump->Limit(*ports.limit);
        }
        ports.dump->Start(ports.selection, now);
      });
}

template <typename Act>
void ValueDumps::OnEachPortDump(const value::String& name, Act act) {
  if (!DesignActs()) {
    return;
  }
  const SimTime now = runtime_->Now();
  for (PortDump& ports : port_dumps_) {
    if (!name.View().empty() && ports.file != name.View()) {
      continue;
    }
    if (ports.dump != nullptr) {
      act(*ports.dump);
    } else {
      // The file may have failed to open by then.
      runtime_->Submit(now, support::Region::kPostponed, [&ports, act] {
        if (ports.dump != nullptr) {
          act(*ports.dump);
        }
      });
    }
  }
}

void ValueDumps::DumpPortsOff(const value::String& name) {
  OnEachPortDump(name, [this](ValueDump& dump) { dump.Off(runtime_->Now()); });
}

void ValueDumps::DumpPortsOn(const value::String& name) {
  OnEachPortDump(name, [this](ValueDump& dump) { dump.On(runtime_->Now()); });
}

void ValueDumps::DumpPortsAll(const value::String& name) {
  OnEachPortDump(name, [this](ValueDump& dump) { dump.All(runtime_->Now()); });
}

void ValueDumps::DumpPortsLimit(std::int64_t bytes, const value::String& name) {
  if (!DesignActs() || bytes < 0) {
    return;
  }
  const auto limit = static_cast<std::uint64_t>(bytes);
  for (PortDump& ports : port_dumps_) {
    if (!name.View().empty() && ports.file != name.View()) {
      continue;
    }
    if (ports.dump != nullptr) {
      ports.dump->Limit(limit);
    } else {
      ports.limit = limit;
    }
  }
}

void ValueDumps::DumpPortsFlush(const value::String& name) {
  OnEachPortDump(name, [](ValueDump& dump) { dump.Flush(); });
}

// LRM 21.7.1.2: every `$dumpvars` executes at one simulation time, and the
// dump starts at the end of it.
void ValueDumps::Select(SimTime now) {
  if (dump_ != nullptr ||
      (design_selected_at_.has_value() && *design_selected_at_ != now)) {
    runtime_->Diagnostic().Report(
        Severity::kWarning,
        base::DiagMessage(
            "a '$dumpvars' call after the dump has started is ignored"));
    return;
  }
  if (design_selected_at_.has_value()) {
    return;
  }
  design_selected_at_ = now;
  const base::SourceLocation at = base::BoundSourceLocation("$dumpvars");
  runtime_->Submit(now, support::Region::kPostponed, [this, now, at] {
    const base::SourceLocationScope bound(at);
    Start(DumpFileName(), at, now, design_selection_);
  });
}

auto ValueDumps::DumpFileName() const -> std::string {
  return force_ ? option_file_.value_or(std::string(kDefaultFile))
                : design_file_.value_or(
                      option_file_.value_or(std::string(kDefaultFile)));
}

void ValueDumps::Start(
    const std::string& file, base::SourceLocation asked_at, SimTime now,
    const DumpSelection& selection) {
  const OutputOperation operation;
  if (operation.OutputCut()) {
    return;
  }
  dump_ = std::make_unique<ValueDump>(
      Opened(OpenDumpWriter(file), file, asked_at), precision_power_, file,
      asked_at);
  if (limit_.has_value()) {
    dump_->Limit(*limit_);
  }
  dump_->Start(selection, *root_, AsRuntime(*runtime_).Namespaces(), now);
  OpenWindowsFrom(0);
}

// Each window the options name has the dump on from its start up to its end
// and off between, as `$dumpon` and `$dumpoff` would at those two times; what
// changes at the end is not recorded, the end being where the dump is off.
// A dump starts no later than the first window opens, the design's own
// `$dumpvars` taking it over only by then, and each window ends before the
// next opens, so no window is over by the time it is reached.
void ValueDumps::OpenWindowsFrom(std::size_t index) {
  if (index >= windows_.size()) {
    return;
  }
  const Window window = windows_[index];
  const SimTime now = runtime_->Now();
  if (window.from > now) {
    dump_->Off(now);
    runtime_->Submit(
        window.from, support::Region::kPostponed,
        [this, from = window.from] { dump_->On(from); });
  }
  runtime_->Submit(
      window.to, support::Region::kPostponed, [this, index, to = window.to] {
        dump_->Off(to);
        OpenWindowsFrom(index + 1);
      });
}

// A path that names nothing a dump records, an empty one among them, is
// reported and ignored.
auto ValueDumps::OptionSelection() -> DumpSelection {
  DumpSelection selection;
  // No path at all is the whole design, as `$dumpvars` naming nothing is.
  if (option_scopes_.empty()) {
    SelectFromTops(selection, 0);
  }
  for (const NamedScope& named : option_scopes_) {
    const std::optional<HierarchicalName> read =
        ReadHierarchicalName(named.path);
    if (read.has_value() && SelectNamed(selection, *read, named.levels)) {
      continue;
    }
    // An option of the run's own command line, which no statement wrote.
    runtime_->Diagnostic().Report(
        base::kNoSourceLocation, Severity::kWarning,
        base::DiagMessage(
            "the dump scope '{}' names no instance, package or variable; it "
            "is ignored",
            named.path));
  }
  return selection;
}

// A name that begins in no package is an instance, walked down from the tops by
// the names its scopes are written with, or a variable of the instance it stops
// at; and where it states no beginning and is neither, a package by its name
// alone. One beginning in a package is a variable that package keeps.
auto ValueDumps::SelectNamed(
    DumpSelection& selection, const HierarchicalName& name, std::int64_t levels)
    -> bool {
  const NameLookup& names = AsRuntime(*runtime_).Names();
  const auto variable = [&](const void* found) {
    if (found == nullptr) return false;
    selection.variables.push_back(found);
    return true;
  };
  const auto from_root = [&] {
    const ScopeReached reached = LongestNamedPrefix(*root_, name.parts);
    const std::span<const NamePart> rest =
        std::span(name.parts).subspan(reached.parts);
    if (!rest.empty()) {
      return variable(
          FindVariable(reached.scope, reached.scope->Declarations(), rest));
    }
    selection.instances.push_back({.scope = reached.scope, .levels = levels});
    return true;
  };
  return std::visit(
      Overloaded{
          [&](const BeginsUnstated&) {
            if (from_root()) return true;
            const std::optional<std::string_view> lone =
                LoneIdentifierOf(name.parts);
            const abi::ScopeDeclarations* package =
                lone.has_value() ? names.PackageNamed(*lone) : nullptr;
            if (package == nullptr) return false;
            selection.namespaces.push_back(package);
            return true;
          },
          [&](const BeginsAtRoot&) { return from_root(); },
          [&](const BeginsInPackage& begins) {
            const abi::ScopeDeclarations* package =
                names.PackageNamed(begins.package);
            if (package == nullptr || name.parts.empty()) return false;
            return variable(FindVariable(nullptr, *package, name.parts));
          }},
      name.beginning);
}

// The leading parts name the blocks, tasks and functions the variable lies in,
// outermost first, each reached as a name reaches a declaration (LRM 9.3.4),
// and the last names the variable.
auto ValueDumps::FindVariable(
    Scope* instance, const abi::ScopeDeclarations& declared,
    std::span<const NamePart> name) -> const void* {
  if (std::ranges::any_of(
          name, [](const NamePart& part) { return !part.indices.empty(); })) {
    return nullptr;
  }
  NameLookup& names = AsRuntime(*runtime_).Names();
  const abi::LexicalScopeRecord* enclosing = nullptr;
  for (const NamePart& part : name.first(name.size() - 1)) {
    const auto* block = std::get_if<const abi::LexicalScopeRecord*>(
        names.DeclarationNamed(declared, enclosing, part.identifier));
    if (block == nullptr) return nullptr;
    enclosing = *block;
  }
  const auto* row = std::get_if<DataObjectRow>(
      names.DeclarationNamed(declared, enclosing, name.back().identifier));
  // A dump records no parameter.
  if (row == nullptr ||
      declared.data_objects.Entries()[row->value]->Parameter().has_value()) {
    return nullptr;
  }
  return DumpIdentityOf(
      {.instance = instance,
       .declarations = &declared,
       .position = row->value});
}

void DumpFile(
    RuntimeEffects& runtime, const value::String& name,
    base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  runtime.Dumps().DumpFile(name);
}

void DumpVarsLevels(
    RuntimeEffects& runtime, std::int64_t levels, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  runtime.Dumps().DumpVarsLevels(levels);
}

void DumpVarsOf(
    RuntimeEffects& runtime, std::int64_t levels, Scope* instance,
    base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  runtime.Dumps().DumpVarsOf(levels, *instance);
}

void DumpVarsOfVariable(
    RuntimeEffects& runtime, const Trigger& variable, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  runtime.Dumps().DumpVarsOfVariable(variable);
}

void DumpOff(RuntimeEffects& runtime) {
  runtime.Dumps().DumpOff();
}

void DumpOn(RuntimeEffects& runtime) {
  runtime.Dumps().DumpOn();
}

void DumpAll(RuntimeEffects& runtime) {
  runtime.Dumps().DumpAll();
}

void DumpLimit(RuntimeEffects& runtime, std::int64_t bytes) {
  runtime.Dumps().DumpLimit(bytes);
}

void DumpFlush(RuntimeEffects& runtime) {
  runtime.Dumps().DumpFlush();
}

void DumpPortsOf(
    RuntimeEffects& runtime, Scope* instance, const value::String& name,
    base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  runtime.Dumps().DumpPortsOf(*instance, name);
}

void DumpPortsOff(RuntimeEffects& runtime, const value::String& name) {
  runtime.Dumps().DumpPortsOff(name);
}

void DumpPortsOn(RuntimeEffects& runtime, const value::String& name) {
  runtime.Dumps().DumpPortsOn(name);
}

void DumpPortsAll(RuntimeEffects& runtime, const value::String& name) {
  runtime.Dumps().DumpPortsAll(name);
}

void DumpPortsLimit(
    RuntimeEffects& runtime, std::int64_t bytes, const value::String& name) {
  runtime.Dumps().DumpPortsLimit(bytes, name);
}

void DumpPortsFlush(RuntimeEffects& runtime, const value::String& name) {
  runtime.Dumps().DumpPortsFlush(name);
}

}  // namespace lyra::runtime
