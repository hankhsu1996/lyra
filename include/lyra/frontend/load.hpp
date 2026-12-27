#pragma once

#include <memory>
#include <optional>
#include <string_view>
#include <system_error>

#include <slang/ast/Compilation.h>
#include <slang/diagnostics/Diagnostics.h>
#include <slang/driver/Driver.h>

#include "lyra/frontend/slang_source_manager.hpp"
#include "lyra/support/force_targets.hpp"

namespace lyra::frontend {

// What the rest of the compiler reads once the front end has run: the
// elaborated design, where each span of its source is, and what a force takes
// over as the front end was told to read the standard. The driver that
// produced it owns the text every span names a piece of, so it has to outlive
// this.
struct ParseResult {
  std::unique_ptr<slang::ast::Compilation> compilation;
  SlangSourceManager sources;
  support::ForceTargets force_targets;
};

// Processes the driver's options with Lyra's reading of the standard beneath
// them, so any option it was given still overrides that reading. Whether the
// driver was given anything to read is the caller's question. Returns false
// when an option cannot be taken; the front end has said why.
auto ProcessOptions(slang::driver::Driver& driver) -> bool;

// Tells the driver that the files `pattern` matches, in the front end's own
// glob syntax, are published text its user did not write and cannot change.
// Nothing that is a warning by default, the front end's or Lyra's, is shown
// from them, nor from the body of a macro they define wherever the user expands
// it, whatever severity the reading of the standard or the warning options give
// it, as a C++ compiler hides a system header's warnings. A newer front end
// that warns of a published text then breaks no build of it. Returns what
// stopped the driver taking the pattern.
auto TreatAsPublished(slang::driver::Driver& driver, std::string_view pattern)
    -> std::error_code;

// Applies the driver's options, reports `declaration_warnings`, reads
// everything the driver was pointed at, and elaborates. What stands in the
// design's declaration was found before there were options to say its level by,
// so it is reported here, once there are. Returns nullopt when a source could
// not be read or a syntax error stopped the parse, which has been reported.
auto Elaborate(
    slang::driver::Driver& driver,
    const slang::Diagnostics& declaration_warnings)
    -> std::optional<ParseResult>;

// Reports everything the front end has to say of the design -- what elaborating
// each declaration found, and what only the whole elaborated design answers --
// through the one engine the options configured. Returns false when anything
// reported so far was told as an error.
auto ReportSlangDiagnostics(
    slang::driver::Driver& driver, slang::ast::Compilation& compilation)
    -> bool;

}  // namespace lyra::frontend
