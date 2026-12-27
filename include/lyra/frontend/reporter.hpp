#pragma once

#include <memory>
#include <string>
#include <vector>

#include <slang/diagnostics/DiagnosticEngine.h>
#include <slang/diagnostics/Diagnostics.h>
#include <slang/driver/Driver.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/render.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::frontend {

// Defines every message of Lyra's in `engine`, each warning by the name its
// level is set by, so whatever sets the level of a warning the front end finds
// -- an option, a pragma, a listing, a waiver -- sets that of Lyra's too. An
// engine gives an option only to the warnings it knows, so this comes before
// it is given any, once for each engine.
void AddOwnDiagnostics(slang::DiagnosticEngine& engine);

// Every diagnostic a build may be told of whose level a reader can ask for:
// the front end's, and each warning of Lyra's.
auto KnownDiagnostics() -> std::vector<slang::DiagCode>;

// What a run has told its reader: the text as it was shown, and how many
// messages of each kind it holds.
struct ShownMessages {
  std::string text;
  diag::MessageCounts counts;
};

// Tells the user of every message of one run, the front end's and Lyra's
// alike, in one form, at the level the user gave each, and keeps the account
// of what it told. The front end's own engine decides for both, since it alone
// knows the options, the pragmas and the waivers, which of the text its user
// cannot change, and how many errors to stop at.
class Reporter {
 public:
  // Takes over what `driver` shows, and defines Lyra's messages in it, so this
  // is made before the driver reads its command line. The driver has to
  // outlive it.
  explicit Reporter(slang::driver::Driver& driver);

  // Shows `entry` where its level lets it be shown, and says what it was told
  // as. The compiler's own failure is always shown, since it is no error of
  // the design the user is bounding and the run has to say it happened.
  auto Show(const diag::DiagnosticSink::Entry& entry) -> diag::Level;

  // A message standing at no piece of source.
  void operator()(diag::Diagnostic raised);

  // A message standing in the numbering `spans` holds.
  void operator()(
      std::shared_ptr<const source::SpanTable> spans, diag::Diagnostic raised);

  // Shows what an earlier run was told, as part of what this one is.
  void ShowAgain(const ShownMessages& earlier);

  // Lists the waivers no message matched so far, where the user asked for the
  // list. It is about the waivers and not the design, so it counts as no
  // message.
  void ListUnusedWaivers();

  [[nodiscard]] auto Shown() const -> const ShownMessages&;

 private:
  class Client;

  slang::driver::Driver* driver_;
  std::shared_ptr<Client> client_;
};

}  // namespace lyra::frontend
