// Whether a legal program Lyra does not carry out is told so where it writes
// what is not carried out, in the words that name it, and once. Such a program
// is right, so the message is all its author has: one at another place, or one
// that names nothing, sends them looking for a mistake they did not make.
//
// Each design marks the lines Lyra refuses with what it says there, and is held
// to those lines exactly. What stands unmarked beside them is as much a claim:
// the nearest forms Lyra does carry out, which a refusal reaching too far would
// refuse too.
//
// A design whose refusals answer foreign code (LRM 36) has a C source of its
// own name beside it, which marks the questions it asks the same way.

#include <algorithm>
#include <cstddef>
#include <cstdio>
#include <expected>
#include <filesystem>
#include <format>
#include <gtest/gtest.h>
#include <iterator>
#include <memory>
#include <sstream>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <vector>

#include <fmt/format.h>

#include "conformance/framework/process.hpp"
#include "tests/framework/cli_fixture.hpp"

namespace {

using conformance::framework::ExitCodeOf;
using conformance::framework::MakeScratchDir;
using conformance::framework::ProcessOutcome;

// What foreign code asks its questions through.
constexpr std::string_view kForeignHeader = "vpi_answers.h";

// The directory every design lies under.
auto Refusals() -> std::filesystem::path {
  return lyra::test::ResolveDeclaredInput("tests/refusals");
}

auto LinesOf(const std::string& text) -> std::vector<std::string> {
  std::vector<std::string> lines;
  std::istringstream in(text);
  for (std::string line; std::getline(in, line);) {
    lines.push_back(line);
  }
  return lines;
}

// The errors `source` marks as owed to it, each as `<file>:<line>: <text>`.
auto MarksOf(const std::string& source, std::string_view file)
    -> std::vector<std::string> {
  constexpr std::string_view kRefused = "// refused: ";
  std::vector<std::string> marks;
  std::size_t number = 0;
  for (const std::string& line : LinesOf(source)) {
    ++number;
    if (const std::size_t at = line.find(kRefused); at != std::string::npos) {
      marks.push_back(
          std::format(
              "{}:{}: {}", file, number, line.substr(at + kRefused.size())));
    }
  }
  return marks;
}

// The options a design is built with, which its first line names where it needs
// any.
auto OptionsOf(const std::string& source) -> std::string {
  constexpr std::string_view kOptions = "// options: ";
  const std::string first = source.substr(0, source.find('\n'));
  return first.starts_with(kOptions) ? first.substr(kOptions.size())
                                     : std::string{};
}

// Every error a run said, as a mark says one where it stands in a file, and as
// the run wrote it where it does not. A failure of the compiler's own opens
// with the same word, so it is one of them.
auto ErrorsSaid(const std::string& output) -> std::vector<std::string> {
  constexpr std::string_view kWord = ": error: ";
  std::vector<std::string> said;
  for (const std::string& line : LinesOf(output)) {
    const std::size_t place_end = line.find(kWord);
    if (place_end == std::string::npos) {
      if (line.starts_with("error: ")) said.push_back(line);
      continue;
    }
    // A place is a file and a line, with the column after them where the
    // compiler says one.
    const std::string place = line.substr(0, place_end);
    const std::size_t file_end = place.find(':');
    const std::size_t line_end = file_end == std::string::npos
                                     ? file_end
                                     : place.find(':', file_end + 1);
    said.push_back(
        std::format(
            "{}: {}", place.substr(0, line_end),
            line.substr(place_end + kWord.size())));
  }
  std::ranges::sort(said);
  return said;
}

class RefusalTest : public testing::Test {
 public:
  explicit RefusalTest(std::filesystem::path design)
      : design_(std::move(design)) {
  }

 protected:
  void TestBody() override {
    const std::string source = lyra::test::ReadWholeFile(design_);
    const std::string file = design_.filename().string();
    const std::vector<std::string> of_the_design = MarksOf(source, file);
    std::vector<std::string> marks = of_the_design;

    const std::expected<std::filesystem::path, std::string> work =
        MakeScratchDir();
    ASSERT_TRUE(work) << work.error();
    lyra::test::WriteFile(*work / file, source);

    std::string options = OptionsOf(source);
    const std::filesystem::path foreign =
        std::filesystem::path(design_).replace_extension(".c");
    if (std::filesystem::exists(foreign)) {
      const std::string asked = lyra::test::ReadWholeFile(foreign);
      const std::string foreign_file = foreign.filename().string();
      std::ranges::copy(
          MarksOf(asked, foreign_file), std::back_inserter(marks));
      lyra::test::WriteFile(*work / foreign_file, asked);
      lyra::test::WriteFile(
          *work / kForeignHeader,
          lyra::test::ReadWholeFile(Refusals() / kForeignHeader));
      options += std::format(" --dpi-link {}", foreign_file);
    }
    ASSERT_FALSE(marks.empty())
        << "the design marks no line, so it says nothing of what is refused";

    const ProcessOutcome run = lyra::test::RunLyraFrom(
        lyra::test::ResolveLyra(), *work,
        std::format("run --top Top {} {}", options, file));
    std::error_code ignored;
    std::filesystem::remove_all(*work, ignored);

    const std::string output = run.stdout_text + run.stderr_text;
    std::ranges::sort(marks);
    EXPECT_EQ(ErrorsSaid(output), marks) << output;
    // A refusal of the design ends it. One that answers foreign code is that
    // code's to act on, and the run goes on (LRM 38.2).
    EXPECT_EQ(ExitCodeOf(run) == 0, of_the_design.empty()) << output;
  }

 private:
  std::filesystem::path design_;
};

}  // namespace

auto main(int argc, char** argv) -> int {
  testing::InitGoogleTest(&argc, argv);
  const std::filesystem::path root = Refusals();
  std::vector<std::filesystem::path> designs;
  for (const auto& entry :
       std::filesystem::recursive_directory_iterator(root)) {
    if (entry.path().extension() == ".sv") designs.push_back(entry.path());
  }
  if (designs.empty()) {
    fmt::print(stderr, "'{}' holds no design\n", root.string());
    return 1;
  }
  std::ranges::sort(designs);
  for (const std::filesystem::path& design : designs) {
    testing::RegisterTest(
        design.parent_path().filename().string().c_str(),
        design.stem().string().c_str(), nullptr, nullptr, __FILE__, __LINE__,
        [design] -> testing::Test* {
          return std::make_unique<RefusalTest>(design).release();
        });
  }
  return RUN_ALL_TESTS();
}
