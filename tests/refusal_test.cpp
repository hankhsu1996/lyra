// Whether a legal program Lyra does not carry out is told so where it writes
// what is not carried out, in the words that name it, and once. Such a program
// is right, so the message is all its author has: one at another place, or one
// that names nothing, sends them looking for a mistake they did not make.
//
// Each design marks the lines Lyra refuses with what it says there, and is held
// to those lines exactly. What stands unmarked beside them is as much a claim:
// the nearest forms Lyra does carry out, which a refusal reaching too far would
// refuse too.

#include <algorithm>
#include <cstddef>
#include <cstdio>
#include <expected>
#include <filesystem>
#include <format>
#include <gtest/gtest.h>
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

// What a design says of itself: the errors it is owed, each as `<line>:
// <text>`, and the options it is built with, which its first line names where
// it needs any.
struct Marks {
  std::vector<std::string> refused;
  std::string options;
};

auto LinesOf(const std::string& text) -> std::vector<std::string> {
  std::vector<std::string> lines;
  std::istringstream in(text);
  for (std::string line; std::getline(in, line);) {
    lines.push_back(line);
  }
  return lines;
}

auto MarksOf(const std::string& source) -> Marks {
  constexpr std::string_view kRefused = "// refused: ";
  constexpr std::string_view kOptions = "// options: ";
  Marks marks;
  std::size_t number = 0;
  for (const std::string& line : LinesOf(source)) {
    ++number;
    if (number == 1 && line.starts_with(kOptions)) {
      marks.options = line.substr(kOptions.size());
    }
    if (const std::size_t at = line.find(kRefused); at != std::string::npos) {
      marks.refused.push_back(
          std::format("{}: {}", number, line.substr(at + kRefused.size())));
    }
  }
  return marks;
}

// Every error a run said, as a design marks one where it stands at a line of
// `file`, and as the run wrote it where it does not. A failure of the
// compiler's own opens with the same word, so it is one of them.
auto ErrorsSaid(const std::string& output, const std::string& file)
    -> std::vector<std::string> {
  constexpr std::string_view kWord = ": error: ";
  const std::string of_the_design = file + ":";
  std::vector<std::string> said;
  for (const std::string& line : LinesOf(output)) {
    const std::size_t place_end = line.find(kWord);
    if (place_end == std::string::npos) {
      if (line.starts_with("error: ")) said.push_back(line);
      continue;
    }
    if (!line.starts_with(of_the_design)) {
      said.push_back(line);
      continue;
    }
    const std::string place =
        line.substr(of_the_design.size(), place_end - of_the_design.size());
    said.push_back(
        std::format(
            "{}: {}", place.substr(0, place.find(':')),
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
    Marks marks = MarksOf(source);
    ASSERT_FALSE(marks.refused.empty())
        << "the design marks no line, so it says nothing of what is refused";

    const std::expected<std::filesystem::path, std::string> work =
        MakeScratchDir();
    ASSERT_TRUE(work) << work.error();
    const std::string file = design_.filename().string();
    lyra::test::WriteFile(*work / file, source);
    const ProcessOutcome run = lyra::test::RunLyraFrom(
        lyra::test::ResolveLyra(), *work,
        std::format("run --top Top {} {}", marks.options, file));
    std::error_code ignored;
    std::filesystem::remove_all(*work, ignored);

    const std::string output = run.stdout_text + run.stderr_text;
    std::ranges::sort(marks.refused);
    EXPECT_EQ(ErrorsSaid(output, file), marks.refused) << output;
    EXPECT_NE(ExitCodeOf(run), 0) << output;
  }

 private:
  std::filesystem::path design_;
};

}  // namespace

auto main(int argc, char** argv) -> int {
  testing::InitGoogleTest(&argc, argv);
  const std::filesystem::path root =
      lyra::test::ResolveDeclaredInput("tests/refusals");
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
