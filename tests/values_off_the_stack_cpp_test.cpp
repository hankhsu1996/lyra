// A program the C++ backend builds keeps a value larger than the stack it was
// started with off that stack. How much of the stack a body then takes is its
// host compiler's as much as Lyra's: clang at its default level reserves stack
// in a coroutine for every value its frame holds, so the program is built with
// clang -- the release Lyra links, so the answer is the same on every machine.

#include <array>
#include <filesystem>
#include <format>
#include <fstream>
#include <gtest/gtest.h>
#include <string>

#include "conformance/framework/process.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/values_off_the_stack.hpp"

namespace {

// An eighth of the stack the program is run on, and less than any part of a
// value in the design that is past that stack.
constexpr int kLargestFrameBytes = 65536;

// A compiler that refuses a function whose frame is past that bound, so a
// frame holding a large value fails the build even where the run never enters
// the function.
auto WriteCompilerRefusingLargeFrames(
    const std::filesystem::path& path, const std::filesystem::path& clangxx)
    -> void {
  std::ofstream(path) << std::format(
      "#!/bin/sh\nexec '{}' -Wframe-larger-than={} "
      "-Werror=frame-larger-than \"$@\"\n",
      clangxx.string(), kLargestFrameBytes);
  std::filesystem::permissions(
      path, std::filesystem::perms::owner_exec,
      std::filesystem::perm_options::add);
}

TEST(ValuesOffTheStack, TheCppBackendBuiltByClangKeepsThemOffIt) {
  const auto clangxx = lyra::test::ResolveClangxx();
  ASSERT_FALSE(clangxx.empty());
  const auto dir = conformance::framework::MakeScratchDir();
  ASSERT_TRUE(dir.has_value()) << dir.error();
  const auto compiler = *dir / "clang++";
  WriteCompilerRefusingLargeFrames(compiler, clangxx);
  const std::array<std::string, 4> build_options = {
      "--backend", "cpp", "--cxx", compiler.string()};
  lyra::test::ExpectValuesKeptOffTheStack(build_options);
}

}  // namespace
