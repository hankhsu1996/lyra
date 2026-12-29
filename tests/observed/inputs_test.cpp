#include "lyra/observed/inputs.hpp"

#include <array>
#include <bit>
#include <cstddef>
#include <cstdlib>
#include <elf.h>
#include <filesystem>
#include <format>
#include <fstream>
#include <gtest/gtest.h>
#include <ios>
#include <optional>
#include <string>
#include <variant>
#include <vector>

#include "lyra/statistics/statistics.hpp"

namespace {

using lyra::observed::CurrentAnswers;
using lyra::observed::EncodeInput;
using lyra::observed::EncodeObservedInputs;
using lyra::observed::EnvironmentRead;
using lyra::observed::FileContentRead;
using lyra::observed::Inputs;
using lyra::observed::ObservedInput;
using lyra::statistics::CorruptedCacheEntry;
using lyra::statistics::DigestMismatch;
using lyra::statistics::MissReason;

// A build that got two answers to one question observed no one set of inputs,
// and says which question it was; a question about what the build itself
// writes is no input, however many answers it got.
TEST(ObservedInputs, ASecondAnswerNamesItsQuestionUnlessTheBuildWroteIt) {
  const std::filesystem::path written = "/build/writes/lyra.lock";
  Inputs inputs;
  inputs.Record(FileContentRead{.path = written}, "before");
  inputs.Record(FileContentRead{.path = written}, "after");
  inputs.Record(EnvironmentRead{.name = "LYRA_TEST_SET"}, "1");
  const std::array own_outputs{written};
  const auto settled = inputs.Settled(own_outputs);
  ASSERT_TRUE(settled.has_value()) << settled.error().modified_input;
  EXPECT_EQ(settled->size(), 1U);

  inputs.Record(EnvironmentRead{.name = "LYRA_TEST_SET"}, "2");
  const auto unsettled = inputs.Settled(own_outputs);
  ASSERT_FALSE(unsettled.has_value());
  EXPECT_EQ(
      unsettled.error().modified_input,
      "the environment variable LYRA_TEST_SET");
}

// Inputs an earlier build kept answer as they did then, or name the first
// question that answers otherwise now; bytes that do not read back as inputs
// are a damaged entry.
TEST(ObservedInputs, KeptInputsNameTheFirstQuestionAnsweredOtherwise) {
  const auto dir =
      std::filesystem::path(::testing::TempDir()) / "observed_mismatch";
  std::filesystem::create_directories(dir);
  const auto file = dir / "read.sv";
  std::ofstream(file) << "now\n";
  const lyra::observed::Input read = FileContentRead{.path = file};

  Inputs asked;
  CurrentAnswers answers(asked);
  const std::string holding = EncodeObservedInputs({ObservedInput{
      .input = EncodeInput(read), .answer = lyra::observed::AnswerNow(read)}});
  EXPECT_FALSE(answers.MismatchOf(holding).has_value());

  const std::string changed = EncodeObservedInputs(
      {ObservedInput{.input = EncodeInput(read), .answer = "then"}});
  const std::optional<MissReason> mismatch = answers.MismatchOf(changed);
  ASSERT_TRUE(mismatch.has_value());
  ASSERT_TRUE(std::holds_alternative<DigestMismatch>(*mismatch));
  EXPECT_EQ(
      std::get<DigestMismatch>(*mismatch).changed_input,
      std::format("the contents of '{}'", file.string()));

  const std::optional<MissReason> unreadable =
      answers.MismatchOf("not a set of inputs");
  ASSERT_TRUE(unreadable.has_value());
  EXPECT_TRUE(std::holds_alternative<CorruptedCacheEntry>(*unreadable));
}

template <typename Record>
void Append(std::string& bytes, const Record& record) {
  const auto raw = std::bit_cast<std::array<char, sizeof(Record)>>(record);
  bytes.append(raw.data(), raw.size());
}

constexpr std::size_t kBuildIdSize = 8;

// A program's file as far as its headers go, carrying `build_id` in the note a
// linker writes it in.
auto ProgramCarrying(const std::array<char, kBuildIdSize>& build_id)
    -> std::string {
  constexpr std::array<char, 4> kOwner{'G', 'N', 'U', '\0'};
  constexpr Elf64_Nhdr kNote{
      .n_namesz = kOwner.size(),
      .n_descsz = kBuildIdSize,
      .n_type = NT_GNU_BUILD_ID};
  constexpr std::size_t kNoteAt = sizeof(Elf64_Ehdr) + sizeof(Elf64_Phdr);
  constexpr std::size_t kNoteSize =
      sizeof(kNote) + kOwner.size() + kBuildIdSize;
  std::string bytes;
  Append(
      bytes, Elf64_Ehdr{
                 .e_ident =
                     {ELFMAG0, ELFMAG1, ELFMAG2, ELFMAG3, ELFCLASS64,
                      ELFDATA2LSB, EV_CURRENT},
                 .e_type = ET_EXEC,
                 .e_machine = EM_X86_64,
                 .e_version = EV_CURRENT,
                 .e_entry = 0,
                 .e_phoff = sizeof(Elf64_Ehdr),
                 .e_shoff = 0,
                 .e_flags = 0,
                 .e_ehsize = sizeof(Elf64_Ehdr),
                 .e_phentsize = sizeof(Elf64_Phdr),
                 .e_phnum = 1,
                 .e_shentsize = 0,
                 .e_shnum = 0,
                 .e_shstrndx = 0});
  Append(
      bytes, Elf64_Phdr{
                 .p_type = PT_NOTE,
                 .p_flags = PF_R,
                 .p_offset = kNoteAt,
                 .p_vaddr = 0,
                 .p_paddr = 0,
                 .p_filesz = kNoteSize,
                 .p_memsz = kNoteSize,
                 .p_align = 4});
  Append(bytes, kNote);
  Append(bytes, kOwner);
  Append(bytes, build_id);
  return bytes;
}

// Two versions of a program a package installed at one path, with one date and
// of one size, are two programs, told apart by the build id each carries. A
// file carrying none, or no program at all, is named without one.
TEST(ObservedInputs, AProgramIsNamedByItsBuildId) {
  const auto dir =
      std::filesystem::path(::testing::TempDir()) / "observed_build_id";
  std::filesystem::create_directories(dir);
  const auto date = std::filesystem::file_time_type::clock::now();
  const auto identity_of = [&](const std::filesystem::path& path,
                               const std::string& bytes) {
    std::ofstream(path, std::ios::binary) << bytes;
    std::filesystem::last_write_time(path, date);
    return lyra::observed::IdentifyExecutable(path);
  };
  const std::string one =
      ProgramCarrying({'v', 'e', 'r', 's', 'i', 'o', 'n', '1'});
  const std::string two =
      ProgramCarrying({'v', 'e', 'r', 's', 'i', 'o', 'n', '2'});
  ASSERT_EQ(one.size(), two.size());
  // The identity but for the path, which has to differ here because one
  // process reads a file's build id once.
  const auto after_path = [](const std::string& identity) {
    return identity.substr(identity.find('\n'));
  };
  EXPECT_NE(
      after_path(identity_of(dir / "one", one)),
      after_path(identity_of(dir / "two", two)));
  EXPECT_EQ(
      after_path(identity_of(dir / "one_again", one)),
      after_path(identity_of(dir / "one_elsewhere", one)));
  EXPECT_EQ(
      after_path(identity_of(dir / "script", "#!/bin/sh\n")),
      after_path(identity_of(dir / "other_script", "#!/bin/sh\n")));
}

// A program found through a directory PATH names from the working directory is
// answered whole, since whoever runs it may run it in another directory.
TEST(ObservedInputs, AProgramFoundThroughARelativeDirectoryIsNamedWhole) {
  const auto dir =
      std::filesystem::path(::testing::TempDir()) / "observed_program";
  std::filesystem::create_directories(dir);
  const auto program = dir / "found_by_name";
  std::ofstream(program) << "#!/bin/sh\n";
  std::filesystem::permissions(program, std::filesystem::perms::owner_all);
  const char* const path = std::getenv("PATH");
  const std::string kept = path == nullptr ? "" : path;

  setenv("PATH", std::filesystem::relative(dir).c_str(), 1);
  const auto found = lyra::observed::FindProgramByName("found_by_name");
  setenv("PATH", kept.c_str(), 1);

  ASSERT_TRUE(found.has_value());
  EXPECT_TRUE(found->is_absolute()) << *found;
  EXPECT_TRUE(std::filesystem::equivalent(*found, program)) << *found;
}

}  // namespace
