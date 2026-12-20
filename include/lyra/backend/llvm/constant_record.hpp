#pragma once

#include <cstdint>
#include <variant>
#include <vector>

#include "lyra/support/layout.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/value/value_type.hpp"

namespace llvm {
class Constant;
class LLVMContext;
}  // namespace llvm

namespace lyra::backend::llvm_backend {

// The type of one field of a library structure a constant is stated as, as far
// as emitting data needs it: an integer of some bytes, an IEEE 754 value of
// some bytes, a pointer to data or to code, a structure of the library's own,
// which the constant states as a record of its own, or a view of entries, laid
// out as the library's own view is.
struct IntegerField {
  std::uint64_t size = 0;
};

struct FloatingField {
  std::uint64_t size = 0;
};

struct PointerField {};

struct RecordField {};

struct SpanField {};

using FieldKind = std::variant<
    IntegerField, FloatingField, PointerField, RecordField, SpanField>;

struct FieldLayout {
  std::uint64_t offset = 0;
  FieldKind kind;
};

// The record layout of one structure of the runtime library, as the host's C++
// compiler computed it: its size and alignment, and the offset and type of each
// field in declaration order. It is what a C++ compiler holds for a class it
// has seen the definition of; this compiler reads no C++, so it is taken from
// the structure itself where this compiler is built against the library.
struct LibraryRecordLayout {
  support::Layout layout;
  std::vector<FieldLayout> fields;
};

// Throws for a kind no constant is stated as.
[[nodiscard]] auto LayoutOfLibraryRecord(support::LibraryDecl decl)
    -> LibraryRecordLayout;

// A constant the runtime library reads as one of its own structures, laid out
// where the host's C++ compiler laid that structure out: each field at the
// offset the compiler gave the member, and the gaps between them, and after
// the last, filled with zero bytes. The offsets and the size come from the
// structure itself, so the two sides agree because they read one declaration,
// and the constant is packed so that no layout rule of LLVM's own moves a
// field.
class ConstantRecord {
 public:
  ConstantRecord(llvm::LLVMContext& context, std::uint64_t size);

  // Places `value` at `offset`, which lies at or past where the field placed
  // before it ends.
  void Place(std::uint64_t offset, llvm::Constant* value);
  // Places `value` as an integer of the bytes `at` gives the field, where it
  // gives it.
  void PlaceInteger(value::StatedAt at, std::uint64_t value);

  [[nodiscard]] auto Build() && -> llvm::Constant*;

 private:
  void PadTo(std::uint64_t offset);

  llvm::LLVMContext* context_;
  std::uint64_t size_;
  std::uint64_t end_ = 0;
  std::vector<llvm::Constant*> fields_;
};

}  // namespace lyra::backend::llvm_backend
