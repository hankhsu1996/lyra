#include "lyra/base/source_location.hpp"

#include <cstdint>

#include "lyra/base/output_stream.hpp"

namespace lyra::base {

void SourceLocation::Print(OutputStream& out) const {
  if (!IsValid()) {
    return;
  }
  out.Write(File());
  out.Write(":");
  out.WriteDecimal(std::uint64_t{Line()});
  out.Write(":");
  out.WriteDecimal(std::uint64_t{Column()});
}

}  // namespace lyra::base
