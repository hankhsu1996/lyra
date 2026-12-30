#pragma once

#include <string>
#include <variant>

namespace lyra::hir {

// The hierarchical name of a scope (LRM 23.6) as far as the text fixes it:
// the package, the classes, the subroutine and the named blocks around it, as
// the front end writes them, which is what a construct inside it reports for
// itself (LRM 21.2.1.5). A package or a class is joined to what it declares by
// `::`, and anything else to what it holds by `.`.
//
// One compiled body serves every instance of a design element, so where the
// scope lies inside an instance its name begins with that instance's, which
// only a run knows, and the text is what follows it -- nothing, for the
// instance's own scope. One compiled body serves several specializations of a
// class too, whose name holds the values of its parameters (LRM 8.25), so in
// one a namespace holds the name begins with that of the specialization the
// code runs as, and the text is what follows it, the separator joining the two
// included. Elsewhere -- a package, `$unit`, any other class declared in
// either -- the text is the whole name.
struct NameBelowInstance {
  std::string text;

  auto operator==(const NameBelowInstance&) const -> bool = default;
};

struct NameBelowSpecialization {
  std::string text;

  auto operator==(const NameBelowSpecialization&) const -> bool = default;
};

struct WholeName {
  std::string text;

  auto operator==(const WholeName&) const -> bool = default;
};

using FixedName =
    std::variant<NameBelowInstance, NameBelowSpecialization, WholeName>;

}  // namespace lyra::hir
