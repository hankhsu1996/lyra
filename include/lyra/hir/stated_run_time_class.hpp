#pragma once

#include <map>
#include <optional>
#include <string>
#include <variant>
#include <vector>

#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/real_bits.hpp"
#include "lyra/hir/run_time_class_reference.hpp"
#include "lyra/hir/static_property_id.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/float_width.hpp"

namespace lyra::hir {

// A class code creates an object of or casts to (LRM 8.7, 8.16), and which of
// its run-time classes, where it has any (LRM 8.25).
struct StatedClass {
  ClassKey cls;
  std::optional<RunTimeClassReference> run_time_class;
};

// A method of the class `cls` by the name it is declared under, or its
// constructor, a function (LRM 8.7), where there is no name; and the run-time
// class it is entered with, where it is entered with one (LRM 8.10).
struct StatedMethod {
  ClassKey cls;
  std::optional<std::string> name;
  SubroutineKind kind = SubroutineKind::kFunction;
  std::optional<RunTimeClassReference> run_time_class;
};

// A static property of a class with no run-time class, by its name within the
// class, which is the program's one cell; and one of a class that has them, by
// its position in the class, which the run-time class keeps a cell of (LRM
// 8.9, 8.25).
struct StatedStaticOfClass {
  ClassKey cls;
  support::QualifiedName name;
};
struct StatedStaticOfRunTimeClass {
  RunTimeClassReference run_time_class;
  StaticPropertyId property;
};
using StatedStatic =
    std::variant<StatedStaticOfClass, StatedStaticOfRunTimeClass>;

// An integral value and what says how it lies as data: the type it is a value
// of, which can hold an x or a z where the value itself has none.
struct StatedIntegral {
  IntegralConstant value;
  Signedness signedness = Signedness::kUnsigned;
  IntegralStateKind state_kind = IntegralStateKind::kTwoState;
};

// A real value (LRM 6.12) and the width of the type it is a value of.
struct StatedReal {
  RealBits value;
  support::FloatWidth width;
};

// The value a specialization holds of a value parameter.
using StatedValue = std::variant<StatedIntegral, StatedReal, std::string>;

// What a specialization settles of the run-time classes of one class of it (LRM
// 8.25), which the code of the class reads through the run-time class it runs
// for and so cannot state itself: the hierarchical name the specialization has,
// its parameters' values included (LRM 21.2.1.5); the class whose code it runs,
// the run-time class of what the class extends where that has one, of each
// interface class of its declaration's own list, of each class declared in it,
// and of each class its bodies reference, at the position they do; each class
// that they leave to the specialization and create an object of or cast to,
// each method of one that they call and each static property of one that they
// name, at the position they name it by; and the value of each parameter they
// read as the specialization's.
struct StatedRunTimeClass {
  std::string name;
  ClassKey cls;
  std::optional<RunTimeClassReference> base;
  std::vector<RunTimeClassReference> local_interfaces;
  std::vector<RunTimeClassReference> declared;
  std::vector<RunTimeClassReference> references;
  std::vector<StatedClass> definitions;
  std::vector<StatedMethod> methods;
  std::vector<StatedStatic> statics;
  std::vector<StatedValue> values;
};

// What the program states: a run-time class of no instance, which is the whole
// of it, or the pattern of those of instances.
using StatedRunTimeClassName =
    std::variant<ProgramRunTimeClass, RunTimeClassPattern>;

// What each specialization states, by the name of what it states.
using StatedRunTimeClasses =
    std::map<StatedRunTimeClassName, StatedRunTimeClass>;

}  // namespace lyra::hir
