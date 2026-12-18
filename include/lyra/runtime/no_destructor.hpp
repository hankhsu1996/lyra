#pragma once

namespace lyra::runtime {

// An object of static storage duration that is built and never ended, as a
// Rust `static` is never dropped. A variable of a package or a class lives as
// long as the simulation (LRM 6.21, 8.9), and the process can end on a thread
// other than the one running the design -- foreign code calling C's `exit` --
// while that thread still reads it; ending it at exit would hand that thread
// storage that has ended ([basic.start.term]/7). It is a union so that
// `s.value` names the object as a member, whose address is a constant a record
// of the program holds.
//
// The constructor and destructor are defined outside the class, so that a
// statement that the library has already compiled the holder of a type reaches
// them too.
template <typename T>
union NoDestructor {
  NoDestructor();
  NoDestructor(const NoDestructor&) = delete;
  NoDestructor(NoDestructor&&) = delete;
  auto operator=(const NoDestructor&) -> NoDestructor& = delete;
  auto operator=(NoDestructor&&) -> NoDestructor& = delete;
  ~NoDestructor();

  T value;
};

template <typename T>
NoDestructor<T>::NoDestructor() : value() {
}

template <typename T>
NoDestructor<T>::~NoDestructor() {
}

}  // namespace lyra::runtime
