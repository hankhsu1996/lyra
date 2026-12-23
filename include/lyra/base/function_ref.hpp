#pragma once

#include <concepts>
#include <memory>
#include <type_traits>

namespace lyra::base {

template <typename Signature>
class FunctionRef;

// A borrowed callable whose type is erased: where it lies, and the function
// that calls it there, as LLVM's `function_ref` and Rust's `&dyn Fn` are. It
// owns nothing, so it is held only while what it refers to is alive.
template <typename R, typename... Params>
class FunctionRef<R(Params...)> {
 public:
  using Callback = R (*)(void* callable, Params... params);

  // Refers to nothing, as LLVM's empty `function_ref` does: what a slot holds
  // before one is lent into it. Calling it is an error.
  FunctionRef() = default;
  // Refers to `callable`, called by `callback`: for a callable whose call is
  // known only as a function, such as a closure's vtable entry or a member
  // function of the object lent.
  FunctionRef(void* callable, Callback callback)
      : callable_(callable), callback_(callback) {
  }
  // Refers to `callable`, called through the call its own type has, as LLVM's
  // `function_ref` and the standard's are made from any callable. Two kinds of
  // callable theirs take are refused here. A const one could be kept only by
  // casting its const away, since what is kept is the untyped pointer a
  // closure's call is entered with. A temporary outlives the reference only
  // where the reference is an argument; theirs leave clang's `lifetimebound`
  // to report one held past its statement, an attribute GCC refuses to build.
  template <typename Callable>
    requires(!std::same_as<std::remove_cv_t<Callable>, FunctionRef> &&
             !std::is_const_v<Callable> &&
             std::is_invocable_r_v<R, Callable&, Params...>)
  explicit FunctionRef(Callable& callable)
      : callable_(static_cast<void*>(std::addressof(callable))),
        callback_(&CallAt<Callable>) {
  }

  auto operator()(Params... params) const -> R {
    return callback_(callable_, params...);
  }

 private:
  template <typename Callable>
  static auto CallAt(void* callable, Params... params) -> R {
    return (*static_cast<Callable*>(callable))(params...);
  }

  void* callable_ = nullptr;
  Callback callback_ = nullptr;
};

}  // namespace lyra::base
