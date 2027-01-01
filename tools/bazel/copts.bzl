"""Compiler flags applied to Lyra's own C++ targets.

Scoped per-target rather than set build-wide so that every dependency keeps
its own warning policy.
"""

# -Wall / -Wextra are the baseline. They live here rather than build-wide so a
# dependency is never compiled under Lyra's warning policy, which is what makes
# it safe to keep the set strict: no suppression is ever owed to third-party
# code.
#
# -Werror: a warning fails the build. Most compiles run on a machine nobody is
# watching, where a warning is printed once and is gone from every later build
# that takes the result from a cache, so one that is not fatal is read by no
# one. Lyra is built by two compilers and each warns about things the other
# does not, so a build is clean only when both are.
#
# -Wno-unused-command-line-argument: the header-parse action is handed both
# -fsyntax-only and -c, so the driver reports -c as unused once per header.
# The flags come from the toolchain's generated command line, not from any
# source here, so the diagnostic can only ever be noise.
#
# -fno-semantic-interposition: position-independent code lets GCC assume any
# exported function may be replaced by a same-named one loaded at run time, so
# it neither inlines one into another nor calls it directly, even within one
# file. Nothing here is a shared library anyone replaces a function of -- the
# runtime ships as a static archive linked into the program -- so the
# assumption only costs. Clang already makes the opposite one by default, so
# stating it keeps the two compilers building the same code.
LYRA_COPTS = [
    "-Wall",
    "-Wextra",
    "-Werror",
    "-Wno-unused-command-line-argument",
    "-fno-semantic-interposition",
]

# -Wexit-time-destructors, for the libraries a built program links: C's `exit`
# destroys every object of static storage duration before the process ends,
# and foreign code may call it on a thread of its own while the design's thread
# runs on, reading those objects (C++ [basic.start.term]). An object such a
# library keeps for the whole run is therefore never destroyed. GCC has no such
# warning, and the build under clang states the rule for both.
#
# -ffp-contract=off: a product and a sum joined into one operation round once
# instead of twice where the target has such an operation, so one program would
# work out other numbers on one machine than on the next. A seed gives the same
# values on both (LRM 18.14), and what the library counts in doubles decides
# them.
RUNTIME_COPTS = LYRA_COPTS + ["-ffp-contract=off"] + select({
    "@rules_cc//cc/compiler:clang": ["-Wexit-time-destructors"],
    "//conditions:default": [],
})
