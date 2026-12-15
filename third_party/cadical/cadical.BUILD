# CaDiCaL (MIT), Armin Biere's satisfiability solver: its C++ library alone,
# compiled with the defines its own `./configure --quiet --no-tracing` gives it
# on the oldest platform Lyra supports.

load("@rules_cc//cc:defs.bzl", "cc_library")

# The license, which an artifact holding the library carries.
exports_files(["LICENSE"])

cc_library(
    name = "cadical",
    srcs = glob(
        [
            "src/*.c",
            "src/*.cpp",
            "src/*.h",
            "src/*.hpp",
        ],
        exclude = [
            "src/cadical.cpp",
            "src/cadical.hpp",
            "src/ccadical.cpp",
            "src/ccadical.h",
            "src/ipasir.cpp",
            "src/ipasir.h",
            "src/mobical.cpp",
        ],
    ),
    hdrs = ["src/cadical.hpp"],
    # Lyra never traces the calls it makes to the solver, so the code doing it
    # is left out. NTRACING removes members from the solver's class, so every
    # translation unit including its header must see it, or the class has two
    # definitions.
    defines = ["NTRACING"],
    includes = ["src"],
    # NBUILD takes the version from the source, since no make step writes the
    # build description; NDEBUG and QUIET leave out assertions, messages and
    # profiling, as configure does without `--check` and with `--quiet`. None
    # changes what the header declares.
    local_defines = [
        "NBUILD",
        "NDEBUG",
        "QUIET",
    ],
    visibility = ["//visibility:public"],
)
