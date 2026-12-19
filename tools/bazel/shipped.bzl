"""Build a target as a shipped artifact rather than as part of this build.

The runtime library is not a build product of the compiler; it is a product the
compiler hands to a user, and it runs their simulation. Its optimization is
therefore a property of the artifact, not of how the tool that ships it happened
to be built -- a compiler built for a quick edit-run loop must still hand out a
runtime worth running.

So is its compiler. A build under --lto optimizes the design's code together
with this library, which only works where the library carries bitcode
the LLVM release Lyra links can read; bitcode is read only by the release that
wrote it or a newer one. The library is therefore always compiled by the clang
`MODULE.bazel` pins to that release, whichever compiler builds Lyra, and its
objects carry that bitcode beside their machine code, so a link that does not
optimize across it reads them as ordinary objects.

The same holds for whatever else a build was asked to compile and link with. A
program a user builds links this library with their own compiler and nothing
this build knew, so a library instrumented because the compiler around it is
would ask that link for a runtime it was never told about.

The surface a user compiles against answers to the same thing, and for a second
reason: it has to be reachable as a set. A source file is staged by its place in
this repository, so a tool that finds one of them and takes the directory around
it is handed everything that happens to share that directory. Gathering the set
under a root of its own makes the set what is there, so the tool reads what this
build stated rather than what the tree looks like.
"""

load("@rules_cc//cc/common:cc_info.bzl", "CcInfo")

# The toolchain's own switch for the address sanitizer, which instruments what
# it compiles and links the sanitizer's runtime; a shipped artifact sets it
# rather than inheriting the enclosing build's.
_ADDRESS_SANITIZER = str(Label("@llvm//config:asan"))

# Whether the runtime is built to count its run. Only a shipped
# artifact sets it, so nothing else the build compiles ever counts.
_KEEPS_STATISTICS = str(Label("//tools/bazel:keeps_statistics"))

def _no_value_impl(_ctx):
    return []

keeps_statistics_setting = rule(
    implementation = _no_value_impl,
    build_setting = config.bool(flag = False),
    doc = "Set by a shipped artifact's transition, never on the command line.",
)

# A shipped artifact is built by the release's clang, optimized, with no option
# the enclosing build added, whatever that build asked for.
def _artifact_settings(copt, sanitized, keeps_statistics):
    return {
        "//command_line_option:compilation_mode": "opt",
        "//command_line_option:copt": copt,
        "//command_line_option:extra_toolchains": ["@llvm//toolchain:all"],
        "//command_line_option:linkopt": [],
        _ADDRESS_SANITIZER: sanitized,
        _KEEPS_STATISTICS: keeps_statistics,
    }

_ARTIFACT_SETTING_NAMES = _artifact_settings([], False, False).keys()

# The library carries machine code and bitcode, so a link optimizing a program
# whole can read it, except where it is built for a sanitizer: the fat-object
# pipeline would instrument a module twice, which the release refuses, so that
# library is machine code alone and a link optimizing the program whole links it
# as it links any member carrying no bitcode.
#
# It keeps no frame pointer, as the design's code it is linked with keeps none:
# the toolchain keeps one by default, which costs every call the library makes
# on a simulation's path and lets no unwinder walk a stack the design's frames
# are on anyway. A library built for a sanitizer keeps the default, which is
# what its reports are unwound by.
#
# Either way it is linked into a program and never into a shared object, so it
# is compiled as clang compiles code for an executable, position-independent
# as the host's compiler links one by default: a thread-local it defines is then
# read off the thread pointer directly, as an executable's own is, rather than
# found through a call as one in a library loaded at run time has to be. The
# run a thread is running is one, read by every wake.
def _shipped_transition_impl(_settings, attr):
    sanitized = getattr(attr, "sanitizer", "") == "address"
    return _artifact_settings(
        ["-fPIE"] + ([] if sanitized else ["-flto=thin", "-ffat-lto-objects", "-fomit-frame-pointer"]),
        sanitized,
        getattr(attr, "statistics", False),
    )

_shipped_transition = transition(
    implementation = _shipped_transition_impl,
    inputs = [],
    outputs = _ARTIFACT_SETTING_NAMES,
)

def _shipped_artifact_impl(ctx):
    out = ctx.actions.declare_file(ctx.attr.out)
    ctx.actions.symlink(output = out, target_file = ctx.file.lib)
    return [DefaultInfo(files = depset([out]))]

shipped_artifact = rule(
    implementation = _shipped_artifact_impl,
    doc = """Re-exports `lib` as `out`, built optimized and with no option the
enclosing build added, unless `sanitizer` names one the artifact is built to
run under, or `statistics` asks that it count its run.""",
    attrs = {
        "lib": attr.label(
            allow_single_file = True,
            cfg = _shipped_transition,
            mandatory = True,
        ),
        "out": attr.string(
            doc = "Shipped file name, which its consumers spell independently.",
            mandatory = True,
        ),
        "sanitizer": attr.string(
            doc = "The sanitizer the artifact checks a program with, or none.",
            default = "",
            values = ["", "address"],
        ),
        "statistics": attr.bool(
            doc = "Whether the runtime counts its run.",
            default = False,
        ),
        "_allowlist_function_transition": attr.label(
            default = "@bazel_tools//tools/allowlists/function_transition_allowlist",
        ),
    },
)

def _shipped_headers_impl(ctx):
    strip = ctx.attr.strip_prefix.rstrip("/") + "/"
    root = ctx.attr.root.rstrip("/") + "/"
    staged = []
    for header in ctx.files.hdrs:
        if not header.short_path.startswith(strip):
            fail("%s is not under %s" % (header.short_path, strip))
        out = ctx.actions.declare_file(root + header.short_path[len(strip):])
        ctx.actions.symlink(output = out, target_file = header)
        staged.append(out)
    return [DefaultInfo(files = depset(staged))]

shipped_headers = rule(
    implementation = _shipped_headers_impl,
    doc = """Gathers `hdrs` under a root holding only what such targets stage there.

Whoever ships the surface names it here, and a tool that reaches one of these
files can take the root around it without reaching anything this build did not
put there.""",
    attrs = {
        "hdrs": attr.label_list(
            allow_files = [".h", ".hpp"],
            doc = "The headers the surface consists of.",
            mandatory = True,
        ),
        "root": attr.string(
            doc = "Where the surface is staged, as one path segment or more.",
            mandatory = True,
        ),
        "strip_prefix": attr.string(
            doc = "Leading path the staged layout drops.",
            mandatory = True,
        ),
    },
)

_RuntimeSourcesInfo = provider(
    doc = "The files a C++ library and every library below it compile.",
    fields = {
        "sources": "depset of (translation unit, macros its own library defines for it), assembly included",
        "private_headers": "depset of headers listed among sources",
    },
)

_TRANSLATION_UNITS = ["c", "cc", "cpp", "S"]

def _runtime_sources_aspect_impl(_target, ctx):
    files = getattr(ctx.rule.files, "srcs", [])
    local_defines = tuple(getattr(ctx.rule.attr, "local_defines", []))
    below = [
        dep[_RuntimeSourcesInfo]
        for dep in getattr(ctx.rule.attr, "deps", [])
        if _RuntimeSourcesInfo in dep
    ]
    return [_RuntimeSourcesInfo(
        sources = depset(
            [(f, local_defines) for f in files if f.extension in _TRANSLATION_UNITS],
            transitive = [info.sources for info in below],
        ),
        private_headers = depset(
            [f for f in files if f.extension not in _TRANSLATION_UNITS],
            transitive = [info.private_headers for info in below],
        ),
    )]

_runtime_sources_aspect = aspect(
    implementation = _runtime_sources_aspect_impl,
    attr_aspects = ["deps"],
)

def _shipped_sources_impl(ctx):
    lib = ctx.attr.lib[0]
    sources = lib[_RuntimeSourcesInfo].sources.to_list()
    files = [f for f, _ in sources]
    context = lib[CcInfo].compilation_context
    root = ctx.attr.root.rstrip("/") + "/"

    staged = []
    for file in files + context.headers.to_list() + lib[_RuntimeSourcesInfo].private_headers.to_list():
        out = ctx.actions.declare_file(root + file.path)
        ctx.actions.symlink(output = out, target_file = file)
        staged.append(out)

    # How every source is compiled, beside the files, so that whoever compiles
    # them reads this build's statement of it rather than restating it. Each
    # line of the include list is a flag and its argument, a path relative to
    # the root; each line of the source list is a path and the macros its own
    # library defines for it alone.
    # A directory nothing was staged under is a place the build looks for
    # generated headers this library has none of, and is left out.
    staged_dirs = {".": True}
    for file in staged:
        path = file.short_path[len(root):]
        for _ in range(path.count("/")):
            path = path.rpartition("/")[0]
            staged_dirs[path] = True
    include_lines = [
        "%s %s" % (flag, d)
        for flag, dirs in [
            ("-iquote", context.quote_includes),
            ("-isystem", context.includes),
            ("-isystem", context.system_includes),
            ("-isystem", context.external_includes),
        ]
        for d in dirs.to_list()
        if d in staged_dirs
    ]
    manifests = {
        "defines.txt": context.defines.to_list(),
        "include_dirs.txt": include_lines,
        "sources.txt": [" ".join([f.path] + list(defines)) for f, defines in sources],
    }
    for name, lines in manifests.items():
        out = ctx.actions.declare_file(root + name)
        ctx.actions.write(out, "".join([line + "\n" for line in lines]))
        staged.append(out)
    return [DefaultInfo(files = depset(staged))]

shipped_sources = rule(
    implementation = _shipped_sources_impl,
    doc = """Gathers the source of `lib` and of every library below it under a root
holding them and nothing else, with how each is compiled.

A program's own compiler builds the runtime from these where it optimizes the
program together with it and cannot read the prebuilt library's bitcode, or
where it checks the program's memory with its own sanitizer, which the prebuilt
library was not compiled for. The lists beside the files are this build's own:
the translation units with the macros each one's library defines for it, the
include directories, and the macros every compile defines.""",
    attrs = {
        "lib": attr.label(
            aspects = [_runtime_sources_aspect],
            cfg = _shipped_transition,
            mandatory = True,
            providers = [CcInfo],
        ),
        "root": attr.string(
            doc = "Where the sources are staged, as one path segment or more.",
            mandatory = True,
        ),
        "statistics": attr.bool(
            doc = "Whether the runtime counts its run.",
            default = False,
        ),
        "_allowlist_function_transition": attr.label(
            default = "@bazel_tools//tools/allowlists/function_transition_allowlist",
        ),
    },
)

# The sanitizer's runtime is built as the release builds it -- by its clang,
# optimized, and not instrumented itself.
def _sanitizer_runtime_transition_impl(_settings, _attr):
    return _artifact_settings([], False, False)

_sanitizer_runtime_transition = transition(
    implementation = _sanitizer_runtime_transition_impl,
    inputs = [],
    outputs = _ARTIFACT_SETTING_NAMES,
)

def _sanitizer_runtime_impl(ctx):
    outs = []
    for lib, name in [
        (ctx.file.archive, "libclang_rt.asan.a"),
        (ctx.file.cxx_archive, "libclang_rt.asan_cxx.a"),
    ]:
        out = ctx.actions.declare_file(ctx.attr.root + "/" + name)
        ctx.actions.symlink(output = out, target_file = lib)
        outs.append(out)
    symbolizer = ctx.actions.declare_file(ctx.attr.root + "/llvm-symbolizer")
    ctx.actions.symlink(
        output = symbolizer,
        target_file = ctx.file.symbolizer,
        is_executable = True,
    )
    outs.append(symbolizer)
    return [DefaultInfo(files = depset(outs))]

sanitizer_runtime = rule(
    implementation = _sanitizer_runtime_impl,
    doc = """The address sanitizer's own runtime of the clang release that
compiles the shipped runtime, under `root`, by the names that release's driver
gives it: the code that release instruments names a check of the runtime's
version, so a program it instrumented links this runtime and no other. Beside it
is that release's symbolizer, the tool its runtime starts to name the functions
in a report, shipped as clang ships it beside clang.""",
    attrs = {
        "archive": attr.label(
            allow_single_file = True,
            cfg = _sanitizer_runtime_transition,
            doc = "The runtime proper, as an archive.",
            mandatory = True,
        ),
        "cxx_archive": attr.label(
            allow_single_file = True,
            cfg = _sanitizer_runtime_transition,
            doc = "The part replacing the C++ allocation operators.",
            mandatory = True,
        ),
        "root": attr.string(
            doc = "Where the files are staged, as one path segment or more.",
            mandatory = True,
        ),
        "symbolizer": attr.label(
            allow_single_file = True,
            cfg = _sanitizer_runtime_transition,
            doc = "The release's llvm-symbolizer.",
            mandatory = True,
        ),
        "_allowlist_function_transition": attr.label(
            default = "@bazel_tools//tools/allowlists/function_transition_allowlist",
        ),
    },
)
