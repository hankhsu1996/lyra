"""Read each C++ file with the clang-tidy of the release that compiles it.

Every source and every header is read on its own, as it is compiled. A header is
read as well with each source that includes it, since what a template does is
known only where it is used. What a tree costs to read is then mostly each
file's own, because the static analyzer follows only what the file read defines
and no library's headers are looked into.

Each file is an action, so it is read again only when it, a header it reaches,
how it is compiled or `.clang-tidy` has changed, and the build shares the work
out as it does a compile's. A report that finds something is still a report
made: the action fails only for a file that does not compile. What a finding
means is `tools/tidy/tidy.py`'s to say, which is also how to run this.
"""

load("@rules_cc//cc:action_names.bzl", "CPP_COMPILE_ACTION_NAME")
load("@rules_cc//cc:find_cc_toolchain.bzl", "find_cc_toolchain", "use_cc_toolchain")
load("@rules_cc//cc/common:cc_common.bzl", "cc_common")
load("@rules_cc//cc/common:cc_info.bzl", "CcInfo")

# What each kind of file is compiled as.
_LANGUAGES = {
    "cpp": "c++",
    "hpp": "c++-header",
}

# The static analyzer follows each function's paths, and at its default depth
# takes minutes over a source that calls many small functions, against seconds
# for every other check together. Its shallow mode looks into fewer of them.
_ANALYZER_FLAGS = ["-Xclang", "-analyzer-config", "-Xclang", "mode=shallow"]

def _tidy_reports_impl(target, ctx):
    if CcInfo not in target or target.label.workspace_name:
        return []
    files = [
        f
        for f in getattr(ctx.rule.files, "srcs", []) + getattr(ctx.rule.files, "hdrs", [])
        if f.is_source and f.extension in _LANGUAGES
    ]

    toolchain = find_cc_toolchain(ctx)
    features = cc_common.configure_features(
        ctx = ctx,
        cc_toolchain = toolchain,
        requested_features = ctx.features,
        unsupported_features = ctx.disabled_features,
    )
    context = target[CcInfo].compilation_context

    # Every library reaches Lyra's headers as system headers, in which
    # clang-tidy finds nothing. Named as a project's own, they are read with the
    # source including them, and the headers of the C++ library and of every
    # dependency still are not.
    system_includes = context.system_includes.to_list()
    own_includes = [d for d in system_includes if d in ["include", ctx.bin_dir.path + "/include"]]
    copts = [ctx.expand_make_variables("copts", c, {}) for c in getattr(ctx.rule.attr, "copts", [])]
    flags = cc_common.get_memory_inefficient_command_line(
        feature_configuration = features,
        action_name = CPP_COMPILE_ACTION_NAME,
        variables = cc_common.create_compile_variables(
            feature_configuration = features,
            cc_toolchain = toolchain,
            user_compile_flags = ctx.fragments.cpp.copts + ctx.fragments.cpp.cxxopts + copts,
            include_directories = depset(own_includes, transitive = [context.includes]),
            quote_include_directories = context.quote_includes,
            system_include_directories = depset(
                [d for d in system_includes if d not in own_includes],
                transitive = [context.external_includes],
            ),
            framework_include_directories = context.framework_includes,
            preprocessor_defines = depset(transitive = [
                context.defines,
                context.local_defines,
            ]),
        ),
    )

    reports = []
    for file in files:
        report = ctx.actions.declare_file("%s.tidy/%s.yaml" % (ctx.label.name, file.short_path))
        arguments = ctx.actions.args()
        arguments.add(report)
        arguments.add(ctx.executable._clang_tidy)
        arguments.add("--quiet")
        arguments.add(ctx.file._config, format = "--config-file=%s")
        arguments.add("--header-filter=(^|/)(include/lyra|tests|conformance)/")
        arguments.add(report, format = "--export-fixes=%s")
        arguments.add(file)
        arguments.add("--")
        arguments.add_all(flags)
        arguments.add_all(_ANALYZER_FLAGS)
        arguments.add("-x", _LANGUAGES[file.extension])

        # clang-tidy writes no report where it finds nothing, and prints what it
        # finds as well, which is worth reading only where it failed.
        ctx.actions.run_shell(
            command = 'touch "$1"; shift; said=$("$@" 2>&1) || { echo "$said"; exit 1; }',
            arguments = [arguments],
            inputs = depset(
                [file, ctx.file._config],
                transitive = [context.headers, toolchain.all_files],
            ),
            tools = [ctx.executable._clang_tidy],
            outputs = [report],
            mnemonic = "ClangTidy",
            progress_message = "Reading %s with clang-tidy" % file.short_path,
        )
        reports.append(report)
    return [OutputGroupInfo(tidy_reports = depset(reports))]

tidy_reports = aspect(
    implementation = _tidy_reports_impl,
    doc = "Writes what clang-tidy finds in each C++ file of a target.",
    attrs = {
        "_clang_tidy": attr.label(
            cfg = "exec",
            default = "@llvm-project//clang-tools-extra/clang-tidy",
            executable = True,
        ),
        "_config": attr.label(
            allow_single_file = True,
            default = "//:.clang-tidy",
        ),
    },
    fragments = ["cpp"],
    toolchains = use_cc_toolchain(),
)
