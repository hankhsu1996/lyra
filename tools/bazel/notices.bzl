"""The notices each artifact Lyra ships carries for the work of others it holds.

Three steps, each stated once. What an artifact is made of is found by
following, from the artifact's own targets, the edges that put code or files
into it, what the C++ toolchain puts in among them, and never read from
a list: each component is a fetched repository, or a package of this one. What
a component is -- its name, its license, where it is published and the files
its notices are in -- is stated once, by a `license` naming it, or by a
`no_code` saying why it puts nothing into an artifact that would carry a
notice. `notices` then writes one artifact's text: the notices of every
component it holds, in the order of their names, and it stops the build at a
component nothing describes.

Every component an artifact holds contributes its notices, whether the artifact
holds it as machine code or as source. A notice is never wrong to carry, and
leaving one out would rest on reading an exception in its license, which is a
judgement no build step should make.
"""

LicenseInfo = provider(
    doc = "What one component of Lyra's artifacts is, and the notices a copy of it carries.",
    fields = {
        "covers": "the components described: '@<canonical repository name>', or " +
                  "'//<package>' of this repository, '//' standing for every " +
                  "package of it outside //third_party that no other " +
                  "description names",
        "package_name": "the work's name; None for a component that puts " +
                        "nothing into an artifact",
        "license_kind": "the license, as an SPDX expression",
        "package_url": "where the work is published, or None",
        "texts": "list of File: the notices, in order",
    },
)

def _license_impl(ctx):
    return [LicenseInfo(
        covers = ctx.attr.covers,
        package_name = ctx.attr.package_name,
        license_kind = ctx.attr.license_kind,
        package_url = ctx.attr.package_url or None,
        texts = ctx.files.texts,
    )]

license = rule(
    implementation = _license_impl,
    doc = "A component that puts code into an artifact, and the notices a copy of it carries.",
    attrs = {
        "covers": attr.string_list(
            doc = "The components this describes, as `LicenseInfo.covers` spells them.",
            mandatory = True,
        ),
        "license_kind": attr.string(
            doc = "The license, as an SPDX expression; `NOASSERTION` where its " +
                  "terms are not established.",
            mandatory = True,
        ),
        "package_name": attr.string(
            doc = "The work's name, as its authors publish it.",
            mandatory = True,
        ),
        "package_url": attr.string(
            doc = "Where the work is published, apart from any one release.",
        ),
        "texts": attr.label_list(
            allow_files = True,
            allow_empty = False,
            doc = "The files the notices are in, in the order a reader takes them.",
            mandatory = True,
        ),
    },
)

def _no_code_impl(ctx):
    return [LicenseInfo(
        covers = ctx.attr.covers,
        package_name = None,
        license_kind = None,
        package_url = None,
        texts = [],
    )]

no_code = rule(
    implementation = _no_code_impl,
    doc = "A component an artifact's targets reach that puts nothing into it a notice is for.",
    attrs = {
        "covers": attr.string_list(
            doc = "The components this describes, as `LicenseInfo.covers` spells them.",
            mandatory = True,
        ),
        "reason": attr.string(
            doc = "What the component is to the artifact, which is why it carries no notice.",
            mandatory = True,
        ),
    },
)

_DescriptionsInfo = provider(
    doc = "Every component's description, by the component it covers.",
    fields = {"by_component": "dict of component to struct(label, info)"},
)

def _descriptions_impl(ctx):
    by_component = {}
    for entry in ctx.attr.entries:
        for component in entry[LicenseInfo].covers:
            if component in by_component:
                fail("%s is described by both %s and %s" % (
                    component,
                    by_component[component].label,
                    entry.label,
                ))
            by_component[component] = struct(
                label = entry.label,
                info = entry[LicenseInfo],
            )
    return [_DescriptionsInfo(by_component = by_component)]

descriptions = rule(
    implementation = _descriptions_impl,
    doc = "The one table of what every component of Lyra's artifacts is.",
    attrs = {
        "entries": attr.label_list(
            doc = "Every `license` and `no_code`.",
            providers = [LicenseInfo],
        ),
    },
)

_HeldInfo = provider(
    doc = "The components a target puts into whatever holds it.",
    fields = {"components": "depset of components, as `LicenseInfo.covers` spells them"},
)

# The edges along which a target puts code or files into what holds it: what it
# compiles and links, what it ships beside itself, what a rule staging a
# shipped artifact stages, and what the C++ toolchain puts into whatever it
# compiles or links -- its C++ library, and through its configuration's
# arguments the C library's start files and the headers every compile reads. A
# build tool reached through any other edge runs while the artifact is made and
# is no part of it, and a store of ports holds releases that each carry their
# own notices.
_EDGES = [
    "actual",
    "archive",
    "args",
    "cxx_archive",
    "data",
    "deps",
    "hdrs",
    "implementation_deps",
    "lib",
    "src",
    "srcs",
    "static_runtime_lib",
    "symbolizer",
    "textual_hdrs",
    "toolchain_config",
]

_CC_TOOLCHAIN = "@bazel_tools//tools/cpp:toolchain_type"

def _component_of(label):
    if label.repo_name:
        return "@" + label.repo_name
    return "//" + label.package

def _held_aspect_impl(target, ctx):
    direct = [_component_of(target.label)]
    transitive = []
    for edge in _EDGES:
        value = getattr(ctx.rule.attr, edge, None)
        if value == None:
            continue
        for dep in (value if type(value) == "list" else [value]):
            if type(dep) != "Target":
                continue
            if _HeldInfo in dep:
                transitive.append(dep[_HeldInfo].components)
            else:
                direct.append(_component_of(dep.label))
    if _CC_TOOLCHAIN in ctx.rule.toolchains:
        toolchain = ctx.rule.toolchains[_CC_TOOLCHAIN]
        if _HeldInfo in toolchain:
            transitive.append(toolchain[_HeldInfo].components)
    return [_HeldInfo(components = depset(direct, transitive = transitive))]

_held_aspect = aspect(
    implementation = _held_aspect_impl,
    doc = "Gathers the components a target puts into whatever holds it.",
    attr_aspects = _EDGES,
    toolchains_aspects = [_CC_TOOLCHAIN],
)

# Writes each argument's notices in turn: a heading opens a component, with a
# blank line between components, and each text follows its heading or the text
# before it after a blank line, ending with a newline whether or not its file
# does.
_WRITE = """set -eu
out="$1"
shift
: > "$out"
components=0
texts=0
for item in "$@"; do
  case "$item" in
    heading=*)
      if [ "$components" -gt 0 ]; then printf '\\n' >> "$out"; fi
      components=$((components + 1))
      texts=0
      printf '%s\\n\\n' "${item#heading=}" >> "$out"
      ;;
    text=*)
      if [ "$texts" -gt 0 ]; then printf '\\n' >> "$out"; fi
      texts=$((texts + 1))
      cat "${item#text=}" >> "$out"
      if [ -n "$(tail -c 1 "${item#text=}")" ]; then printf '\\n' >> "$out"; fi
      ;;
  esac
done
"""

# The description covering `component`: its own, or for a package of this
# repository that has none, Lyra's, except under //third_party, which holds
# others' work and is described package by package.
def _description_of(by_component, component):
    entry = by_component.get(component)
    if entry != None:
        return entry
    if component.startswith("//") and not component.startswith("//third_party/"):
        return by_component.get("//")
    return None

def _heading_of(info):
    heading = "%s (%s)" % (info.package_name, info.license_kind)
    if info.package_url:
        heading += ", " + info.package_url
    return heading

def _notices_impl(ctx):
    by_component = ctx.attr._descriptions[_DescriptionsInfo].by_component
    held = depset(transitive = [t[_HeldInfo].components for t in ctx.attr.of]).to_list()
    described = {}
    undescribed = []
    for component in held:
        entry = _description_of(by_component, component)
        if entry == None:
            undescribed.append(component)
            continue
        described[str(entry.label)] = entry.info
    if undescribed:
        fail(("%s holds %s, which nothing describes: say what each is, its " +
              "license and the files its notices are in, with a `license` in " +
              "//third_party/licenses, or why it puts nothing into an " +
              "artifact, with a `no_code` there") % (
            ctx.label,
            ", ".join(sorted(undescribed)),
        ))
    arguments = ctx.actions.args()
    arguments.add(ctx.outputs.out)
    texts = []
    carried = [info for info in described.values() if info.texts]
    for info in sorted(carried, key = lambda info: info.package_name.lower()):
        arguments.add("heading=" + _heading_of(info))
        for text in info.texts:
            arguments.add(text, format = "text=%s")
            texts.append(text)
    ctx.actions.run_shell(
        outputs = [ctx.outputs.out],
        inputs = texts,
        command = _WRITE,
        arguments = [arguments],
        mnemonic = "Notices",
        progress_message = "Writing the notices %{label} carries",
    )
    return [DefaultInfo(
        files = depset([ctx.outputs.out]),
        runfiles = ctx.runfiles(files = [ctx.outputs.out]),
    )]

notices = rule(
    implementation = _notices_impl,
    doc = """The notices of every component the targets `of` hold, written to `out`.

The targets are the artifact: everything they compile, link, ship beside
themselves or stage is part of it. A component nothing in
//third_party/licenses describes fails the build, naming it.""",
    attrs = {
        "of": attr.label_list(
            aspects = [_held_aspect],
            doc = "The targets the artifact is made of.",
            mandatory = True,
        ),
        "out": attr.output(
            doc = "The file the notices are written to.",
            mandatory = True,
        ),
        "_descriptions": attr.label(
            default = "//third_party/licenses",
            providers = [_DescriptionsInfo],
        ),
    },
)
