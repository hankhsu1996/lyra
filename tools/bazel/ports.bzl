"""Prepare the ports of supported third-party libraries that Lyra ships.

A port is an upstream release as Lyra prepares it: the release, fetched and
changed as its recipe says, and the library manifest Lyra adds. Its identity is
the directory holding its recipe, `ports/<name>/<version>/<port_version>`, so a
port version's recipe sits apart from every other's and editing one cannot
reach another. The recipe is the directory's own files. `source.json` says
where the release is fetched from, its integrity, the directory it unpacks
into, the files the port adds and the patches to the release's own files, in
the fields a version's `source.json` has in the Bazel Central Registry, and
adds `files`, the globs naming what the port ships. Its `overlay` maps the path
of each file the port adds to that file's integrity, and the file sits at the
same path under the recipe's `overlay/`; the added files are laid on the
release before the patches run, as the registry lays an overlay. `lyra.toml` is
the manifest, and `BUILD.bazel` states the port's published digest. The `ports`
extension finds every recipe by that layout and the store takes every port it
found, so adding a port version is adding its directory. A published port
version is never changed: content with another digest than the one stated
fails the test that reads every shipped port back.
"""

load("@bazel_tools//tools/build_defs/repo:http.bzl", "http_archive")

def _ports_impl(module_ctx):
    root = module_ctx.path(Label("//:MODULE.bazel")).dirname.get_child("ports")
    hub = {}
    for name in [entry for entry in root.readdir() if entry.is_dir]:
        for version in [entry for entry in name.readdir() if entry.is_dir]:
            for port_version in [entry for entry in version.readdir() if entry.is_dir]:
                recipe = port_version.get_child("source.json")
                if not recipe.exists:
                    fail("%s states no source.json" % port_version)
                source = json.decode(module_ctx.read(recipe))
                place = "%s/%s/%s" % (name.basename, version.basename, port_version.basename)
                fetched = "port_" + place.replace("/", "_")
                if fetched in hub.values():
                    fail("two ports fetch into %s; tell their places apart" % fetched)
                overlay = source["overlay"]
                http_archive(
                    name = fetched,
                    urls = [source["url"]],
                    integrity = source["integrity"],
                    strip_prefix = source["strip_prefix"],
                    remote_file_urls = {
                        added: ["file://%s" % port_version.get_child("overlay").get_child(added)]
                        for added in overlay
                    },
                    remote_file_integrity = overlay,
                    patch_strip = source["patch_strip"],
                    patches = [Label("//ports/%s:%s" % (place, patch)) for patch in source["patches"]],
                    build_file_content = """
filegroup(
    name = "library",
    srcs = glob({files}),
    visibility = ["//visibility:public"],
)
""".format(files = json.encode(source["files"])),
                )
                hub[place] = fetched
    _port_hub(name = "lyra_ports", trees = hub)

    # Every input is a file of this repository, which the lockfile already
    # records, so the repositories made from them need no entry of their own.
    return module_ctx.extension_metadata(reproducible = True)

def _port_hub_impl(repository_ctx):
    places = sorted(repository_ctx.attr.trees.keys())
    repository_ctx.file("BUILD.bazel", "".join([
        'alias(\n    name = "%s",\n    actual = "@%s//:library",\n    visibility = ["//visibility:public"],\n)\n' % (place, repository_ctx.attr.trees[place])
        for place in places
    ]))
    repository_ctx.file("ports.bzl", "PORTS = %s\n" % json.encode([
        "//ports/%s:port" % place
        for place in places
    ]))

_port_hub = repository_rule(
    implementation = _port_hub_impl,
    doc = """Names each port's fetched tree by its recipe's place,
`<name>/<version>/<port_version>`, and lists every port as `PORTS` in
`ports.bzl`.""",
    attrs = {"trees": attr.string_dict(doc = "Each recipe's place, to the repository fetching it.")},
)

ports = module_extension(
    implementation = _ports_impl,
    doc = "Fetches every port under `ports/` as its `source.json` says.",
)

PortInfo = provider(
    doc = "A port's identity, its prepared tree's files and its published digest.",
    fields = {
        "name": "the library's name",
        "version": "the upstream release",
        "port_version": "the revision of Lyra's preparation of that release",
        "files": "list of (path within the tree, File)",
        "digest": "the digest the content was published with",
    },
)

def _port_impl(ctx):
    parts = ctx.label.package.split("/")
    if len(parts) != 4 or parts[0] != "ports":
        fail("a port lives at ports/<name>/<version>/<port_version>, not " + ctx.label.package)
    files = []
    for f in ctx.files.tree:
        root = f.owner.workspace_root
        if not root:
            fail("%s is not part of a fetched release" % f.path)
        files.append((f.path[len(root) + 1:], f))
    files.append(("lyra.toml", ctx.file.manifest))
    return [PortInfo(
        name = parts[1],
        version = parts[2],
        port_version = parts[3],
        files = files,
        digest = ctx.attr.digest,
    )]

_port = rule(
    implementation = _port_impl,
    doc = "A port of the release `tree` holds, compiled as `manifest` says.",
    attrs = {
        "digest": attr.string(
            doc = "The digest the prepared content was published with.",
            mandatory = True,
        ),
        "manifest": attr.label(
            allow_single_file = True,
            doc = "The prepared library's `lyra.toml`.",
            mandatory = True,
        ),
        "tree": attr.label(
            doc = "The prepared release's files the port ships.",
            mandatory = True,
        ),
    },
)

def port(name, digest):
    """States the port whose recipe is this package, published as `digest`.

    Its manifest is the package's `lyra.toml`, and its tree the one the `ports`
    extension fetched for the package's place.

    Args:
      name: The port's target, `port`, which the store names.
      digest: The digest the prepared content was published with.
    """
    _port(
        name = name,
        digest = digest,
        manifest = "lyra.toml",
        tree = "@lyra_ports//:" + native.package_name().removeprefix("ports/"),
        visibility = ["//:__pkg__"],
    )

def _quoted(text):
    return '"%s"' % text.replace("\\", "\\\\").replace('"', '\\"')

def _port_store_impl(ctx):
    staged = []
    for target in ctx.attr.ports:
        info = target[PortInfo]
        base = "%s/%s/%s/%s/" % (ctx.attr.root, info.name, info.version, info.port_version)
        for relative, f in info.files:
            out = ctx.actions.declare_file(base + relative)
            ctx.actions.symlink(output = out, target_file = f)
            staged.append(out)
        metadata = ctx.actions.declare_file(base + "port.toml")
        ctx.actions.write(
            output = metadata,
            content = "name = %s\nversion = %s\nport_version = %s\ndigest = %s\n" % (
                _quoted(info.name),
                _quoted(info.version),
                info.port_version,
                _quoted(info.digest),
            ),
        )
        staged.append(metadata)
    return [DefaultInfo(files = depset(staged), runfiles = ctx.runfiles(files = staged))]

port_store = rule(
    implementation = _port_store_impl,
    doc = """Stages `ports` as a store, each at `<root>/<name>/<version>/<port_version>/`
with its metadata at its root, in a directory holding nothing else. The metadata
states the digest each port was published with; a test reads every port back
against it, so content that has drifted from it fails before it ships.""",
    attrs = {
        "ports": attr.label_list(
            doc = "Every port version Lyra ships; one published is never removed.",
            providers = [PortInfo],
        ),
        "root": attr.string(
            doc = "Where the store is staged.",
            mandatory = True,
        ),
    },
)
