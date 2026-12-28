"""Rule for writing down the commit a binary is built at."""

def _source_commit_impl(ctx):
    output = ctx.actions.declare_file(ctx.label.name + ".cpp")
    status = [ctx.info_file] if ctx.attr.recorded else []
    ctx.actions.run_shell(
        outputs = [output],
        inputs = status,
        command = """
set -e
commit=std::nullopt
while read -r key value; do
  if [ "$key" = STABLE_LYRA_COMMIT ]; then commit="\\"$value\\""; fi
done < {status}
exec > {output}
printf '#include "lyra/cli/source_commit.hpp"\\n\\n'
printf '#include <optional>\\n#include <string_view>\\n\\nnamespace lyra::cli {{\\n\\n'
printf 'auto SourceCommit() -> std::optional<std::string_view> {{\\n'
printf '  return %s;\\n}}\\n\\n}}  // namespace lyra::cli\\n' "$commit"
""".format(
            output = output.path,
            status = status[0].path if status else "/dev/null",
        ),
    )
    return [DefaultInfo(files = depset([output]))]

# The definition of `lyra::cli::SourceCommit`: the commit the checkout is at
# where `recorded`, and none otherwise. One that records it is written again at
# every commit, and what links it is linked again.
source_commit = rule(
    implementation = _source_commit_impl,
    attrs = {"recorded": attr.bool(mandatory = True)},
)
