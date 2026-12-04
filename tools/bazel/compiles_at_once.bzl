"""A test that keeps several compiles going at once, and reserves a core for each.

Bazel reserves one core for a test unless the test says otherwise, and runs as
many tests side by side as it has cores. A test that keeps several compiles
going without saying so takes cores Bazel has handed to the tests beside it,
and every one of them then runs slower than its own work, until the slowest
runs out of time. So the count is stated once, and becomes both the tag that
reserves the cores and what the test reads it from, `LYRA_COMPILES_AT_ONCE`;
the two cannot differ, and a test reading no count fails rather than guessing.
"""

load("@rules_cc//cc:cc_test.bzl", "cc_test")

def parallel_cc_test(name, compiles_at_once, **kwargs):
    """A `cc_test` told how many compiles it may keep going at once.

    Args:
      name: the target's name.
      compiles_at_once: how many compiles the test keeps going at once, which
        is how many cores it reserves.
      **kwargs: everything else `cc_test` takes.
    """
    env = dict(kwargs.pop("env", {}))
    env["LYRA_COMPILES_AT_ONCE"] = str(compiles_at_once)
    cc_test(
        name = name,
        env = env,
        tags = kwargs.pop("tags", []) + ["cpu:%d" % compiles_at_once],
        **kwargs
    )
