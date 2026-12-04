#pragma once

#include <cstddef>

namespace lyra::test {

// How many compiles this run may keep going at once: as many as its target
// reserves cores for, which the target states to it. A test hands a build no
// other width but one, and runs no other count of builds side by side, since
// a machine running other tests beside it is not the test's own. A target
// stating none fails the run rather than leaving the test to claim cores
// nothing reserved.
auto CompilesAtOnce() -> std::size_t;

}  // namespace lyra::test
