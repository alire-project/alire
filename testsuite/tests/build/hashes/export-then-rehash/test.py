"""
Verify that exporting the build environment during a run does not alter the
build hashes of shared dependencies computed later in the same run.

A crate that appends a crate-relative path to a variable (as vss_text does with
LD_LIBRARY_PATH) is the sensitive case: if the exported value is taken as the
base for the next hash computation, the hash input changes, a second shared
build dir is created, and the later checked export fails with conflicting
<CRATE>_ALIRE_PREFIX values (#2136).

`alr test` on a crate without lockfile exercises this: the workspace update
exports the build environment, and the build that follows recomputes hashes.
"""

import os

from drivers import builds
from drivers.alr import alr_lockfile, alr_with, init_local_crate, run_alr


def check_stable(dirs=None):
    """
    Ensure there is a single shared build per crate (find_dir raises
    otherwise), that no absolute path leaked into the hash inputs, and that
    builds are those previously seen, if any.
    """
    result = {}
    for crate in ("envpath", "envuser"):
        build_dir = builds.find_dir(crate)
        assert build_dir.replace("/", os.sep) not in builds.hash_input(crate), \
            f"Absolute build path leaked into hash inputs of {crate}"
        assert dirs is None or dirs[crate] == build_dir, \
            f"Build dir of {crate} changed"
        result[crate] = build_dir
    return result


init_local_crate("xxx", with_test=True)

# The tests crate depends on the shared crates, and has no lockfile yet
os.chdir("tests")
alr_with("envuser")
os.remove(alr_lockfile())
os.chdir("..")

run_alr("test", "--build-only")
dirs = check_stable()
assert "environment:ENVPATH_LIB=" in builds.hash_input("envpath")

# Subsequent runs must keep the same builds
run_alr("test", "--build-only")
check_stable(dirs)

os.chdir("tests")
run_alr("build", "--stop-after=generation")
run_alr("clean")
check_stable(dirs)

print("SUCCESS")
