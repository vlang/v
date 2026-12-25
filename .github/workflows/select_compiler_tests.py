#!/usr/bin/env python3
"""Print the tests of the compiler suite that a pull request needs, one path per line.

That is all of vlib/v/, except for a change of only sources that `-d ownership` selects
(vlib/v/types/*_d_ownership.v). The compiler that most tests use does not contain them, and
GitHub jobs skip the ownership and autofree tests, which autofree_ci.yml runs instead. Such a
change needs only the tests that use one of these modes next to others, and the changed tests.
Run it in a checkout of the merge commit of the pull request, with its first parent.
"""
import re
import subprocess

SUITE = "vlib/v/"
TEST = re.compile(r"_test(?:\.\w+)*\.v$")
OWNERSHIP_SOURCE = re.compile(r"vlib/v/types/\w+_d_ownership\.v$")
OWNERSHIP_USE = r"-autofree|-ownership|-d ownership|'ownership'|_OWNERSHIP"


def git(*args):
    return subprocess.run(["git", *args], check=True, capture_output=True, text=True).stdout.splitlines()


def select(changed, ownership_users, existing):
    """Return the tests for the `changed` paths."""
    sources = [path for path in changed
               if not TEST.search(path) and "/testdata/" not in path and not path.endswith(".md")]
    # A changed fixture can belong to any test of its folder.
    fixtures = any("/testdata/" in path for path in changed)
    if not sources or fixtures or not all(OWNERSHIP_SOURCE.match(path) for path in sources):
        return [SUITE]
    tests = {path for path in changed if path.startswith(SUITE)} | set(ownership_users)
    return sorted(path for path in tests if TEST.search(path) and path in existing)


def main():
    changed = git("diff", "--name-only", "--no-renames", "HEAD^1", "HEAD")
    users = git("grep", "-l", "-E", "-e", OWNERSHIP_USE, "--", "vlib/v/*_test.v", "vlib/v/*_test.*.v")
    # `v test` ignores other kinds of tests in folders, but rejects them as arguments.
    users = [path for path in users if path.endswith(("_test.v", "_test.c.v"))]
    print("\n".join(select(changed, users, set(git("ls-files", SUITE)))))


if __name__ == "__main__":
    main()
