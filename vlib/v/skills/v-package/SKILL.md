---
name: v-package
description: "Manage V packages: install, lock, update, search, remove, vendor, link modules."
license: MIT
---

# V packages with vpm

Use this when adding dependencies, resolving a missing package, or working with
`v install`, `v update`, `v search` or `v link`. For building and testing, see
`v-workflow`; for language rules, see `v-lang`.

Invoke package commands as `v <subcommand>`, such as `v install <module>`.
The frontend dispatches these commands to the `vpm` tool; `v pm` is not a package
subcommand.

```bash
v install <module>   # install a package
v update             # update the installed packages
v outdated           # which installed packages have a newer version
v audit              # which installed packages match a security advisory
v attest <module>    # sign an installed module's content hash
v list               # what is installed
v remove <module>    # remove a package
v show <module>      # information about a package
v search <keyword>   # search the vpm servers
v why <module>       # why a module is in the dependency graph
v link               # symlink the current project into the modules directory
v unlink             # remove that symlink
v upgrade            # upgrade all outdated modules
v vendor             # copy the installed dependency graph into vendor/
v registry serve     # serve a local vpm registry
```

## Where modules go

`$VMODULES` overrides the default module directory. Unix root defaults to
`/var/lib/v/vmodules`. Other users default to `~/.vmodules` with an existing home
or `.vmodules` under `os.vtmp_dir()` otherwise. A module is stored under its name
with `.` replaced by the path separator, so `prantlf.json` becomes
`~/.vmodules/prantlf/json`. `v install --local` installs into the project's own
root instead, the folder holding its `v.mod`, so the project gets checkouts of its
own rather than sharing the global ones.

## Installing

`v install <module>` installs a package into the modules directory. It does not
add the package to the project's `v.mod`; add the dependency there explicitly.
Run `v install` without package arguments from the project directory to install
the dependencies already declared in `v.mod`.

A dependency in `v.mod` can carry a version range, as in `vsl@^0.1.47`, or an
exact Git ref, as in `vsl@v0.1.50`. A bare name follows the default branch.

Git packages include their file contents in the initial clone, so checkout can
complete without a second network request for missing file blobs. Submodules are
installed recursively.

## Locking

A project install, `v install` without package names, records what it resolved
in `v.mod.lock` next to `v.mod`; commit that file. Later installs reuse the locked
commits. `v install --locked` fails instead of resolving anything differently from
the lock, which is the check to run in CI; `--frozen` also never writes the file.
The lockfile also records a SHA256 of each module's content; an install refuses a
checkout that no longer matches it (`v install -f` replaces it).
`v update` and `v remove` rewrite the entries of the packages they touch.
`v install <module>` with a package name installs globally and records nothing,
unless `--local` is given: that installs into the project and records it in its
lockfile.

## Workspaces

A root `v.mod` can declare members, and a member shares the root's install and
lockfile:

```v ignore
Module {
	name: 'root'
	workspaces: ['packages/*', 'tools']
}
```

Patterns are globs: missing directories are ignored, duplicates collapse, and
the root is never its own member. From a member directory, `v install` without
package names resolves to the workspace root, so every member uses one
`v.mod.lock`; `v outdated` reports the root and every member together; and
`dependency_overrides` merge, with the root winning a conflict. Imports also
prefer a declared member over an installed copy of the same module name.

## Removing

`v remove <module>` refuses two cases rather than guessing: a module outside the
modules directory, and one that was not installed by vpm. For a linked module the
answer is `v unlink` first. If a package is missing, `v remove` continues with
the remaining packages and exits with status 1.

## Linking a local module

`v link` symlinks the current project into the modules directory, so a change
there is seen without reinstalling. `v unlink` removes the symlink.

## Resource Routing

- `references/SUBCOMMANDS.md` - Read when a subcommand is missing, ignored, or
  behaves differently from this summary.

## Quick Reference

```bash
v install <module>
v update
v outdated
v audit
v list
v remove <module>
v show <module>
v search <keyword>
v why <module>
v link
v unlink
v upgrade
v install --locked
v vendor
v registry serve
```
