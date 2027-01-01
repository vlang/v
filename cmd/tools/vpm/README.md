# V package manager

Install a package from VPM with:

```sh
v install ui
```

Run `v install --help` or `v help install` to see installation options such as `--once` and `--git`.

The [`cli` module](https://github.com/vlang/cli) moved out of the standard library.
If the compiler cannot resolve `import cli`, it suggests running `v install cli`.
Existing programs can keep their imports.

Trailing slashes on repository URLs do not change the inferred module name.
In an HTTP or HTTPS repository URL, the `@` after a username belongs to the URL.
Append a version after the repository path, as in `https://user@git.example.test/team/pkg@v1.2.3`.
If installing a module would discard local Git work, VPM preserves that checkout,
continues with the remaining modules and reports failure.
`v install --hg` recognizes a clean Mercurial checkout from the same source.
Even with `--force`, it refuses to replace uncommitted changes, shelves or unpublished commits.

When `v install` encounters a malformed project manifest, it prints the
manifest path and the parser error without requiring `-v`.
If a registered package has a `v.mod` that V cannot parse, VPM reports the error
and skips that release. Check that your V version supports the fields in the manifest.
Registered packages without a `v.mod` still install with a warning.

`v install -v` reports each candidate module's dependency count and list when it has
dependencies. The resolver can report a module more than once while backtracking.

Git packages include their file contents in the initial clone, so checkout can complete
without a second network request for missing file blobs. Submodules are installed recursively.

Git installs use shallow clones. Branch updates follow their configured upstream using a
fast-forward pull; detached tag or lockfile checkouts outside constrained projects follow the
origin's default branch. Updates refuse uncommitted changes or unpublished local commits.
Exact project refs stay pinned along with their lockfile entries.

Git updates skip the registry download counter when the revision is unchanged.
A counter failure does not fail an install or update. Use `-v` to see the warning.

## Precompiled native assets

A module can declare host-specific native libraries in `vpm-binaries.json`:

```json
{
  "version": 1,
  "targets": {
    "macos-arm64": [{
      "path": "libexample.a",
      "url": "https://github.com/owner/example/releases/download/v1.0.0/libexample-arm64.a",
      "sha256": "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
    }]
  }
}
```

Targets use V OS and architecture names, such as `macos-arm64`, `macos-amd64`,
`linux-amd64` and `windows-amd64`. VPM selects the host running the installer;
this does not select assets for a cross-compilation target. Hosts without an entry
retain the module's ordinary source/system-library behavior.

`v install` verifies every selected file's SHA256 before replacing an installed
module. `v update` refreshes assets with the source revision. Repeated installs
verify and reuse intact local assets, and repair missing or corrupt files.
Git updates restore the previous source revision if native asset preparation fails.
Removing the manifest or the host's target removes the previous managed payload,
including when restoring an older locked revision. Cached files are copied through
fresh staging directories, without following symlinks in the checkout or copying
unlisted cache entries.
Downloads require HTTPS, with loopback HTTP permitted for local development.
Paths must be relative and are confined to the module's `.vpm-binaries/` directory;
VPM does not extract archives or execute package scripts. Use link flags such as
`#flag @VMODROOT/.vpm-binaries/libexample.a` and keep public headers in the source
repository. Include required license notices and use immutable release URLs.

The pinned manifest participates in project lockfile content hashes. Its derived,
host-specific `.vpm-binaries/` directory is reserved for VPM and excluded from those
hashes and local Git status. Asset bytes are checked against the manifest separately.
This supports native libraries and other binary inputs, not precompiled V compiler
objects: V bindings still compile against the application's V version and GC mode.


## Semantic version ranges

Explicit ranges select semantic-version Git tags satisfying the whole dependency graph:

```sh
v install 'vsl@^0.1.47'
v install 'nedpals.args@>=0.4.0 <0.6.0'
v install 'markdown@*'
```

The same dependency strings can appear in `v.mod`. Ranges support the syntax
provided by `semver`, including caret, tilde, comparators, wildcards, hyphen
ranges and `||`. Tags may have an optional lowercase `v` prefix. Non-version
tags are ignored; prereleases require a matching prerelease constraint.
Version components must fit the `int` fields of `semver.Version`.
If no tag satisfies the range, installation fails.

Exact Git refs such as `@v1.2.3`, `@v1.2.3-rc.x`, `@1.2.3+build.x`, or `@topic.x`
keep their existing meaning. An implicit `x` or `X` wildcard must occur in the numeric
version core, as in `1.x` or `1.2.X`, rather than a prerelease or build identifier.
A bare module name continues to install its default branch.

Project installs record the original range in `v.mod.lock` together with the
selected tag and commit. An unchanged range reuses the locked commit, including
with `--locked`, even when newer tags exist. A changed range is resolved again;
`--locked` rejects changes or a locked tag outside the constraint.

Requirements for the same repository are solved together. VPM tries higher matching tags first,
then backtracks to older releases when their dependencies conflict. A bare requirement can share
another dependency's tagged selection or exact Git ref, regardless of requirement order.
Bare-only installs still use the default branch, and exact Git refs remain pins.
Repository URL aliases share one selection; different repositories cannot
replace each other at the same normalized installation path. Candidate checkouts are staged in
temporary directories, and the complete graph is resolved before any installed checkout changes.
An unsatisfiable graph reports both requirement chains and leaves installed modules and the project
lockfile untouched.

The lockfile is preferred before newer releases. `--locked` restricts resolution to recorded
commits; `--frozen` also prevents writing the lockfile.
Complete project resolution drops lock entries for dependencies no longer reachable.
The lockfile format remains version 1, with an optional package-content SHA256 hash.
Independent clones exclude VCS metadata and hash relative paths, file bytes and symlink targets.
Hash mismatches stop locked installation before any installed checkout changes.
An installed checkout at the locked revision has to match the hash too, including files that Git
ignores. Otherwise `v install` fails without changing the lockfile, and `v install -f` in the
project directory replaces the checkout with the locked content.

## Updating constrained projects

In a project using ranges, `v update` resolves the complete dependency graph again inside its
existing constraints, then installs the selected releases and refreshes the lockfile. It does
not move a range installation to the repository's default branch. A targeted update prefers
other locked releases, but can adjust them when the updated package changes its dependencies.
Checkouts with local Git changes or unpublished commits are still protected.

```sh
v update
v update -p vsl
v update -p vsl --precise v0.1.45
v update --latest
```

`--precise` selects one package version or commit and fails if it violates any requirement.
Numeric versions can match a tag with the optional `v` prefix.
Targeted updates accept any direct repository alias, including one listed only in
`dev_dependencies`. Aliases of the same repository share the targeted selection, and
`--precise` must still satisfy every regular and development requirement on that repository.
`--latest` widens selected direct dependencies to the newest resolvable stable release, writes
caret constraints back to every selected direct requirement in `v.mod`, including URL aliases,
and records them in the lockfile. Transitive requirements still
apply. Rewriting `v.mod` retains its fields but uses the manifest encoder's formatting.
These options require a project. Projects without ranges retain branch-based update behavior.
`--dry-run` resolves and reports proposed versions without changing installed checkouts,
`v.mod`, or `v.mod.lock`. For branch updates it reads the origin HEAD without fetching into
the installed repository. Both SHA-1 and SHA-256 Git object IDs are supported.

## Inspecting versions and requirements

`v why PACKAGE` shows the constraints declared by each parent and the installed version.
Unversioned trees retain their existing display. `v mod graph` prints one flat edge per dependency,
including versions and constraints, and marks missing packages. `v mod graph --imports`
shows the source import tree instead, with nested imports indented and modules shown once.
These commands work offline:

```text
myapp -> vsl@v0.1.47 (requires ^0.1.47)
```

For projects using ranges, `v outdated` prints these columns for installed dependencies:

- **Current**: the installed tag or locked revision.
- **Upgradable**: the newest tag admitted by the currently installed graph's requirements.
- **Resolvable**: the version selected when the complete graph is resolved again, including the
  candidate releases' own dependency manifests.
- **Latest**: the newest stable semantic-version tag, ignoring project constraints.

`-` means no tagged version is available. Unlike `Current`, the other columns inspect remote
release tags; `Resolvable` also reads candidate manifests. This command changes neither installed
checkouts nor the lockfile. Outside constrained projects, `v outdated` uses the same columns
but omits Git branches that are ahead of their upstream with no missing commits.
In this case, `Resolvable` considers direct root requirements when available.

For Git checkouts, `v upgrade` selects modules with upstream commits missing locally.
Local commits alone do not trigger an upgrade.

## Auditing installed modules

`v audit` matches installed module versions against a JSON advisory feed. It lists
modules with unknown versions as unchecked and prints one line per advisory match.
It exits with status 1 if any advisory matches, the feed cannot be loaded or parsed,
or a requested module is missing. Otherwise it exits with status 0.

```sh
v audit                      # installed modules with known versions
v audit vsl markdown         # only these modules
v audit --advisories advisories.json
```

Each entry names a module and a semantic-version range:

```json
[{"id": "V-2026-0001", "module": "vsl", "affected": ">=0.1.0 <0.1.50",
  "severity": "high", "summary": "...", "url": "..."}]
```

`--advisories` takes a local path or an HTTP(S) URL; without it the configured
registry's `/advisories.json` is used. The in-tree registry serves that route
from `.vpm-registry/advisories.json`, answering with an empty array when the
file is absent.

## Root metadata, release policy and vendoring

Project commands include the root manifest's `dev_dependencies` alongside `dependencies`.
Vendoring includes development requirements and their runtime dependencies. Outdated reporting
checks every regular and development requirement on a package, including exact version pins.
`v install` resolves and locks both sets together; `v update`, `v outdated`, `v why`,
`v mod graph`, and `v vendor` use the same requirements. Development requirements declared by
dependency modules are excluded. `v update --latest` widens a development requirement in
`dev_dependencies`, keeping it separate from regular requirements in `v.mod`.

The root manifest and every workspace member manifest may supply
`dependency_overrides`; the root is parsed first and wins on duplicate selectors.
Global `package: ref` selectors apply throughout the graph; `parent>package: ref`
selectors apply on that parent's requiring edge.
A conditional `parent@range>package: version` selector applies when the override version
satisfies `range`; it does not select by the parent's own version.
A matching scoped selector takes precedence. Use `-` as the selected ref to remove an edge.
Selected manifests are checked against their `min_v` before their dependencies are resolved.

Ranged selections accept `--exclude-newer` as RFC3339 or `YYYY-MM-DD` at midnight UTC,
and `--minimum-release-age` as hours or a duration with a `d`, `h` or `m` suffix.
Tags are dated by their commit timestamp. Invalid policy and failed discovery are errors.
Exact refs and matching locked revisions keep their explicit meaning.

A release may declare `retracted: ['1.2.3', '>=2.0.0 <2.0.2']` in its `v.mod`.
Automatic version selection and `v outdated` read these ranges from the latest stable
release and exclude matching tags. Invalid retraction ranges are errors. Existing locked
revisions, exact pins, and `--precise` selections remain reproducible, even when retracted.

`v vendor` copies the complete installed dependency graph into `vendor/` at the nearest
project root. It excludes files and directories named `.git`, `.hg`, or `.svn` at any depth,
including Git worktree pointer files. It keeps `.gitignore` files.
Publication uses a complete staged copy. Missing modules and existing
vendor destinations cause an error. Set `VMODULES` to the project's absolute `vendor` path
when compiling from that copy.

Manifest `catalog: { package: 'range' }` and `workspaces: ['path/*']` metadata are
available through `v.vmod.Manifest` and preserved by `vmod.encode`. Catalog keys may
be quoted. Duplicate keys, malformed values and non-string workspaces are errors.
These fields store metadata without expanding dependency aliases.

When a root manifest declares `workspaces`, vpm treats the root and every matching
member directory that contains a `v.mod` as one project:

```text
Module {
	name: 'myapp'
	workspaces: ['packages/*', 'tools']
	dependencies: ['foo']
}
```

Member globs expand relative to the workspace root (absolute patterns are used
as-is). Only directories holding a `v.mod` become members. Empty patterns, `.`,
and the root itself are skipped. Matches are de-duplicated and sorted, so
aggregation order is deterministic. Running `v install`, `v update`, `v outdated`,
`v why`, `v mod graph`, or `v vendor` from a member directory or any subdirectory
anchors to the workspace root: dependencies of the root and all members resolve,
install, and lock together, with `v.mod.lock` (and `vendor/`) written at the root.
Only manifests whose constraints actually widened are rewritten, so an unaffected
member keeps its `v.mod` byte-identical. `v update --latest` widens each manifest
separately: root and member constraints land in the `v.mod` that declares them.
The compiler resolves workspace siblings by manifest name, so a member imports
another member (or the root imports a member) without installing it first.
Declared workspace members take precedence over installed copies in `VMODULES`
or `~/.vmodules`. The standard library and explicit `-path` choices retain priority.
Registry-qualified dependency keys remain distinct in lock data.

The candidate search behind `resolve_with_pubgrub` is test-only: it delegates to the consistent
backtracking search, which the test suite exercises. Dependency constraints are checked in both
directions; a complete conflict-driven PubGrub algorithm is pending.

On Windows, VPM enables Git `core.longpaths` for the Git processes it starts. Existing
`GIT_CONFIG_PARAMETERS` and indexed `GIT_CONFIG_*` entries are preserved, with the long-path
setting appended using the assignment syntax supported before Git 2.31. Invalid or unextendable
indexed counts are left unchanged and reported.
Local Windows `file:///C:/...` origins compare consistently with ordinary drive paths.

## Publishing packages

Authenticate once from the terminal with your GitHub account:

```sh
v login                      # device flow: prints a code and a URL to open
v login --method=loopback    # PKCE via local browser callback
v login --method=github-token # exchange `gh auth token` / GITHUB_TOKEN
v login --method=gitly --server-url https://gitly.example # Gitly API token
v whoami
v logout
```

The resulting site-scoped token is stored per origin in the user's config
directory with restrictive permissions (`VPM_CONFIG_DIR` overrides that
directory). `VPM_TOKEN` or `VPM_TOKEN_<HOST>` takes precedence for CI; both send
`Authorization: Bearer <token>`.

Trust boundary: `--method=github-token` sends your GitHub token to the
configured VPM site in exchange for a site-scoped VPM token. Use it only with
a site you trust; `device` and `loopback` never expose a GitHub token to the
VPM site.

`v publish` registers or updates the module in the current directory on the VPM
catalog site, using the GitHub URL from `v.mod` and `git remote get-url origin`.
The site verifies your push access to the repository, including organization
repositories. `--categories=web,db` or repeatable `--category=slug` set package
categories; omitting both leaves existing categories unchanged on update. Pass
`--dry-run` to inspect the request before sending it.

```sh
v publish
v publish --server-url https://vpm.vlang.io
```

With `--registry` (or `VPM_REGISTRY`), `v publish` builds a stored ZIP archive
of the module, records its SHA-256 checksum and uploads an immutable version to
that registry. The version comes from `--version`, an exact git tag, or `version`
in `v.mod`. `v registry serve` accepts these uploads when a token from the VPM
site is presented; the registry checks the account and repository push access
against the site before storing an archive. `VPM_REGISTRY_AUTH_SITE` selects the
site used for that check.

Registry versions can be marked yanked or restored with:

```sh
v yank demo@1.0.0 --registry https://registry.example.com
v unyank demo@1.0.0 --registry https://registry.example.com
```

`--repository` overrides the backing repository URL when the command is not run
inside the module's checkout.

## Publishing through Gitly

A Gitly instance can host VPM packages directly. Create a `glt_` API token with
the `api` scope in Gitly's `/:username/settings/api-tokens` page, then:

```sh
v login --method=gitly --server-url https://gitly.example
v publish --registry https://gitly.example
v yank demo@1.0.0 --registry https://gitly.example
v unyank demo@1.0.0 --registry https://gitly.example
```

Gitly validates the token against `/api/me`, checks push access to the backing
repository via `/api/repos/:owner/:repo/access`, and stores the source archive
in its native package registry under package type `vpm`. A self-hosted
`v registry serve` can also use a Gitly instance as its auth site by setting
`VPM_REGISTRY_AUTH_SITE` to the Gitly URL.
