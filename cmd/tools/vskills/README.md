# V skills command

`v skills list` reads the bundled catalog from the invoking compiler's source
tree, including when the command itself runs from the tool cache.

## Reading skills from an MCP server

`v skills list --from` and `v skills add <name> --from` read a live MCP server
instead of the bundled catalog. Select the server the way `v mcp mount` does:
`--http URL`, or `--stdio -- CMD ARGS...` with everything after `--` belonging
to the server.

```sh
v skills list --from --http http://localhost:8000/mcp
v skills add v-lang --from --stdio -- npx -y some-mcp-server
```

`list` prints what the server advertises in `skills/list`, including the URI of
each skill and whether it is already installed. `add` fetches the named skill
with `skills/get`, reads every file through `resources/read`, and checks each
file's SHA-256 digest and size against the manifest before writing it; a
mismatch is refused and nothing is installed. A skill with dynamic resources is
walked with `resources/directory/read`. The extension's limits of 512 files and
16 MiB apply. Installations land in `.agents/skills/<name>/`, or
`~/.agents/skills/<name>/` with `--global`, and keep the `--force`, `--dry-run`
and provenance behavior of a bundled install.

Install only the skills the work needs, into the project that needs them.
Coding agents can include skill names and descriptions in their context and
load the full instructions when needed. `v skills add v-lang` in one project
keeps that catalog smaller than installing every skill with `--global`.

Each installed skill's status distinguishes an unchanged copy of an older bundle
(`stale`) from a locally edited or unrecorded installation (`edited or unrecorded`).
The status names the update command for its scope: `v skills update` refreshes a
stale project installation, and `v skills update --global` refreshes a global one.
Edited or unrecorded installations need `--force`, which replaces their local
content with the bundle. Deleting an installed file also counts as a local edit.

`v skills remove NAME --dry-run` reports a preview and preserves the installed
directory and every file. The same preview option works with `--global`.
Removal accepts one lowercase skill name made of letters, digits and hyphens.
Path traversal and symlink skill directories are refused; removal targets must
remain immediate children of the selected skills directory.

Installation also refuses an existing symlink destination, including with
`--force` and `--dry-run`, and preserves the linked directory and its contents.

`v skills update` refreshes the skills whose installed copy is still what was
installed while their bundle has moved on. Installation records the digest of
what it wrote in `origin.json` beside the skill directories, which is how
`update` tells that case apart from a skill whose files were edited in place. An
edited skill, and a skill installed before that record existed, are reported and
left alone; `--force` overwrites them and `--dry-run` previews without writing.
The record sits beside the skill directories rather than inside one, so it is
neither listed as a skill nor compared as skill content.

`origin.json` must be a regular file: installation refuses a symlink, or any
other file type, there before replacing skill content, and writes the new record
by rename rather than in place. If `origin.json` or an installed skill file
cannot be read, the skill is treated as unknown, so it is held back rather than
refreshed on an incomplete comparison.
