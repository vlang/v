# V MCP tool server

`v mcp serve` exposes compiler tools over MCP stdio. `--read-only` omits the three
editing tools; `v mcp tools` prints the available catalog. `v mcp fs` serves any
directory over MCP instead.

For clients that load every schema into context, use `v mcp serve --compact`.
It registers only `v_check` and `v_stdlib_doc` and shortens the startup instructions.
Set the client command to `v` and its arguments to `["mcp", "serve", "--compact"]`.
Omit `--compact` to restore the full catalog.

Pass `agent: true` to `v_verify` for a structured `report` with unresolved goals.
Set `only` to an exact function name to verify that function and its proof dependencies.
Add `equivalent` to compare it with a named scalar reference function.
Use `against` with a previous workspace file to compare the same function across
versions. Add `preserve_contracts: true` to reject narrower preconditions or weaker guarantees.
Set `infer_contracts: true` with `only` for a read-only contract preview in the
structured report. Check `edits_verified` before using edits and review all input restrictions.
Pass `require` as a comma-separated list of guarantees such as `no_io,no_alloc`.
Configure the solver for `v_verify` with `Z3_EXE`, `CVC5_EXE` or the server PATH.
Clients can select `z3` or `cvc5` through `solver_kind`. Exit 1 gives `unproved`.
Check the `disproved` and `unknown` counts to distinguish the outcomes.
Exit 3 gives `incomplete`. A fully skipped selection reports zero
`functions_checked` and the number `skipped`, even with `allow_skips`.

Tool argument schemas are JSON objects. Their descriptions preserve quotes,
backslashes and line breaks using JSON string escaping, so `tools/list` can be
decoded as a complete JSON response in both writable and read-only modes.
Tools omit the optional `title` that would repeat their stable `name`.
Tests limit raw catalogue strings to 14,000 bytes and the complete `tools/list`
stdio response, including its newline, to 17,000 bytes. These are byte budgets;
token counts depend on the client's model.

Integer arguments retain the precision of their JSON number text, including at
the signed `int` bounds. Fractions truncate toward zero; numbers outside the
integer range after truncation use the argument's default.

Paths stay inside the selected workspace even when an editing request creates a
new file. Existing symlink parents are resolved before the boundary is checked;
dangling symlinks are refused.

AST renderings over 400,000 bytes return `ast: null`, the original byte count,
`truncated: true`, the limit and reduction hints. Incomplete JSON trees are never
returned; smaller trees keep their normal AST object.

`v_veb_routes` lists each explicit HTTP method in attribute order. For example,
`@['/login'; get; post]` produces two entries with the same path and handler.
A handler without an HTTP method attribute gets one `get` entry. Its path defaults
to `/<method name>` unless a path attribute overrides it. Methods of the request
context, for example `not_found`, are left out: veb does not register them.

Use `v_stdlib_doc` with a receiver name to select a method, for example
`strings.Builder.write_string`. The shorter `strings.write_string` query matches
every documented receiver.

Use `v_doc` to search the language reference without loading all of `v://docs/language`.
For example, call it with `{"query":"defer"}`, then pass the chosen result's `line`
as the only argument, as in `{"line":123}`. The line is a one-based heading position
in the current `doc/docs.md`. The returned Markdown ends before the next heading
of any level. Search again after switching compiler versions.

Search matches literal text within a line, ignoring ASCII case. Heading matches
come first. Each page contains up to five matching sections with excerpts of up
to 200 characters. Use `offset` to skip matches and `total` to see how many exist.
The separate `v mcp search` command still searches catalog metadata.

`v_stdlib_doc` looks for a complete module name such as `net.http` before splitting
out a member such as `get` in `net.http.get`.

Module listings accept `limit` (default 100) and `offset` (default 0).
Nonpositive limits use the default; negative offsets start at zero. An offset past
the last symbol returns an empty page. `symbol_count` remains the total, while
`returned` and `truncated` describe the page. Queries for a specific member return
that member in full. Function and method signatures include parameters, as in
`fn write_file(path string, text string) !` for `os.write_file`.
An undocumented member returns a single `found` field set to
`false` and a hint.

`v_modules` lists immediate project subdirectories containing a `v.mod` or at least
one non-test `.v` file. The file name need not match the directory name.

`v_files` defaults to 500 entries and caps explicit limits at 2000.

`v_test_run` accepts `cache`, `cache_refresh`, `cache_dir`, `salt` and `seed`
for the recent `v test --cache`, `--cache-refresh` and `-seed` options. Verdicts
live in the user cache directory unless `cache_dir` names a directory, which is
relative to the workspace root and must stay inside it. A `--read-only` server
refuses `cache_dir` and keeps using the user cache directory. `cache_refresh` and
`cache_dir` imply `cache`, and the reply then reports the test files that did not
run again as `passed_from_cache`.

The cache notices changes in the V sources of a test, not in files the test reads
when it runs, nor a compiler rebuilt from the same commit. `salt` sets
`VTEST_CACHE_SALT` for the call only: change it when such a file changes, and pass
`cache_refresh` after rebuilding the compiler. A numeric `seed` fixes random
inputs while `random` or `0` draws one for the session. Combining `changed` with
`cache` rebuilds and re-runs only what a change to V sources can reach.

Compiler flags for `v_run`, `v_check` and `v_test_run` are placed before the
command and target. Program arguments keep their original boundaries, including
spaces, empty strings and shell punctuation; they are passed directly to the child.
Compiler children use the selected workspace as their working directory, so
relative paths in compiler flags and program file accesses are resolved there.
Their stdin is the null device: interactive reads receive EOF. Launch failures
return an error without terminating the server, and inaccessible workspaces are
refused before a POSIX child is started.

`v_check`, `v_test_run` and `v_run` accept `max_diagnostics`, defaulting to 100.
Zero and negative values use that default. Responses keep the first diagnostics
and report `diagnostics_omitted` plus a hint when the array is shortened.
`error_count` and `warning_count` describe all parsed diagnostics, including the
omitted ones. `v_run` still returns its program output with the existing line limit.

Both `v_check` and `v_test_run` request `-agent-errors`. This adds an error code,
source snippet, explanation, suggested fix and documentation link when available.
Each JSON diagnostic retains the reported span (`end_line`, `end_column`),
`details` and `called_from` call sites. The `kind` field holds the severity.
A more specific `label` such as `builder error` still counts in `error_count`.
`v_check` returns unparsed text, such as a compiler crash, in `output`.
It also requests `-json-errors`, which disables automatic retries with the
compatibility compiler. `v_run` continues to request the text form.

`v_edit_replace` preserves trailing blank lines in `new_text`. For example,
`"\n"` inserts one blank line and `"// end\n\n"` adds a comment and a blank line.

`v_edit_replace` matches `expected_old` verbatim, including CRLF. Inserted lines
use the local line ending. Edits and renames preserve untouched line endings.

`v_format` returns parser diagnostics for malformed source and leaves the file
untouched, including when `write: true` is requested.

`v_rename_symbol` rejects V keywords such as `match` as the new name.
It includes named struct initializer and update keys, so renaming a
field also updates values initialized with that field name.

## Affected tests

`v_affected` considers Git changes under the project root, even when the project lives in a
repository subfolder. For example, with a project rooted at `backend`, a change to
`backend/dep/dep.v` appears as `dep/dep.v` in `changed`. Tests in `dep` and its importers
appear in `affected_tests`.

## Resources

`v mcp serve` publishes MCP resources beside its tools. `--resource SPEC`
(repeatable) selects the built-in ones: `SPEC` is a URI glob where `*` and `?`
match any characters, including `/`. A bare token without `://` is shorthand
for `v://help/<token>`. `all` selects every candidate and `none` selects
nothing.

| URI | What |
| --- | --- |
| `v://version` | the workspace compiler’s `v version` output, including its commit |
| `v://help/<topic>` | a `v help` topic |
| `v://docs/language` | the language reference, `doc/docs.md` |
| `v://docs/<stem>` | another `doc/*.md` file, such as `v://docs/upcoming` |

The default is `v://version`, `v://help/*` and `v://docs/language`. The
`v://docs/<stem>` entries are not in it, so opt in with
`--resource 'v://docs/*'`. Every installed help text is listed as a readable
`v://help/<topic>` resource, and the `v://help/{topic}` template describes
those same registered topics; the template is published only when at least one
help topic is exposed. `--no-resources` is the same as `--resource none`, and
combining it with `--resource` is an error.

`--docs SPEC` (repeatable) exposes workspace files as
`v://project/<relative-path>`. `SPEC` is a workspace-relative file, directory
or glob (`*`, `?`, `**`). It is opt-in: no workspace documents are exposed by
default. Wildcards, and a directory (which expands to `dir/**`), skip
leading-dot files; name one explicitly to serve it. Absolute paths or paths
containing `..` are rejected.

```sh
v mcp serve --resource 'v://version'
v mcp serve --resource 'v://docs/*'
v mcp serve --docs 'docs/**/*.md'
v mcp serve --docs docs --docs README.md
v mcp serve --no-resources
```

The resource catalog is fixed at startup; file contents are read per request.
An unmatched `--resource` pattern is a startup error, while an unmatched
`--docs` spec only warns on stderr.

The skills bundled with the compiler are published through the MCP Skills
extension: `skills/list` enumerates them, and every skill file is readable as
a `skill://<name>/<path>` resource. `resources/directory/read` lists a skill
directory's direct children.

## Server cards

`v mcp card --public-url https://example.com` prints a discovery card for
`https://example.com/mcp`. To publish it, pass `--public-url https://example.com`
to `v mcp serve --http 127.0.0.1:8080`. The base URL may include a path prefix.
The server serves the public card on `GET /mcp/server-card`.

Use `v mcp card --url https://example.com/mcp` to read a remote server's card.
The card describes the server and transport. Query the server directly for
its current capabilities.

## Serving a directory

`v mcp fs` serves any directory over MCP with the tools and resources of
`mcp.filesystem`. It is read-only by default (`read_file`, `list_directory`,
`directory_tree`, `search_files`, `get_file_info`); `--read-write` adds the tools
that change files (`write_file`, `edit_file`, `create_directory`, `move_file`).
`--root <dir>` selects the tree (default: the current directory) and
`--http <addr>` serves Streamable HTTP instead of stdio. Every request path is
confined to the root, including through symlinks.

## Querying and materializing a server

`mount`, `ls`, `cat`, `search` and `call` connect to one MCP server for each
invocation. Select an HTTP endpoint with `--http URL`, or launch a stdio server
with `--stdio -- CMD ARGS...`. Put every client option and positional argument
before `--stdio --`; everything after the delimiter belongs to the server.

```sh
v mcp ls tools --stdio -- v mcp serve --read-only
v mcp cat resources/v/version --stdio -- v mcp serve --read-only
v mcp search language --resources --stdio -- v mcp serve --read-only
v mcp call --tool v_project_info --json '{}' --stdio -- v mcp serve --read-only
v mcp mount --dir ./mcp-view --stdio -- v mcp serve --read-only
```

`ls` lists a projected directory (the root by default), and `cat` prints a
projected file. `search` matches catalog names and descriptions; combine
`--tools`, `--resources` and `--skills` to restrict the namespaces.
`call --tool NAME` invokes the original tool name. Use `--json` for a JSON
object, including numbers and booleans, or repeat `--arg KEY=VALUE` for string
arguments. Choose one argument form.

`mount` writes a snapshot into `--dir` (default `.mcpfs`), including a
`.mcpfs.json` manifest that maps local files to MCP resources and tools. It
exits after copying; it does not keep a live operating-system mount. Resource
files that cannot be read are reported as skipped.

## Registering with a coding agent

`v mcp serve` speaks MCP over stdio, which is the transport editors launch, so a
client has to be told about it before its tools appear. `v mcp install` does
that.

```sh
v mcp install                          # print the entry for every client already present
v mcp install opencode                 # write it into that client's configuration
v mcp install --project                # the project-level file rather than the user one
v mcp install opencode --print         # print it, write nothing
v mcp install opencode -- --read-only  # register `v mcp serve --read-only`
v mcp uninstall opencode               # remove it again
v mcp uninstall --all                  # remove it from every client that has it
```

Everything after `--` is passed to the registered `mcp serve` command.

Naming no client writes nothing, which is what makes `--print` the default
shape rather than a flag to remember.

The printed JSON is a complete object when the file does not exist, a top-level
member when the client's server key is absent, and a quoted server member when
the key is already present. Read failures are reported. Printing keeps project
scope restrictions and identifies files that the installer will not create.

### The clients

| Client | User file | Project file | Key |
| --- | --- | --- | --- |
| opencode | `~/.config/opencode/opencode.json` | `opencode.json` | `mcp` |
| Claude Code | `~/.claude.json` | `.mcp.json` | `mcpServers` |
| Cursor | `~/.cursor/mcp.json` | `.cursor/mcp.json` | `mcpServers` |
| VS Code | `<config>/Code/User/mcp.json` | `.vscode/mcp.json` | `servers` |
| Zed | `<zed>/settings.json` | not handled | `context_servers` |
| Gemini CLI | `~/.gemini/settings.json` | `.gemini/settings.json` | `mcpServers` |
| Antigravity | `~/.gemini/config/mcp_config.json` | `.agents/mcp_config.json` | `mcpServers` |
| AtomCode | `~/.atomcode/mcp.json` | not handled | `mcpServers` |

`<config>` is the platform config directory: `%APPDATA%` on Windows,
`~/Library/Application Support` on macOS, and `$XDG_CONFIG_HOME` (default
`~/.config`) elsewhere. opencode is the odd one out and reads `~/.config` on
every platform.

`<zed>` is where Zed itself looks: `%APPDATA%\Zed` on Windows, `~/.config/zed`
on macOS, and on Linux and FreeBSD `$FLATPAK_XDG_CONFIG_HOME/zed` inside a
Flatpak, otherwise `$XDG_CONFIG_HOME/zed` (default `~/.config/zed`).

opencode's project file is `opencode.json` at the project root. When
`opencode.jsonc`, `.opencode/opencode.json` or `.opencode/opencode.jsonc` is
already there instead, that file is the one edited, in the order opencode's own
`opencode mcp add` picks.

opencode takes the executable and its arguments as one `command` array; the
rest take a `command` string plus `args`.

Each path follows where that client reads its configuration. Only Zed's
user-level settings file is handled, so `v mcp install zed --project` says so
rather than picking a path, and a missing Zed settings file is reported rather
than created: it holds every other Zed setting too, so it is only ever added to.
A missing file for any other client is created with the entry in it.

AtomCode has no project file of its own. It reads the `.mcp.json` that
`v mcp install claude-code --project` writes, once the project is trusted with
`/mcp trust` in AtomCode, so `v mcp install atomcode` handles only the user file.

### What it will not do

The config file is edited textually, beside the servers the client already has.
A `json.decode`/`json.encode` round trip would reorder every key, because V maps
are unordered, and would quietly drop anything the decoder does not model. So:

- Line comments and complete block comments around server entries are preserved during
  textual installation and removal. Comment markers inside strings remain string values.
- Invalid JSON, trailing commas, and unterminated block comments are reported and left
  unchanged.
- A valid JSON value whose top level is not an object is left untouched. The
  error identifies the missing root object.
- A file with no top-level key for the client is not refused: the key goes in,
  holding the entry, as the first member of the root object. A key whose value
  is not an object is reported rather than guessed at.
- An entry that is already there stays unchanged, and installation succeeds.
  When its command can be read, the installer prints its executable and arguments.
  If the executable path differs from this compiler, it names this compiler and
  suggests uninstall/install commands to move the entry. These commands keep
  `--project` when the entry belongs to the project configuration and invoke
  this compiler by its full path, even when `v` on `PATH` names another compiler.
  Windows guidance uses PowerShell syntax.
- Zed's user-level file is never created from nothing, only added to if it
  exists.
- `v mcp uninstall` leaves a file with invalid JSON or trailing commas alone too, says the
  entry has to be removed by hand, and exits with status 1.
- A file is never left half-written: the new text goes to a temporary file
  beside it, which then replaces it in one step. A symlinked config stays a
  symlink, and keeps its permissions.

When a file cannot be parsed after removing comments, `v mcp install` leaves it unchanged
and prints the
client's top-level member for pasting by hand. If that key already exists, merge the
`vlang` server member into it instead of adding a second key. Other failures report
why the file could not be edited. Refused installations exit with status 1.

The registered command uses the executable named by `VEXE` when available. If that
path is missing or is not an executable file, it tries the compiler path recorded when the
tool was built. Directories and non-executable files are skipped. Paths are resolved
before registration, and the `.exe` form is preferred on Windows.

Nothing else on your machine is touched: the entry names the compiler that is
running the tool, so it keeps working after `PATH` changes, and no token or
credential is ever written.
