# The tools

> The working order is in the parent skill. This reference covers the arguments of
> each tool, and which question each one is the right answer to.

Every tool answers in JSON. Paths are relative to the workspace root unless the
tool says otherwise.

## Project

### `v_project_info`

Start here. Names the module, the compiler in use, the root every other path is
relative to, whether the tree is the V checkout itself, and whether skills are
installed.

```json
{"include": "installed_modules,skill_status"}
```

Both `include` values are optional and off by default, because they cost a
directory scan.

`compiler_version` and `v_version` are objects, not strings. They are
`{"value": "..."}` when the compiler answered, and `{"error": "..."}` when it could
not be started — so a sandbox that cannot spawn a process is never read as a
version string.

### `v_modules`

What the project can import: the declared `v.mod` dependencies, the modules already
installed for the current user, and the subdirectories that look like local
modules.

```json
{"filter": "http"}
```

Omit `filter` for everything.

For example, `v_modules` lists `util` when its only source is `util/strings.v`.

```v
import os

fn create_module(root string) ! {
	dir := os.join_path(root, 'util')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'strings.v'), 'module util\n')!
}
```

### `v_files`

The V sources below a directory, with size and line count. Use it to find a file
before reading one.

```json
{"path": "src", "include_tests": false, "limit": 200}
```

A `path` that is not a directory is reported as an error rather than an empty list.

### `v_repo_brief`

The whole repo in one call: the manifest, the dependencies, and the file list
with sizes. The output is capped, so one call orients instead of N file reads.

```json
{"path": "src"}
```

Omit `path` for the whole project. `truncated` says whether the file list was
cut; when it is true, the totals cover only the files listed.

## Code

### `v_symbols`

What a file declares: functions, methods, structs and their fields, enums,
interfaces, sum types, constants and globals, each with line, column and doc
comment. The cheapest way to learn what a file is for.

```json
{"path": "src/parser.v", "kind": "fn", "include_nested": true}
```

`kind` filters (`fn`, `method`, `struct`, `field`, `enum`, `enum_value`, `const`,
`var`, `import`, `module`). `include_nested: false` drops members.

### `v_symbol_at`

What is written at a position, for example the cursor. `line` and `column` are
1-based and both required.

```json
{"path": "src/main.v", "line": 42, "column": 9}
```

With a `name`, it reports the occurrence and, when that occurrence is a
declaration, the declaration itself. Without one, it lists every declaration
covering the position, which is how you find out whether a cursor is on a
declaration or a call.

### `v_references`

Every mention of a name in a file, AST aware, so a comment or a string containing
the name is not reported. Each hit says whether it is the declaration.

```json
{"path": "src/main.v", "name": "parse_config"}
```

Reach for this before a rename: it tells you what the rename will cost.

### `v_ast`

The AST of one file, in exactly the format `v ast -p` prints.

```json
{"path": "src/main.v", "terse": true, "skip_defaults": true, "hide": ["pos"]}
```

`terse` keeps only node names and structure; `skip_defaults` drops zero-valued
properties. Both keep the answer small enough to read in full. A large file is
truncated, and the response says so.

### `v_doc`

Search the language reference with `{"query":"defer"}`. Choose an excerpt from
`matches`, then call `v_doc` again with just that result's `line` to read the section.

### `v_stdlib_doc`

The documentation of a standard library module or one of its symbols.

Use `strings.Builder.write_string` to look up this method on a specific receiver.

```v
import strings

mut b := strings.new_builder(8)
b.write_string('hello')
assert b.str() == 'hello'
```

```json
{"symbol": "strings"}
{"symbol": "strings.Builder"}
```

Use `net.http` to list the documented symbols of this import.

```v
import net.http

fn fetch(url string) !http.Response {
	return http.get(url)
}
```

A member query such as `net.http.get` returns one member with
its signature, source file and line. An undocumented member reports `found: false`
with a hint rather than an empty object.

Use the parameter names and types in the signature to check a call like this one.

```v
import os

fn save(path string, text string) ! {
	os.write_file(path, text)!
}
```

## Checking

### `v_check`

Type-check and return the diagnostics as records with file, span, kind, message
and details. This is the authoritative answer to "does it compile"; it compiles
nothing and writes nothing.

```json
{"path": "src", "flags": ["-d", "my_feature"]}
```

The response carries `started`. When it is `false` the compiler could not be
launched and the response has an `error` instead of a result — a sandbox failure
that would otherwise read as a failed check.

`error_count` counts every diagnostic of kind `error`, including the ones with a
`label`: a `builder error`, or each declaration of a redefinition, labelled
`conflicting declaration`. Read `output` when it is present: it is compiler output
that no diagnostic accounts for.

### `v_build`

A full-codegen build of a file or directory. Unlike `v_check`, this also
catches backend and linker failures. The binary goes to a temp dir, never the
project.

```json
{"path": "src"}
```

### `v_fmt_check`

Whether files are formatted (`v fmt -c`). Check-only, never writes anything.

```json
{"path": "src"}
```

### `v_vet`

Run `v vet` and return its warnings. Read-only, changes nothing.

```json
{"path": "src"}
```

### `v_affected`

The test files a change can reach through the local import graph. Pass a file
or directory, or omit it to use the git worktree (staged, unstaged and
untracked files). Same-module tests count via their directory. Only modules
under the project root are followed. A project outside a git checkout needs an
explicit `path`. See the [subfolder example][affected-tests].

[affected-tests]: https://github.com/vlang/v/blob/master/cmd/tools/vmcp/README.md#affected-tests

```json
{"path": "src/parser.v"}
```

Run this before `v_test_run` to avoid the full suite after every small change, or
pass `changed` to `v_test_run` to select and run in one call. `v_affected` follows
the local import graph; `v test --changed[=base]` uses the compiler's own
dependency cone.

### `v_verify`

Prove `requires`/`ensures` contracts, assertions and scalar arithmetic safety
with an SMT solver. It starts the compiler and the solver, so it is slow, and it
is read-only: it proves obligations about the project without editing it.

```json
{"path": "src", "solver_kind": "z3",
 "resource_limit": 1000000, "timeout_ms": 60000, "allow_skips": false}
```

Only `path` is required. The response carries `started`, `exit_code`, a `result`
label (`proved`, `unproved`, `invalid` or `incomplete`), the parsed counts when
the verifier printed its summary (`proved`, `disproved`, `unknown`,
`functions_checked`, `skipped`, `cached`) and the verifier's `output`.

Pass `"agent": true` for a nested proof `report` and `"only": "successor"`
to focus on one function and its proof dependencies.

A supported function may generate no obligations. Inspect the counts even
after exit 0. Exit 3 means incomplete coverage. When no functions qualify,
`functions_checked` is zero and `skipped` reports the size of the skipped
selection. The solver path is configured on the server. If a required solver
cannot be started, the verifier exits with code 2.

### `v_test_run`

Run the tests of a file or directory and report what passed, what failed and what
the failures said.

```json
{"path": "src", "only": "parser", "changed": "HEAD~1",
 "cache": true, "cache_dir": "build/verdicts", "cache_refresh": true,
 "salt": "external-input-v1", "seed": "42"}
```

`only` is what `VTEST_ONLY` takes: comma-separated fragments, and a test file
runs when its path contains one of them. It is not a glob, and it selects files,
not test functions. The run is always silent, whatever `silent` says.

`changed` runs only the tests affected by files changed since a Git ref, as
`v test --changed[=base]` does: an empty string uses HEAD, and omitting it runs
the whole target. `v_affected` lists a similar selection without running it.

`cache: true` passes `--cache` to reuse passing verdicts from the user cache
directory. `cache_dir` passes `--cache=DIR` to use a directory of the project
instead: it is relative to the workspace root, must stay inside it, and is
refused with `--read-only`. `cache_refresh: true` passes `--cache-refresh` to
discard matching verdicts first. Both imply `cache`. The reply to a call that
uses the cache has `passed_from_cache`, the number of test files that were not
run again.

A reused verdict is only as good as its key, which covers the V sources of the
test, the compiler path and version, and the flags:

- A test that reads a data file at run time still passes from the cache after
  that file changed. Change `salt`, which sets `VTEST_CACHE_SALT` for the call,
  or pass `cache_refresh: true`.
- A compiler rebuilt from the same commit, such as `./vnew` after an edit, has
  the same version. Pass `cache_refresh: true` after every rebuild.

`seed` passes `-seed` to choose a test seed: a `u64` fixes it, while `random` or
`0` draws one for the session (`VTEST_SEED` is the fallback).

### `v_doctor`

The state of the V installation: version, third-party directories, module and
cache locations. Run it before diagnosing a build failure, so the answer names the
actual cause instead of guessing.

### `v_veb_routes`

The HTTP methods, paths and handlers a veb application registers. The fastest way
to understand a web app you have not opened.

For `@['/login'; get; post]`, expect two entries for `/login` in attribute order,
first `get` and then `post`.
An unannotated `index` handler yields `get /index`. A handler with only `@['/foo']`
yields `get /foo`. Methods of the request context, for example `not_found`, are left
out: veb does not register them.

```json
{"path": "src/main.v"}
```

## Running

### `v_run`

Run a V program and return its exit code and output.

```json
{"target": "src/main.v", "args": ["--verbose"]}
```

### `v_eval`

Evaluate a short V snippet in process and return its captured output. Good for
checking an expression or a stdlib call without writing a file. It is the V
interpreter, so only the subset the interpreter supports is available; for anything
substantial, write a file and use `v_run`.

```json
{"code": "println(6 * 7)"}
```

## Environment

### `v_skills`

The agent skills bundled with this compiler and which are installed for this
project or for the current user, flagging any whose installed copy has fallen
behind the bundle. To add one: `v skills add <name>`.

## Resources

The server also publishes these, readable without a tool call:

| URI | What |
| --- | --- |
| `v://version` | the workspace compiler’s `v version` output, including its commit |
| `v://help/<topic>` | a `v help` topic |
| `v://docs/language` | the language reference, the whole `doc/docs.md` |
| `v://docs/<stem>` | another `doc/*.md` file, such as `v://docs/upcoming` |
| `v://project/<relative-path>` | a workspace file selected with `--docs` |
| `skill://<name>/<path>` | a file of a bundled agent skill |

The catalog is fixed at startup, but file contents are read on every request.
`--resource SPEC` (repeatable) selects the `v://` built-ins with a URI glob
where `*` and `?` match any characters, including `/`. A bare token without
`://` is shorthand for `v://help/<token>`; `all` and `none` select everything
or nothing. The default is `v://version`, `v://help/*` and `v://docs/language`;
`v://docs/<stem>` needs `--resource 'v://docs/*'`. The `v://help/{topic}`
template is published only when at least one help topic is exposed.
`--no-resources` means `--resource none` and cannot be combined with
`--resource`. An unmatched `--resource` pattern is a startup error.

`--docs SPEC` (repeatable) exposes workspace files as
`v://project/<relative-path>`. `SPEC` is a workspace-relative file, directory
or glob (`*`, `?`, `**`), and nothing is exposed without it. Wildcards, and a
directory (which expands to `dir/**`), skip leading-dot files; name one
explicitly to serve it. Absolute paths and `..` are rejected. An unmatched
`--docs` spec only warns on stderr.

```sh
v mcp serve --resource 'v://version'
v mcp serve --resource 'v://docs/*'
v mcp serve --docs 'docs/**/*.md'
```

`skills/list` lists the bundled skills; `skills/get` takes a listed
`skill://<name>/SKILL.md` URI and returns its metadata and file manifest.
Use `resources/read` for a listed file, such as
`skill://v-mcp/references/TOOLS.md`. Use `resources/directory/read` with
`skill://v-mcp/references` to list that directory's direct children.

And it publishes its model instructions at initialization, which describe the
working order. The same text is what `v mcp serve --instructions` prints.

## A note on `--read-only`

With `--read-only`, the three writing tools are not registered at all. A session
started that way has no way to edit through the server, which is stronger than a
flag being checked at call time.
