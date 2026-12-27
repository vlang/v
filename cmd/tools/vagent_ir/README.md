# vagent_ir

`v agent_ir` is the agent-facing front end of the specialization work: it turns a V file into a
compact Agent IR, can hand that IR to an MCP agent for a rewrite, chops the residual program
down to what is still reachable, and can verify the result by differential testing.

**Execution and data access.** `rewrite` starts an MCP server locally and sends it the
original source and IR. `verify`, `rewrite --verify` and `chop --verify` compile and run both
programs locally with your permissions and no isolation. Only run trusted code and servers.
For generated code, omit `--verify`, review the output and run `verify` separately.
Both `rewrite --verify` and `chop --verify` require `--out` pointing to a different file.

## Usage

```sh
# Extract the IR for one target function (default: every function).
v agent_ir --target-fn=handle examples/http_server.v

# Rewrite through an MCP server and verify the returned program.
v agent_ir rewrite --mcp-cmd=my-agent --mcp-tool=rewrite \
  --target-fn=handle --out=residual.v --verify examples/http_server.v

# Compare two programs on a corpus of argument vectors.
v agent_ir verify --original=examples/http_server.v --candidate=residual.v

# Typed corpus from an IR file, plus 32 deterministic fuzz cases and mutations.
v agent_ir verify --original=a.v --candidate=b.v --from-ir=ir.json --fuzz=32 --seed=7 --mutate

# Melt dependencies: keep what handle and main reach, drop the rest, then check it.
v agent_ir chop --target-fn=handle --out=residual.v --verify examples/http_server.v

# Prove two versions of a function equivalent with v verify (needs z3 or cvc5).
v agent_ir prove --original=a.v --candidate=b.v --target-fn=handle
```

`v agent_ir` without a subcommand is `v agent_ir ir`.

## The IR

The document is deterministic: keys follow the struct declaration order, collections are
sorted, paths are the ones given on the command line, and no timestamp or absolute path is
added. It contains:

- `source` records the path, module, sha256 and physical line count. A final newline
  terminates the last line. An empty file has zero lines.
- `target`: the fully qualified target, whether it was found, and its `params` (name and
  source type), which is what `verify --from-ir` uses to build a typed corpus;
- `constants`: scalar `const` values rendered as V literals;
- `imports` lists module paths and a `used` flag for the reachable subgraph. Calls use the
  local module name or alias, so `http.get` can mark `net.http` as used.
- `nodes` and `edges`: the call graph with `local`, `external` or `unresolved` resolution;
- `reachable` and `external`: sorted id lists;
- `check`: the compiler checker's JSON diagnostics when `--check` is on (the default).

Files without a module declaration use `main`. A bare function call resolves to the package
function even when a method shares its name. If a receiver type is unknown, the graph keeps
all local methods with that name. References to functions used as values are conservative
and may retain a function shadowed by a local variable. Constant and struct initializers
with dependencies appear as `const` and `struct` nodes and remain reachable for any target.

## MCP contract

Each request waits for its own numeric response ID. Notifications and unrelated responses
do not reset the timeout. If the server exits, the client reads any final response before
reporting the exit code and available error output.

`rewrite` starts the server given by `--mcp-cmd` (with `--mcp-arg` values), performs the
`initialize` handshake, lists tools, and calls `--mcp-tool` with:

```json
{ "ir": <the Agent IR object>, "source": "<the original V source>" }
```

The tool result must be standard MCP content blocks; the first `text` block is written to
`--out` (or stdout). With `--verify`, the returned program is compiled and compared with the
original on the default argument corpus.

## Chopping

`chop` emits a residual V file. It starts from the target function and, unless `--keep-main=false`
is given, from `main`, walks the call graph, and removes every function declaration that is not
reachable, including adjacent doc comments and standalone single-line attributes. Nested
blocks are removed with their enclosing function. Unused bare imports are removed too.
The tool keeps aliased, grouped and selective imports.
The output is type-checked
(`--check`, the default) and can be differentially tested against the original with `--verify`.

## Verification

`verify` compiles both programs, type-checks the candidate, and runs both on a deterministic
corpus (the empty invocation, single boundary values, pairs, and one stdin case). A case passes
when exit code and output are identical. `--cases` supplies a nonempty JSON array of
`{"args": [...], "stdin": "..."}` objects. Each program has 30 seconds per case.

Corpus sources, in order: `--cases`, then `--from-ir` (treats the target's parameters as
positional argv and takes the cartesian product of boundary values per scalar type plus the
IR's scalar constants including decoded string literals, capped at 64;
`--pairwise` varies two parameters at a time instead),
then the default corpus. `--fuzz=N --seed=S` appends N deterministic random cases; the
generator is a fixed LCG, so a seed always replays the same corpus. `--mutate` appends
deterministic mutations of every seed case (one argument deleted, duplicated or replaced).

`--contracts` also runs `v verify` on the candidate and reports whether its contracts were
proved (exit code 3 means the verifier could not decide, and is not a success).

`--certificate=<path>` writes a content-addressed certificate of the run.
`--cache-dir=<dir>` stores certificates by request fingerprint and reuses them: a repeated
request with the same sources, options and corpus is answered from the cache without
recompiling. An unproved contract prevents caching. Clear the cache after changing
dependencies, solver configuration or the execution environment.

The command exits with `0` on success, `1` on a build, execution or I/O error, `2` for
invalid arguments, `3` for an unproved contract and `4` for a counterexample.

## Proved equivalence

`prove` builds a wrapper module holding both versions of a function and lets `v verify`
discharge the equivalence obligation. It needs a solver (`z3` or `cvc5`) on `PATH`.

Limits: the target must be a plain function with scalar parameters and return type, must not
call other local functions, and its body must be a single return expression. Parameter ranges
are derived from the types (`int` is bounded to [-100, 100] to keep the solver fast). The
status is `proved`, `disproved` (with the model), `unknown` or `error`; exit codes are `0`, `4`,
`3` and `3` respectively.

The bridge compares the two return expressions under the same preconditions. It is a proof
for the extracted expressions, not a whole-program proof.

## Tests

```sh
v -silent test cmd/tools/vagent_ir/
```
