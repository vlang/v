# vagent_ir

`v agent_ir` is the agent-facing front end of the specialization work: it turns a V file into a
compact Agent IR, can hand that IR to an MCP agent for a rewrite, chops the residual program
down to what is still reachable, and can verify the result by differential testing.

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
```

`v agent_ir` without a subcommand is `v agent_ir ir`.

## The IR

The document is deterministic: keys follow the struct declaration order, collections are
sorted, paths are the ones given on the command line, and no timestamp or absolute path is
added. It contains:

- `source`: path, module, sha256 and line count;
- `target`: the fully qualified target, whether it was found, and its `params` (name and
  source type), which is what `verify --from-ir` uses to build a typed corpus;
- `constants`: scalar `const` values rendered as V literals;
- `imports`: every import with a `used` flag for the reachable subgraph;
- `nodes` and `edges`: the call graph with `local`, `external` or `unresolved` resolution;
- `reachable` and `external`: sorted id lists;
- `check`: the compiler checker's JSON diagnostics when `--check` is on (the default).

## MCP contract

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
reachable, including its doc comments. Single-line imports that the residual text no longer
mentions are removed too; aliased and grouped imports are kept. The output is type-checked
(`--check`, the default) and can be differentially tested against the original with `--verify`.

## Verification

`verify` compiles both programs, type-checks the candidate, and runs both on a deterministic
corpus (the empty invocation, single boundary values, pairs, and one stdin case). A case passes
when exit code and output are identical. `--cases` supplies a JSON array of
`{"args": [...], "stdin": "..."}` objects.

Corpus sources, in order: `--cases`, then `--from-ir` (treats the target's parameters as
positional argv and takes the cartesian product of boundary values per scalar type, capped at
64), then the default corpus. `--fuzz=N --seed=S` appends N deterministic random cases; the
generator is a fixed LCG, so a seed always replays the same corpus. `--mutate` appends
deterministic mutations of every seed case (one argument deleted, duplicated or replaced).

Exit codes: `0` success, `1` build or I/O error, `2` invalid arguments, `4` a counterexample was
found.

## Tests

```sh
v -silent test cmd/tools/vagent_ir/
```
