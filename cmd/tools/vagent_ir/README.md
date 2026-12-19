# vagent_ir

`v agent_ir` is the agent-facing front end of the specialization work: it turns a V file into a
compact Agent IR, can hand that IR to an MCP agent for a rewrite, and can verify the result by
differential testing.

## Usage

```sh
# Extract the IR for one target function (default: every function).
v agent_ir --target-fn=handle examples/http_server.v

# Rewrite through an MCP server and verify the returned program.
v agent_ir rewrite --mcp-cmd=my-agent --mcp-tool=rewrite \
  --target-fn=handle --out=residual.v --verify examples/http_server.v

# Compare two programs on a corpus of argument vectors.
v agent_ir verify --original=examples/http_server.v --candidate=residual.v
```

`v agent_ir` without a subcommand is `v agent_ir ir`.

## The IR

The document is deterministic: keys follow the struct declaration order, collections are
sorted, paths are the ones given on the command line, and no timestamp or absolute path is
added. It contains:

- `source`: path, module, sha256 and line count;
- `target`: the fully qualified target and whether it was found;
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

## Verification

`verify` compiles both programs, type-checks the candidate, and runs both on a deterministic
corpus (the empty invocation, single boundary values, and pairs). A case passes when exit code
and output are identical. `--cases` supplies a JSON array of `{"args": [...]}` objects.

Exit codes: `0` success, `1` build or I/O error, `2` invalid arguments, `4` a counterexample was
found.

## Tests

```sh
v -silent test cmd/tools/vagent_ir/
```
