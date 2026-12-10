# vfs

Read-only filesystem projection of MCP server catalogs, following the design
of [OpenAI's mcpfs](https://github.com/openai/mcpfs). The module has three
layers: catalog types and name encoding, the in-memory namespace tree with a
TTL cache and catalog search, and a connection layer that mounts live servers
and can mirror the mount into a real directory.

## Files and names

One server advertising `foo://a/b/c`, a `demo` skill, and a `do_stuff` tool
projects to:

```text
search
resources/foo/a/b/c
resources/skill/demo/SKILL.md
skills/demo/SKILL.md
skills/demo/references/guide.txt
tools/do_stuff
```

- A URI keeps its scheme, authority, and slash-separated path. Unsafe bytes, a
  literal percent or tilde, and the dot segments `.` and `..` use uppercase
  percent-encoding.
- Empty components become `~empty`. Non-hierarchical URIs get `~opaque` after
  the scheme. Query strings and fragments stay on the final component after
  `~suffix`.
- A resource that is also a parent keeps its own bytes at `~value`.
- Components and paths over their limits become `~sha256-<hex>` and
  `~uri-<hex>` names.
- Skill files are hard-linked: one inode is reachable from both
  `resources/<uri-path>` and `skills/...`. The `skill://` scheme is dropped in
  the skills view; other schemes live below `skills/~scheme/`.
- In a multi-server mount each server also gets a top-level directory. Merged
  namespaces rename collisions to `server:name`, and a server named like a
  namespace or `search` gets a `~server-` prefix.

## Mounting

`vfs.connect(servers []ServerSpec, config Config)` connects every server,
initializes it, discovers its catalog (paginated `tools/list`, `resources/list`,
and `skills/list` when the Skills extension is declared), and returns a `&Vfs`
with the connected clients. `vfs.connect_spec(spec ServerSpec)` connects one
server on its own: a stdio command, or an http(s) endpoint using the
sessionless 2026-07-28 client with a 2025-11-25 fallback. A bearer token is
read from the named environment variable, and that variable is removed from
stdio children's environment.

`&Vfs` implements `io.fs.FS`, `io.fs.ReadDirFS`, `io.fs.ReadFileFS`, and
`io.fs.StatFS`, so `io.fs` helpers work on it directly. Resource reads use the
per-server cache first, then `resources/read`; multipart replies stay as their
JSON content-block array, and skill files are checked against their advertised
SHA-256 digest and size. `Vfs.invoke` runs a tool and selects its result like
mcpfs: errors keep the whole result JSON, `structuredContent` wins, a single
unannotated text block is returned as JSON-encoded text, and anything else is
the content array. `Vfs.search` queries the mounted catalog, and `Vfs.close`
releases the clients.

`Vfs.materialize(dir, options)` mirrors the tree into a real directory with
portable names (literal percent signs and Windows-forbidden bytes are percent-escaped,
device names are prefixed, components are capped, and long Windows paths use the `\\?\` form).
It writes resource bytes, tool descriptors, a search index using portable paths, and a
`.mcpfs.json` manifest that maps every written file back to its MCP URI or tool
name.

## API

- `vfs.build(catalogs []Catalog, limit int) !Tree` projects one or more
  catalogs. `limit` caps the projected node count; zero or less is unlimited.
- `Tree.lookup`, `Tree.readdir`, `Tree.read`, and `Tree.node_count` are the
  read-only filesystem surface.
- `vfs.search(tree, query, filter)` matches a case-insensitive literal
  substring against advertised names and descriptions.
- `vfs.new_cache(config)` is a TTL and capacity bounded URI cache with
  least-recently-used eviction.
- `vfs.connect_spec(spec)` connects one server; `vfs.connect(servers, config)`
  mounts them and returns the `Vfs` and its clients.
- `Vfs.invoke`, `Vfs.search`, `Vfs.materialize`, and `Vfs.close` are the live
  mount operations.
