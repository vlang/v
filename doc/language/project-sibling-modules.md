# Project sibling modules

Testing a module on its own preserves imports of its adjacent project modules. For example:

```text
project/
  src/
    main.v
    api/api.v
    api/api_test.v
    config/config.v
```

If `api.v` imports `config`, both `v run src` and `v test src/api` select
`src/config`, ahead of the standard library's `config` module.
The same applies when a `v.mod` at `project/` anchors the project.

The compiler checks modules directly under the project root and beside the importing file
first, followed by adjacent modules inside that project. When the entry directory has no
manifest or checkout boundary, its immediate sibling modules also have local priority.

Sibling directories containing only programs in `module main` do not shadow libraries.
For example, `examples/wasm_codegen/memory.v` imports the standard `wasm` module even though
`examples/wasm/` contains V programs. A file without a module declaration belongs to `main`.

A `v.mod`, `.git`, `.hg`, `.svn`, or `.v.mod.stop` at that entry directory prevents this
local-priority lookup from crossing into a separate project. Explicit search paths, workspace
members, installed dependencies, and the existing ancestor fallback retain their normal order
after project-local candidates. Sources excluded for the target do not make a directory a
local candidate.

If the application defines its own `math` module, an installed dependency that imports
`math` still finds the standard library. With the default search paths, a dependency
outside the application tree can import a module directly under the project root
as a last resort when no other module resolves. This fallback excludes project aliases.
