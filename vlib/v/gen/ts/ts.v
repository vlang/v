module ts

import v.flat
import v.types
import v.gen.js

// ts.v is the V3 TypeScript backend. It reuses the JavaScript emitter
// (`v.gen.js.Gen`) in TypeScript mode, which adds explicit type annotations
// to function signatures and `let` bindings; the emitted JSDoc blocks are
// valid TSDoc unchanged. Deeper TypeScript-specific output (interfaces for
// structs, enums, modules as namespaces) belongs here as the backend grows,
// as do `.ts.v` sources and a `TS.` interop namespace, which currently reuse
// the JS backend's `.js.v` files and `JS.` namespace.

// ts_file_extension is the default output extension the driver uses.
pub const ts_file_extension = '.ts'

// new_gen builds the shared JS/TS emitter in TypeScript mode. JSDoc stays
// enabled; the driver flips `enable_doc` off under `-prod` or `-d no_jsdoc`.
pub fn new_gen(a &flat.FlatAst, tc &types.TypeChecker, used_fns map[string]bool) &js.Gen {
	mut g := js.Gen.new(a, tc, used_fns)
	g.is_typescript = true
	return g
}
