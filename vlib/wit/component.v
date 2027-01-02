module wit

import wasm

// component_type_codes are the component valtypes of the types that can be lifted.
const component_type_codes = {
	'bool':   u8(0x7f)
	's8':     0x7e
	'u8':     0x7d
	's16':    0x7c
	'u16':    0x7b
	's32':    0x7a
	'u32':    0x79
	's64':    0x78
	'u64':    0x77
	'f32':    0x76
	'f64':    0x75
	'char':   0x74
	'string': 0x73
}

// wrap_component wraps the core module `core` into a component for a world of `doc`. An
// empty `world` selects the only world of the document.
//
// The component exports exactly the functions that the world exports, with their WIT names,
// parameter names and types. The core function of the WIT export `add-one` is `add-one`, or
// else `add_one`. Parameters and results can have primitive types, `string`, and aliases of
// these. See `wasm.wrap_core_module_exports` for what the core module has to provide.
//
// Everything that the component could not provide is an error: functions with other types,
// `async` functions, more than 16 core parameters (a string needs two), interface exports,
// imports and `include`s of the world, and core functions that are missing or have a
// signature that does not match.
//
// The imports of the core module are not part of the world. They become component imports
// with names like `imp0-wasi-snapshot-preview1-fd-write`, as in `wasm.wrap_core_module`.
pub fn wrap_component(core []u8, doc WitDoc, world string) ![]u8 {
	r := resolve(doc, false)!
	index := r.select_world(world)!
	w := doc.worlds[index]
	if w.includes.len > 0 {
		path := w.includes[0].path
		return unsupported(path.pos, '`include ${path}`')
	}
	if w.imports.len > 0 {
		return unsupported(w.imports[0].pos, 'the import `${w.imports[0].label()}`')
	}
	mut exports := []wasm.CabiStringExport{cap: w.exports.len}
	for e in w.exports {
		f := e.func or {
			return unsupported(e.pos, 'the export of the interface `${e.label()}`')
		}
		exports << r.lift_signature(r.world_scopes[index], e.name, f)!
	}
	return wasm.wrap_core_module_exports(core, exports) or {
		wit_error(w.pos, 'error_component', err.msg())
	}
}

fn unsupported(pos WitPos, what string) IError {
	return wit_error(pos, 'error_unsupported', '${what} is not supported in components')
}

// label returns the name or the path of an import or export.
fn (e WitExtern) label() string {
	return if path := e.path { path.str() } else { e.name }
}

fn (r Resolver) select_world(name string) !int {
	if name != '' {
		return r.worlds[name] or {
			return wit_error(WitPos{}, 'error_unknown_world', 'unknown world `${name}`')
		}
	}
	if r.doc.worlds.len != 1 {
		return wit_error(WitPos{}, 'error_unknown_world', 'the document has ${r.doc.worlds.len} worlds, so the name of one is needed')
	}
	return 0
}

// lift_signature returns the component signature of the function `f`, which is exported as
// `name`.
fn (r Resolver) lift_signature(scope int, name string, f WitFunc) !wasm.CabiStringExport {
	if f.is_async {
		return unsupported(f.pos, 'the async function `${name}`')
	}
	mut sig := wasm.CabiStringExport{
		wit_name: name
	}
	for p in f.params {
		sig.comp_labels << p.name
		sig.comp_params << r.component_type(scope, p.typ) or {
			return unsupported(p.pos, 'the type `${p.typ}` of the parameter `${p.name}` of `${name}`')
		}
	}
	for t in f.results {
		sig.comp_results << r.component_type(scope, t) or {
			return unsupported(t.pos, 'the result type `${t}` of `${name}`')
		}
	}
	return sig
}

// component_type returns the component valtype of a primitive type, a string or an alias
// of these.
fn (r Resolver) component_type(scope int, t WitType) ?u8 {
	mut typ := t
	if t.kind == .named {
		index := r.lookup(scope, t.name, t.pos) or { return none }
		alias := r.decls[r.origin(index)].item.type_def?
		typ = alias.typ
	}
	if typ.kind != .prim {
		return none
	}
	return component_type_codes[typ.prim] or { none }
}
