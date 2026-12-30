module js

import strings

// jsdoc.v implements the JSDoc emission of the V3 JavaScript backend.
//
// It ports the V1 `v.gen.js.JsDoc` model (removed with V1 in 2a7447b5e5):
// synthesized `/** ... */` blocks derived from declaration types, gated by
// `Gen.enable_doc` (off under `-prod` or `-d no_jsdoc`). The emitter itself
// is intentionally free of compiler types so it stays unit-testable: the
// caller passes plain name/type strings collected from the flat AST.

// DocField is one struct field for `@constructor @param {{...}}` output.
pub struct DocField {
	default_value string
pub:
	name string
	typ  string
}

// DocParam is one function parameter for `@param` output.
pub struct DocParam {
pub:
	name        string
	typ         string
	is_variadic bool
}

// DocMethod is one interface method for `@property` output.
pub struct DocMethod {
pub:
	name string
	typ  string
}

// EnumVariant is one enum member with its integer value.
pub struct EnumVariant {
pub:
	name  string
	value int
}

// JsDoc writes JSDoc blocks into its owner's output builder. Gating on
// `enable_doc` lives in `Gen`: every `gen_*` entry point checks the flag
// before calling into `JsDoc`, mirroring the V1 `write`/`writeln` guards.
pub struct JsDoc {
mut:
	out           &strings.Builder = unsafe { nil }
	written_lines int
}

pub fn new_jsdoc(out &strings.Builder) &JsDoc {
	return &JsDoc{
		out: out
	}
}

fn (mut d JsDoc) writeln(s string) {
	d.out.writeln(s)
	d.written_lines++
}

// take_written_lines returns how many lines were emitted since the last call
// and resets the counter. Gen uses it to keep the sourcemap line table in step
// with JSDoc output, which bypasses Gen.writeln.
pub fn (mut d JsDoc) take_written_lines() int {
	lines := d.written_lines
	d.written_lines = 0
	return lines
}

// gen_typ documents a variable with its type, e.g. `/** @type {string} */`.
pub fn (mut d JsDoc) gen_typ(typ string) {
	d.writeln('/** @type {${typ}} */')
}

// gen_const documents a constant, e.g. `/** @constant {number} */`.
pub fn (mut d JsDoc) gen_const(typ string) {
	d.writeln('/** @constant {${typ}} */')
}

// gen_enum documents an enum. Enum values are ints for now.
pub fn (mut d JsDoc) gen_enum() {
	d.writeln('/** @enum {number} */')
}

// gen_fac_fn documents a struct factory function. Struct fields all have
// defaults, so every member is marked optional.
pub fn (mut d JsDoc) gen_fac_fn(fields []DocField) {
	d.writeln('/**')
	d.writeln(' * @constructor')
	mut params := ''
	for i, field in fields {
		if i > 0 {
			params += ', '
		}
		params += '${field.name}?: ${field.typ}'
	}
	d.writeln(' * @param {{${params}}} init')
	d.writeln(' */')
}

// gen_fn documents a function, e.g. `add(a, b)` with `@param` per parameter
// and `@returns`. A deprecated function gains `@deprecated`.
pub fn (mut d JsDoc) gen_fn(name string, params []DocParam, ret string, is_deprecated bool) {
	d.writeln('/**')
	d.writeln(' * @function ${name}')
	if is_deprecated {
		d.writeln(' * @deprecated')
	}
	for param in params {
		if param.is_variadic {
			d.writeln(' * @param {...${param.typ}} ${param.name}')
		} else {
			d.writeln(' * @param {${param.typ}} ${param.name}')
		}
	}
	d.writeln(' * @returns {${ret}}')
	d.writeln(' */')
}

// gen_interface documents an interface as `@interface` + `@typedef` with one
// `@property` per method.
pub fn (mut d JsDoc) gen_interface(name string, methods []DocMethod) {
	d.writeln('/**')
	d.writeln(' * @interface ${name}')
	d.writeln(' * @typedef ${name}')
	for method in methods {
		d.writeln(' * @property {${method.typ}} ${method.name}')
	}
	d.writeln(' */')
}

// gen_namespace documents a module namespace, e.g. `/** @namespace main */`.
pub fn (mut d JsDoc) gen_namespace(name string) {
	d.writeln('/** @namespace ${name} */')
}
