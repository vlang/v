module wasm

import encoding.leb128
import encoding.utf8.validate

// ComponentSection lists the section ids of the Component Model binary format.
pub enum ComponentSection as u8 {
	custom_section
	core_module_section = 1
	core_instance_section
	core_type_section
	component_section
	instance_section
	alias_section
	type_section
	canon_section
	start_section
	import_section
	export_section
	value_section
}

// max_flat_params is the canonical ABI limit (MAX_FLAT_PARAMS): a function
// whose flattened params exceed it must pass them indirectly via memory. The
// wrapper has no adapter for that, so it does not lift or lower such functions.
const max_flat_params = 16

// component_string is the component valtype code of `string`.
const component_string = u8(0x73)

const core_i32 = u8(NumType.i32_t)

// core_preamble is the magic number and the version of a core module.
const core_preamble = [u8(0x00), 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00]

// ---- core module parsing ----

// CoreReader is a cursor over untrusted bytes. Every read is bounds-checked.
struct CoreReader {
	data []u8
mut:
	pos int
}

fn (r &CoreReader) at_end() bool {
	return r.pos >= r.data.len
}

fn (mut r CoreReader) byte() !u8 {
	if r.at_end() {
		return error('unexpected end')
	}
	r.pos++
	return r.data[r.pos - 1]
}

fn (mut r CoreReader) u32() !u32 {
	val, n := leb128.decode_u32(r.data[r.pos..])
	if n <= 0 {
		return error('invalid LEB128 u32')
	}
	r.pos += n
	return val
}

fn (mut r CoreReader) u64() !u64 {
	val, n := leb128.decode_u64(r.data[r.pos..])
	if n <= 0 {
		return error('invalid LEB128 u64')
	}
	r.pos += n
	return val
}

// count reads the length of a vector or of a byte range. Each element takes at
// least one byte, so a length above the number of remaining bytes is an error.
fn (mut r CoreReader) count() !int {
	n := r.u32()!
	if n > u32(r.data.len - r.pos) {
		return error('length is out of bounds')
	}
	return int(n)
}

fn (mut r CoreReader) bytes() ![]u8 {
	n := r.count()!
	r.pos += n
	return r.data[r.pos - n..r.pos]
}

fn (mut r CoreReader) name() !string {
	s := r.bytes()!.bytestr()
	if !validate.utf8_string(s) {
		return error('a name is not valid UTF-8')
	}
	return s
}

// limits skips the limits of a memory or table and returns their flags:
// 1: has a maximum, 2: shared, 4: 64-bit, 8: custom page size.
fn (mut r CoreReader) limits() !u32 {
	flags := r.u32()!
	if flags > 15 {
		return error('invalid limits')
	}
	r.u64()!
	if flags & 1 != 0 {
		r.u64()!
	}
	if flags & 8 != 0 {
		r.u32()!
	}
	return flags
}

fn (mut r CoreReader) skip_valtype() ! {
	if r.byte()! in [u8(0x63), 0x64] { // (ref null ht), (ref ht)
		for {
			b := r.byte()!
			if b < 0x80 && b != 0x62 { // end of the LEB128 number; 0x62 is `exact`
				break
			}
		}
	}
}

struct CoreFuncType {
	params  []u8
	results []u8
}

// str returns the signature like `(i32, i64) -> (f32)`.
fn (ft CoreFuncType) str() string {
	return '(${core_type_names(ft.params)}) -> (${core_type_names(ft.results)})'
}

fn core_type_names(types []u8) string {
	names := {
		u8(0x7f): 'i32'
		0x7e:     'i64'
		0x7d:     'f32'
		0x7c:     'f64'
	}
	return types.map(names[it] or { '0x${it:x}' }).join(', ')
}

struct CoreExport {
	name string
	kind u8
	idx  int
}

// CoreImport is a function import.
struct CoreImport {
	mod  string
	name string
	typ  int
}

struct CoreModule {
mut:
	types    []CoreFuncType
	imports  []CoreImport
	funcs    []int // type index of each function, imported ones first
	memories []u32 // limits flags of each memory
	exports  []CoreExport
	// unsupported is set when the module uses a type or an import which the
	// wrapper does not model. The other fields are incomplete then.
	unsupported bool
}

// parse_core_module reads the types, imports, functions, memories and exports
// of `core`. It fails for input that is not a well-formed core module, but does
// not validate the contents of the other sections.
fn parse_core_module(core []u8) !CoreModule {
	if core.len < core_preamble.len || core[..core_preamble.len] != core_preamble {
		return error('not a core module')
	}
	mut m := CoreModule{}
	mut defined := 0
	mut bodies := 0
	mut r := CoreReader{
		data: core
		pos:  core_preamble.len
	}
	for !r.at_end() {
		id := r.byte()!
		if id > 13 { // the tag section has the highest id
			return error('unknown section ${id}')
		}
		mut sec := CoreReader{
			data: r.bytes()!
		}
		if m.unsupported && id !in [u8(Section.import_section), u8(Section.function_section),
			u8(Section.code_section)] {
			continue
		}
		match id {
			u8(Section.type_section) {
				m.read_types(mut sec)!
			}
			u8(Section.import_section) {
				m.read_imports(mut sec)!
			}
			u8(Section.function_section) {
				defined = sec.count()!
				if m.unsupported {
					continue
				}
				for _ in 0 .. defined {
					m.funcs << m.read_type_index(mut sec)!
				}
			}
			u8(Section.memory_section) {
				m.read_memories(mut sec)!
			}
			u8(Section.export_section) {
				m.read_exports(mut sec)!
			}
			u8(Section.code_section) {
				bodies = sec.count()!
				continue
			}
			else {
				continue
			}
		}

		if !m.unsupported && !sec.at_end() {
			return error('section ${id} has trailing bytes')
		}
	}
	if defined != bodies {
		return error('${defined} functions have ${bodies} bodies')
	}
	return m
}

fn (mut m CoreModule) read_types(mut r CoreReader) ! {
	for _ in 0 .. r.count()! {
		form := r.byte()!
		if form != 0x60 {
			// Type constructors are one-byte negative LEB128 numbers. The ones of
			// the GC proposal (rec, sub, struct, array) are not modelled.
			if !is_type_code(form) {
				return error('invalid type form')
			}
			m.unsupported = true
			return
		}
		params := m.read_valtypes(mut r)!
		if m.unsupported {
			return
		}
		results := m.read_valtypes(mut r)!
		if m.unsupported {
			return
		}
		m.types << CoreFuncType{
			params:  params
			results: results
		}
	}
}

fn (mut m CoreModule) read_valtypes(mut r CoreReader) ![]u8 {
	mut types := []u8{}
	for _ in 0 .. r.count()! {
		t := r.byte()!
		if t !in [u8(0x7f), 0x7e, 0x7d, 0x7c, 0x7b, 0x70, 0x6f] {
			// typed references can take more than one byte
			if !is_type_code(t) {
				return error('invalid value type')
			}
			m.unsupported = true
			break
		}
		types << t
	}
	return types
}

fn is_type_code(b u8) bool {
	return b >= 0x40 && b < 0x80
}

fn (m &CoreModule) read_type_index(mut r CoreReader) !int {
	idx := r.u32()!
	if idx >= u32(m.types.len) {
		return error('unknown type')
	}
	return int(idx)
}

// read_imports also reads the names and descriptors of a module which is already
// known to be unsupported, since duplicate names have to be found there too.
fn (mut m CoreModule) read_imports(mut r CoreReader) ! {
	mut seen := map[string]bool{}
	for _ in 0 .. r.count()! {
		mod := r.name()!
		name := r.name()!
		key := '${mod.len}:${mod}${name}'
		if key in seen {
			return error('components do not allow modules with duplicate imports')
		}
		seen[key] = true
		kind := r.byte()!
		match kind {
			0 { // function
				if m.unsupported {
					r.u32()!
					continue
				}
				typ := m.read_type_index(mut r)!
				m.imports << CoreImport{mod, name, typ}
				m.funcs << typ
				continue
			}
			1 { // table
				r.skip_valtype()!
				r.limits()!
			}
			2 { // memory
				r.limits()!
			}
			3 { // global
				r.skip_valtype()!
				r.byte()! // mutability
			}
			4 { // tag
				r.byte()! // attribute
				r.u32()!
			}
			else { // a later addition of unknown size
				m.unsupported = true
				return
			}
		}

		m.unsupported = true
	}
}

fn (mut m CoreModule) read_memories(mut r CoreReader) ! {
	for _ in 0 .. r.count()! {
		m.memories << r.limits()!
	}
}

fn (mut m CoreModule) read_exports(mut r CoreReader) ! {
	for _ in 0 .. r.count()! {
		name := r.name()!
		kind := r.byte()!
		idx := r.u32()!
		if (kind == 0 && idx >= u32(m.funcs.len)) || (kind == 2 && idx >= u32(m.memories.len)) {
			return error('export of an unknown item')
		}
		m.exports << CoreExport{name, kind, int(idx)}
	}
}

// func_type returns the signature of the exported function `e`.
fn (m &CoreModule) func_type(e CoreExport) CoreFuncType {
	return m.types[m.funcs[e.idx]]
}

// find_func returns the exported function with the given name.
fn (m &CoreModule) find_func(name string) ?CoreExport {
	for e in m.exports {
		if e.kind == 0 && e.name == name {
			return e
		}
	}
	return none
}

// string_memory returns the name of the exported memory for string lifts, which
// must be a plain 32-bit one. The name `memory` is preferred.
fn (m &CoreModule) string_memory() ?string {
	mut found := ?string(none)
	for e in m.exports {
		if e.kind == 2 && m.memories[e.idx] & ~u32(1) == 0 {
			if e.name == 'memory' {
				return e.name
			}
			if found == none {
				found = e.name
			}
		}
	}
	return found
}

// realloc_adapter returns the name of the export with the signature of the
// canonical `realloc`: `cabi_realloc`, or else `realloc`.
fn (m &CoreModule) realloc_adapter() ?string {
	for name in ['cabi_realloc', 'realloc'] {
		for e in m.exports {
			if e.kind == 0 && e.name == name {
				ft := m.func_type(e)
				if ft.params == [core_i32, core_i32, core_i32, core_i32]
					&& ft.results == [core_i32] {
					return name
				}
			}
		}
	}
	return none
}

// ---- types ----

fn core_to_component_valtype(ct u8) ?u8 {
	return match ct {
		0x7f { 0x7a } // i32 -> s32
		0x7e { 0x78 } // i64 -> s64
		0x7d { 0x76 } // f32
		0x7c { 0x75 } // f64
		else { none }
	}
}

// flatten_component_params returns the core params which the canonical ABI
// passes for `comp_params`: two i32s (ptr, len) for a string and one value for
// every other primitive type. It returns none for other types.
fn flatten_component_params(comp_params []u8) ?[]u8 {
	mut flat := []u8{cap: comp_params.len}
	for c in comp_params {
		match c {
			component_string { flat << [core_i32, core_i32] }
			// bool, s8, u8, s16, u16, s32, u32, char
			0x7f, 0x7e, 0x7d, 0x7c, 0x7b, 0x7a, 0x79, 0x74 { flat << core_i32 }
			0x78, 0x77 { flat << u8(NumType.i64_t) }
			0x76 { flat << u8(NumType.f32_t) }
			0x75 { flat << u8(NumType.f64_t) }
			else { return none }
		}
	}
	return flat
}

// numeric_signature describes the core function `ft` as a component function
// with params `p0`, `p1`, .. of the matching numeric types. It returns none
// when that is not possible.
fn numeric_signature(name string, ft CoreFuncType) ?CabiStringExport {
	if ft.params.len > max_flat_params || ft.results.len > 1 {
		return none
	}
	mut sig := CabiStringExport{
		wit_name:     name
		core_params:  ft.params
		core_results: ft.results
	}
	for i, p in ft.params {
		sig.comp_params << core_to_component_valtype(p)?
		sig.comp_labels << 'p${i}'
	}
	for r in ft.results {
		sig.comp_results << core_to_component_valtype(r)?
	}
	return sig
}

// lowered returns the core signature that the canonical ABI gives the component
// signature of `spec`. It fails when that is invalid or not supported.
fn (spec &CabiStringExport) lowered() !CoreFuncType {
	if spec.comp_labels.len != spec.comp_params.len {
		return error('the numbers of parameter names and types differ')
	}
	if spec.comp_results.len > 1 {
		return error('there is more than one result')
	}
	mut seen := map[string]bool{}
	for label in spec.comp_labels {
		if !claim_label(label, mut seen) {
			return error('the parameter name `${label}` is invalid or not unique')
		}
	}
	params := flatten_component_params(spec.comp_params) or {
		return error('a parameter type is not supported')
	}
	if params.len > max_flat_params {
		return error('the parameters need ${params.len} core values (a string needs two), but at most ${max_flat_params} are supported')
	}
	// A string result is returned as a pointer to its (ptr, len) pair.
	results := if spec.comp_results == [component_string] {
		[core_i32]
	} else {
		flatten_component_params(spec.comp_results) or {
			return error('the result type is not supported')
		}
	}
	return CoreFuncType{params, results}
}

// describes reports whether `spec` is valid and lowers to the core signature `ft`.
fn (spec &CabiStringExport) describes(ft CoreFuncType) bool {
	lowered := spec.lowered() or { return false }
	return lowered == ft && spec.core_params == ft.params && spec.core_results == ft.results
}

// ---- names ----

// sanitize_component_label maps an arbitrary core module or field name to a
// valid Component Model label tail: lowercase kebab-case over `[0-9a-z-]`
// where every run of unsupported bytes collapses to a single `-`. The result
// always starts with a letter (`h` fallback), so joining two results with `-`
// stays a valid label. Not all tools accept words that start with a digit, so
// there is no `-` in front of one. Uniqueness across imports is carried by the
// `imp<idx>` prefix added by component_host_import_name, not by this mapping.
fn sanitize_component_label(s string) string {
	mut out := []u8{}
	mut dash := false
	for c in s {
		if out.len >= 1000 {
			break // names have a length limit
		}
		if !c.is_alnum() {
			dash = true
			continue
		}
		if c.is_digit() {
			if out.len == 0 {
				out << `h`
			}
		} else if dash && out.len > 0 {
			out << `-`
		}
		dash = false
		out << if c.is_capital() { c + 32 } else { c }
	}
	return if out.len == 0 { 'h' } else { out.bytestr() }
}

// component_host_import_name builds the component-level import name for the
// `idx`-th forwarded core function import from core module `mod`, field
// `name`. The name is `imp<idx>-<mod>-<field>` after sanitization, which is a
// valid plain `label`: it starts with a letter and only joins valid labels
// with `-`. The `imp<idx>` prefix also makes the names strongly unique: the
// canonical form (hyphens stripped, acronyms lowercased) is `imp` + the
// decimal index + the stripped base, and the stripped base always starts
// with a letter, so two canonical forms can only match when the indices
// match - and the index is unique per import. The original `mod`/`name` are
// kept verbatim in the core-instance bindings.
fn component_host_import_name(idx int, mod string, field string) string {
	return 'imp${idx}-${sanitize_component_label(mod)}-${sanitize_component_label(field)}'
}

// is_component_label reports whether `s` parses as a Component Model `label`:
// hyphen-separated runs of `[0-9a-z]+` or `[0-9A-Z]+`, starting with a letter.
fn is_component_label(s string) bool {
	if s == '' {
		return false
	}
	if s[0] == 45 || s[s.len - 1] == 45 {
		return false
	}
	parts := s.split('-')
	for i, p in parts {
		if !is_label_fragment(p, i == 0) {
			return false
		}
	}
	return true
}

fn is_label_fragment(f string, first bool) bool {
	if f == '' {
		return false
	}
	mut lower := 0
	mut upper := 0
	for i in 0 .. f.len {
		c := f[i]
		if c >= 97 && c <= 122 {
			lower++
		} else if c >= 65 && c <= 90 {
			upper++
		} else if c >= 48 && c <= 57 {
			if first && i == 0 {
				return false
			}
		} else {
			return false
		}
	}
	if lower > 0 && upper > 0 {
		return false
	}
	return true
}

// canonical_component_label canonicalizes `s` per the Component Model
// strong-uniqueness rule: strip `-` and lowercase ASCII capitals. Two names
// in one scope are strongly unique iff their canonical forms differ.
fn canonical_component_label(s string) string {
	mut out := []u8{cap: s.len}
	for i in 0 .. s.len {
		c := s[i]
		if c == 45 {
			continue
		}
		if c >= 65 && c <= 90 {
			out << c + 32
		} else {
			out << c
		}
	}
	return out.bytestr()
}

// is_internal_core_export reports whether a core func export is a toolchain
// internal (the canonical allocator, the WASI `_start` command entry, or a
// `__`-prefixed runtime helper such as `__v_alloc`) rather than a guest API:
// such exports are never lifted to component exports.
fn is_internal_core_export(name string) bool {
	return name in ['cabi_realloc', '_start'] || name.starts_with('__')
}

// claim_label reserves the component name `ename` in `seen`. It returns false for
// a name that is not a valid Component Model label (e.g. `add_one`, because of
// the underscore) or that is a canonical duplicate of a reserved one (the
// Component Model requires strong uniqueness: canonical forms must differ).
fn claim_label(ename string, mut seen map[string]bool) bool {
	if !is_component_label(ename) {
		return false
	}
	canon := canonical_component_label(ename)
	if canon in seen {
		return false
	}
	seen[canon] = true
	return true
}

// ---- encoding ----

fn write_u32(mut out []u8, val int) {
	out << leb128.encode_u32(u32(val))
}

fn write_name(mut out []u8, name string) {
	write_u32(mut out, name.len)
	out << name.bytes()
}

fn write_section(mut out []u8, id ComponentSection, payload []u8) {
	out << u8(id)
	write_u32(mut out, payload.len)
	out << payload
}

fn write_func_type(mut out []u8, sig CabiStringExport) {
	out << 0x40 // functype
	write_u32(mut out, sig.comp_params.len)
	for i, p in sig.comp_params {
		write_name(mut out, sig.comp_labels[i])
		out << p
	}
	if sig.comp_results.len == 0 {
		out << [u8(0x01), 0x00]
	} else {
		out << [u8(0x00), sig.comp_results[0]]
	}
}

// write_core_alias aliases the export `name` of core instance `instance` to the
// next index of its core sort (0: func, 2: memory).
fn write_core_alias(mut out []u8, sort u8, instance int, name string) {
	out << [u8(0x00), sort, 0x01]
	write_u32(mut out, instance)
	write_name(mut out, name)
}

// plain_component embeds `core` without an instance, imports or exports.
fn plain_component(core []u8) []u8 {
	mut out := component_preamble()
	write_section(mut out, .core_module_section, core)
	return out
}

// ---- public API ----

// wrap_core_module wraps the core module `core` into a WebAssembly component.
//
// Every exported function with numeric params and at most one numeric result is
// lifted to a component export of the same name. Core types have no sign, so
// i32 and i64 become s32 and s64; params are named `p0`, `p1`, ..
// An export is not lifted when it has more than 16 params or another type, when
// it is internal (`cabi_realloc`, `_start`, names starting with `__`), or when
// its name is not a Component Model label: words of letters and digits,
// separated by `-`. `add-one` is a label, `add_one` is not. Such exports can
// only be used inside the core module. Nothing calls an exported `_initialize`.
//
// Core imports must be functions with numeric signatures too. Each one becomes
// a component import `imp<idx>-<mod>-<field>`, for example
// `imp0-wasi-snapshot-preview1-fd-write`. These are raw numeric functions: for a
// param that is a pointer, the host gets a number, but not the memory it points to.
//
// When no export can be lifted, or when the module uses imports or types that
// cannot be expressed (e.g. an imported memory or GC types), the result is a
// component that only embeds the core module, with no imports and no exports.
// It then ends with the bytes of `core`; otherwise other sections follow them.
//
// The result is empty when `core` is not a core module, is malformed, or imports
// the same name twice, which the Component Model does not allow.
// Function bodies are not validated.
pub fn wrap_core_module(core []u8) []u8 {
	return wrap_core_module_strings(core, map[string]CabiStringExport{})
}

// CabiStringExport describes a core export with WIT-known string params
// and/or a string result. comp_params/comp_labels describe the component
// function type, comp_results its (zero or one) results, as the codes of
// primitive component valtypes (0x73 is `string`); core_params and
// core_results give the core wasm signature the export must have to be lifted,
// which is the canonical ABI lowering of the component one (string params
// expand to two i32s; a string result is the canonical indirect single i32
// pointer to an 8-byte (ptr, len) pair).
pub struct CabiStringExport {
pub mut:
	wit_name     string
	comp_params  []u8
	comp_labels  []string
	comp_results []u8
	core_params  []u8
	core_results []u8
}

// LiftedExport is a core export together with its component signature.
struct LiftedExport {
	core_name string
	sig       CabiStringExport
}

// lift_exports selects the exports of `m` that become component exports.
fn lift_exports(m CoreModule, string_exports map[string]CabiStringExport, has_memory bool, realloc string) []LiftedExport {
	mut lifted := []LiftedExport{}
	mut seen := map[string]bool{}
	for e in m.exports {
		if e.kind != 0 || e.name == realloc || is_internal_core_export(e.name) {
			continue
		}
		ft := m.func_type(e)
		mut sig := CabiStringExport{}
		if spec := string_exports[e.name] {
			string_param := component_string in spec.comp_params
			if (string_param && realloc == '')
				|| ((string_param || component_string in spec.comp_results) && !has_memory)
				|| !spec.describes(ft) {
				continue
			}
			sig = spec
		} else {
			sig = numeric_signature(e.name, ft) or { continue }
		}
		if claim_label(sig.wit_name, mut seen) {
			lifted << LiftedExport{e.name, sig}
		}
	}
	return lifted
}

// wrap_core_module_strings wraps a core module like wrap_core_module, except
// that the core exports listed in string_exports (by core name) are lifted with
// the given component signature and exported under their WIT name.
//
// A string param needs an exported 32-bit memory and the canonical allocator
// `(old_ptr, old_size, align, new_size i32) -> i32`, exported as `cabi_realloc`
// or `realloc`; a string result needs only the memory. A listed export is not
// lifted at all when they are missing, when its description is invalid (see
// CabiStringExport), or when it does not match the signature of the core export.
//
// Known limitations: string results are not freed, they must stay valid after
// the call (there is no post-return function). Composite types (lists, records,
// variants, options/results, tuples, maps) are not supported.
pub fn wrap_core_module_strings(core []u8, string_exports map[string]CabiStringExport) []u8 {
	m := parse_core_module(core) or { return []u8{} }
	if m.unsupported {
		return plain_component(core)
	}
	lifted := lift_exports(m, string_exports, m.string_memory() != none, m.realloc_adapter() or {
		''
	})
	if lifted.len == 0 {
		return plain_component(core)
	}
	return encode_component(core, m, lifted) or { plain_component(core) }
}

// wrap_core_module_exports wraps a core module like wrap_core_module, but the
// component exports exactly the functions of `exports`. It returns an error that
// says why when one of them cannot be lifted, or when `core` is not supported.
//
// The core function of each export has its `wit_name`, or else that name with `_`
// in place of `-`. Its signature has to be the canonical ABI lowering of the
// component one. `core_params` and `core_results` are ignored. Strings have the same
// requirements and limitations as in wrap_core_module_strings.
pub fn wrap_core_module_exports(core []u8, exports []CabiStringExport) ![]u8 {
	m := parse_core_module(core) or { return error('invalid core module: ${err.msg()}') }
	if m.unsupported {
		return error('the core module has types, or imports other than functions, that are not supported')
	}
	mut lifted := []LiftedExport{cap: exports.len}
	mut seen := map[string]bool{}
	for sig in exports {
		if !claim_label(sig.wit_name, mut seen) {
			return error('the export name `${sig.wit_name}` is invalid or not unique')
		}
		lifted << m.lift_export(sig) or {
			return error('cannot export `${sig.wit_name}`: ${err.msg()}')
		}
	}
	return encode_component(core, m, lifted)
}

// lift_export finds the core function for `sig` and checks that it can be lifted.
fn (m &CoreModule) lift_export(sig CabiStringExport) !LiftedExport {
	e := m.find_func(sig.wit_name) or {
		m.find_func(sig.wit_name.replace('-', '_')) or {
			return error('the core module does not export a function with this name')
		}
	}
	lowered := sig.lowered()!
	if m.func_type(e) != lowered {
		return error('its type needs the core signature `${lowered}`, but `${e.name}` has `${m.func_type(e)}`')
	}
	string_param := component_string in sig.comp_params
	if (string_param || component_string in sig.comp_results) && m.string_memory() == none {
		return error('strings need an exported 32-bit memory')
	}
	if string_param && m.realloc_adapter() == none {
		return error('string parameters need an exported `cabi_realloc` function')
	}
	return LiftedExport{e.name, sig}
}

// encode_component builds the component. It fails when a core import does not have a
// numeric signature.
fn encode_component(core []u8, m CoreModule, lifted []LiftedExport) ![]u8 {
	// Host functions are component imports. They are lowered to core functions,
	// which are bundled into one core instance per imported module name.
	n_imp := m.imports.len
	mut types := []u8{}
	mut imports := []u8{}
	mut lowers := []u8{}
	write_u32(mut types, n_imp + lifted.len)
	write_u32(mut imports, n_imp)
	write_u32(mut lowers, n_imp)
	mut mod_imports := map[string][]int{} // in order of insertion
	for i, imp in m.imports {
		mod_imports[imp.mod] << i
		sig := numeric_signature(component_host_import_name(i, imp.mod, imp.name),
			m.types[imp.typ]) or {
			return error('the signature of the core import `${imp.mod}.${imp.name}` is not supported')
		}
		write_func_type(mut types, sig)
		imports << 0x00 // plain name
		write_name(mut imports, sig.wit_name)
		imports << 0x01 // func sort
		write_u32(mut imports, i) // type index
		lowers << [u8(0x01), 0x00] // lower func
		write_u32(mut lowers, i)
		lowers << 0x00 // no options
	}
	mut instances := []u8{}
	write_u32(mut instances, mod_imports.len + 1)
	for _, idxs in mod_imports {
		instances << 0x01 // inline exports
		write_u32(mut instances, idxs.len)
		for idx in idxs {
			write_name(mut instances, m.imports[idx].name)
			instances << 0x00 // core func sort
			write_u32(mut instances, idx)
		}
	}
	instances << [u8(0x00), 0x00] // instantiate module 0
	write_u32(mut instances, mod_imports.len)
	mut main_instance := 0
	for mod, _ in mod_imports {
		write_name(mut instances, mod)
		instances << 0x12 // instance sort
		write_u32(mut instances, main_instance)
		main_instance++
	}
	// The core functions are the lowered imports, the lifted exports and the
	// realloc adapter, in this order. The memory has an index space of its own.
	mut needs_memory := false
	mut needs_realloc := false
	mut lifts := []u8{}
	mut exports := []u8{}
	write_u32(mut lifts, lifted.len)
	write_u32(mut exports, lifted.len)
	for i, l in lifted {
		write_func_type(mut types, l.sig)
		lifts << [u8(0x00), 0x00] // lift func
		write_u32(mut lifts, n_imp + i) // core func index
		if component_string in l.sig.comp_params {
			needs_memory = true
			needs_realloc = true
			lifts << [u8(2), 0x03, 0, 0x04] // 2 options: memory 0 and realloc
			write_u32(mut lifts, n_imp + lifted.len)
		} else if component_string in l.sig.comp_results {
			needs_memory = true
			lifts << [u8(1), 0x03, 0] // 1 option: memory 0
		} else {
			lifts << 0x00 // no options
		}
		write_u32(mut lifts, n_imp + i) // type index
		exports << 0x00 // plain name
		write_name(mut exports, l.sig.wit_name)
		exports << 0x01 // func sort
		write_u32(mut exports, n_imp + i)
		exports << 0x00 // no explicit type
	}
	mut aliases := []u8{}
	write_u32(mut aliases, lifted.len + int(needs_realloc) + int(needs_memory))
	for l in lifted {
		write_core_alias(mut aliases, 0x00, main_instance, l.core_name)
	}
	if needs_realloc {
		write_core_alias(mut aliases, 0x00, main_instance, m.realloc_adapter() or { '' })
	}
	if needs_memory {
		write_core_alias(mut aliases, 0x02, main_instance, m.string_memory() or { '' })
	}
	mut out := component_preamble()
	write_section(mut out, .type_section, types)
	write_section(mut out, .core_module_section, core)
	if n_imp > 0 {
		write_section(mut out, .import_section, imports)
		write_section(mut out, .canon_section, lowers)
	}
	write_section(mut out, .core_instance_section, instances)
	write_section(mut out, .alias_section, aliases)
	write_section(mut out, .canon_section, lifts)
	write_section(mut out, .export_section, exports)
	return out
}

// component_preamble returns the first 8 bytes of every component: the magic
// number, the version and the layer that tells it apart from a core module.
pub fn component_preamble() []u8 {
	return [u8(0x00), 0x61, 0x73, 0x6d, 0x0d, 0x00, 0x01, 0x00]
}

// is_component reports whether `bytes` starts with the preamble of a component.
// It does not validate the rest.
pub fn is_component(bytes []u8) bool {
	return bytes.len >= 8 && bytes[..8] == component_preamble()
}
