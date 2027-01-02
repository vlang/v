module c

import os
import v.flat
import v.gen.c.naming { sum_field_name }
import v.pref
import v.types { unalias_type }
import strings

const struct_init_option_source_type = flat.source_type_id('__v_option')
const struct_init_union_source_type = flat.source_type_id('union')
const cgen_embed_file_data_source_type = flat.source_type_id('embed_file.EmbedFileData')

// fixed_array_default_loop_threshold bounds how many uniform element defaults
// are unrolled into a stack compound literal before switching to a C loop.
const fixed_array_default_loop_threshold = 16

struct PromotedStructInitField {
	root       string
	root_type  u32
	owner      u32
	designator string
	typ        types.Type
}

// c_field_name supports c field name handling for c.
fn c_field_name(name string) string {
	if name.starts_with('&') {
		return c_field_name(name[1..])
	}
	if name.starts_with('ptr') && name.len > 3 && name[3..].contains('__') {
		return c_name(name[3..])
	}
	if name.starts_with('ptr') && name.len > 3 && name[3..].contains('.') {
		return c_name(name[3..])
	}
	return c_name(name)
}

// field_c_name preserves the external spelling of C aggregate members.
// V fields still use the normal identifier mangling, even through aliases.
// The anonymous structs and unions declared in C structs keep it too.
fn (g &FlatGen) field_c_name(owner &types.Type, field string) string {
	base := cgen_unalias_unwrap_all_pointers(owner)
	if base is types.Struct && (flat.source_type_query(base.source_type_id()).has(.c_prefix)
		|| (g.c_anon_struct_ids.len > 0 && base.source_type_id() in g.c_anon_struct_ids)) {
		return if field.starts_with('@') { field[1..] } else { field }
	}
	return g.cname(field)
}

// init_field_c_name resolves initializer owners so C members retain their spelling.
fn (g &FlatGen) init_field_c_name(owner_id u32, field string) string {
	base := cgen_unalias_unwrap_all_pointers(g.tc.parse_type(owner_id))
	if base is types.Struct && (flat.source_type_query(base.source_type_id()).has(.c_prefix)
		|| (g.c_anon_struct_ids.len > 0 && base.source_type_id() in g.c_anon_struct_ids)) {
		return if field.starts_with('@') { field[1..] } else { field }
	}
	return c_field_name(field)
}

// struct_init_fields_key returns the key under which the initialized struct's checked fields
// (and their concrete types) live. For a bare generic literal that adopts a concrete instance
// (`Box{..}` where `Box[int]` is expected) that is the instance key `Box[int]`; the bare `Box`
// entry is removed by monomorphization, so field-type lookups and omitted default-field
// emission must use the instance key or they miss fields like `items []T` (leaving invalid
// zeroed array/map metadata). Falls back to the given key for non-generic structs.
fn (g &FlatGen) struct_init_fields_key(type_name_id u32, fallback_id u32) u32 {
	if inst_source_id := g.generic_struct_init_instance_name(type_name_id) {
		if inst_source_id in g.tc.structs {
			return inst_source_id
		}
	}
	// Resolve a module-local alias before consulting an unqualified short-name
	// fallback. Otherwise `sgl_like.Context = C.sgl_context` can borrow omitted
	// defaults from an unrelated imported `gg.Context`.
	if info := g.find_struct_decl(type_name_id) {
		if info.full_name in g.tc.structs {
			// A main-module type is bare-keyed (`full_name == short`); keep the
			// explicit `main.` qualifier so downstream field lookups resolve to it
			// rather than a same-named imported struct.
			if flat.source_type_query(type_name_id).has(.main_prefix) && !flat.source_type_shape(info.full_name).has(.dotted) {
				return type_name_id
			}
			return info.full_name
		}
	}
	if fallback_id in g.tc.structs {
		return fallback_id
	}
	if flat.source_type_shape(type_name_id).has(.bracketed) {
		ct := g.tc.c_type(g.tc.parse_type(type_name_id))
		for registry_candidate_id, _ in g.tc.structs {
			if g.tc.c_type(g.tc.parse_type(registry_candidate_id)) == ct {
				return registry_candidate_id
			}
		}
	}
	return fallback_id
}

fn (g &FlatGen) struct_init_lookup_type_name(type_name_id u32) u32 {
	if flat.source_type_shape(type_name_id).has(.bracketed) {
		return type_name_id
	}
	typ := g.tc.parse_type(type_name_id)
	match typ {
		types.Alias {
			return struct_init_unaliased_type_name(typ.base_type, type_name_id)
		}
		types.Struct {
			// Preserve an explicit `main.` qualifier when `parse_type` collapses it to
			// the bare short name: resolving that short name later in an imported
			// module's codegen context can otherwise borrow a same-named imported
			// struct (`struct Context { veb.Context }`).
			if flat.source_type_query(type_name_id).has(.main_prefix) && !flat.source_type_shape(typ.source_type_id()).has(.dotted) {
				return type_name_id
			}
			return typ.source_type_id()
		}
		else {}
	}

	return type_name_id
}

fn struct_init_unaliased_type_name(typ &types.Type, fallback_id u32) u32 {
	if typ is types.Alias {
		return struct_init_unaliased_type_name(typ.base_type, fallback_id)
	}
	name_id := typ.source_type_id()
	return if name_id != 0 && name_id !in [flat.source_type_unknown, flat.source_type_void] {
		name_id
	} else {
		fallback_id
	}
}

fn (mut g FlatGen) gen_struct_field_expr(value_id flat.NodeId, expected types.Type) {
	// A pointer-to-function field stores the address of a function-value slot, not
	// the callable itself. Let expected-type generation retain the source `&`.
	if !fn_type_is_pointer(expected) {
		if call_name := g.callback_direct_fn_value_name(value_id, expected) {
			g.write(g.callback_c_fn_name(call_name))
			return
		}
		if g.gen_callback_fn_value_for_expected_type(value_id, expected) {
			return
		}
	}
	if g.gen_interface_pointer_value_expr(value_id, expected) {
		return
	}
	if g.gen_pointer_value_struct_field(value_id, expected) {
		return
	}
	// A `mut opt ?T` parameter is stored as `__Vo_T*` in C. Struct fields
	// hold the option value itself, so read through that ABI pointer before the
	// generic optional conversion path treats it as an already-materialized
	// option.
	if g.gen_current_mut_param_value_read(value_id, unalias_type(expected)) {
		return
	}
	if g.gen_optional_arg(value_id, expected) {
		return
	}
	g.gen_expr_with_expected_type(value_id, expected)
}

fn is_anonymous_struct_type_name(name_id u32) bool {
	query := flat.source_type_query(flat.source_type_syntax(name_id).unqualified())
	return query.has(.anon_struct_prefix) || query.has(.anon_union_prefix)
}

fn struct_init_has_main_type_lock(type_name string) bool {
	type_id := flat.source_type_id(type_name)
	return flat.source_type_syntax(type_id).main_unlocked() != type_id
}

fn (mut g FlatGen) struct_init_effective_type_name(id flat.NodeId, node flat.Node) u32 {
	if node.typ == node.source_value_id() {
		shape := flat.source_type_shape(node.typ)
		if shape.has(.option_type) || shape.has(.result_type) {
			// Lowered option/result literals carry their authoritative wrapper type on
			// the synthetic node; they have no checker-side expression entry to refine it.
			return node.typ
		}
		if shape.has(.bracketed) && shape.has(.dotted) {
			// A specialized clone's explicit type annotation is newer than the
			// checker's expression cache and can retain nested main-module locks.
			return node.typ
		}
	}
	if flat.source_type_syntax(node.source_value_id()).main_unlocked() != node.source_value_id() {
		// Monomorphization pins a caller-owned program type with `main.` when the
		// generic declaration's module has a same-named type. The lock can be nested
		// in a container (`Box[map[Key]main.Context]`), and the expression type predates
		// that clone, so it must not replace the explicit spelling.
		return node.source_value_id()
	}
	if node.source_value_id() == flat.source_type_id('struct') || node.source_value_id() == struct_init_union_source_type {
		expected := types.unwrap_pointer(g.expected_expr_type)
		if expected is types.Struct && is_anonymous_struct_type_name(expected.source_type_id()) {
			return expected.source_type_id()
		}
	}
	// Selectively imported generic literals retain their short source spelling
	// (`Box[int]{}`), while the checker records the authoritative qualified type
	// (`geometry.Box[int]`) for this expression.
	source_base := flat.source_type_syntax(flat.source_type_syntax(flat.source_type_syntax(node.source_value_id()).source_wrapper_base()).generic_base()).unqualified()
	if source_base != 0 {
		resolved := g.tc.expr_type(id) or { g.body_resolve_type(id) }
		resolved_value := unalias_type(types.unwrap_pointer(resolved))
		if resolved_value is types.Struct
			&& flat.source_type_syntax(flat.source_type_syntax(resolved_value.source_type_id()).generic_base()).unqualified() == source_base {
			return resolved.source_type_id()
		}
	}
	// A bare literal can collide with an imported type of the same short name.
	// The checker has already resolved the surrounding expected type, so retain
	// its qualified name instead of letting cgen's global short-name fallback
	// select an unrelated declaration (for example gg.Size vs ui.Size).
	if node.source_value_id() != 0 && !flat.source_type_shape(node.source_value_id()).has(.dotted) {
		expected := g.value_unalias_type(types.unwrap_pointer(g.expected_expr_type))
		if expected is types.Struct && flat.source_type_syntax(expected.source_type_id()).unqualified() == node.source_value_id() {
			return expected.source_type_id()
		}
	}
	// A qualified source literal can still use an import alias (`token.File{}`),
	// while the expected type already carries the canonical module selected by
	// the checker. This is especially important for fallback literals in `or`
	// blocks, whose transformed node may no longer have a cached expression type.
	if node.source_value_id() != 0 {
		expected := g.value_unalias_type(types.unwrap_pointer(g.expected_expr_type))
		source_name := flat.source_type_syntax(flat.source_type_syntax(node.source_value_id()).source_wrapper_base()).unqualified()
		if expected is types.Struct && flat.source_type_syntax(expected.source_type_id()).unqualified() == source_name {
			return if flat.source_type_shape(node.source_value_id()).has(.pointer) {
				flat.source_type_composition_one(.pointer, expected.source_type_id())
			} else {
				expected.source_type_id()
			}
		}
	}
	return node.source_value_id()
}

fn (mut g FlatGen) gen_pointer_value_struct_field(value_id flat.NodeId, expected types.Type) bool {
	actual := g.tc.resolve_type(value_id)
	expected0 := if expected is types.Alias { *expected.base_type } else { expected }
	// An option/result field wraps the pointer (`?&T` from `&T`); it is never
	// filled by dereferencing it. The short-name comparison below would otherwise
	// match `&dom.StyleValue` with `?&dom.StyleValue`.
	if expected0 is types.Pointer || expected0 is types.OptionType || expected0 is types.ResultType {
		return false
	}
	if actual is types.Pointer {
		if g.type_names_match(actual.base_type, expected0) {
			value := g.a.node(value_id)
			if value.kind == .ident {
				g.write('*')
				g.gen_expr(value_id)
			} else {
				g.write('*(')
				g.gen_expr(value_id)
				g.write(')')
			}
			return true
		}
	}
	if pointer_value_type_names_match(actual.source_type_id(), expected0.source_type_id()) {
		value := g.a.node(value_id)
		if value.kind == .ident {
			g.write('*')
			g.gen_expr(value_id)
		} else {
			g.write('*(')
			g.gen_expr(value_id)
			g.write(')')
		}
		return true
	}
	return false
}

// gen_c_static_struct_initializer marks only a direct value initializer, not
// a struct expression nested in an address, cast, or other expression.
fn (mut g FlatGen) gen_c_static_struct_initializer(id flat.NodeId, expected types.Type) bool {
	if !g.static_c_initializer || g.ccompiler == 'cplusplus' || g.a.node(id).kind != .struct_init {
		return false
	}
	want := unalias_type(expected)
	if want !is types.Struct {
		return false
	}
	actual := unalias_type(g.usable_expr_type(id))
	if actual !is types.Struct || !g.type_names_match(actual, want) {
		return false
	}
	old_id := g.static_struct_initializer_id
	g.static_struct_initializer_id = int(id) + 1
	g.gen_expr_with_expected_type(id, expected)
	g.static_struct_initializer_id = old_id
	return true
}

fn (mut g FlatGen) gen_struct_field_expr_for_field(value_id flat.NodeId, struct_name_id u32, field_name string, expected types.Type) {
	if g.static_c_initializer {
		value := g.a.node(value_id)
		if value.kind == .string_literal && unalias_type(expected) is types.String {
			g.write(g.const_initializer_to_string(value_id, []string{}))
			return
		}
		if fixed := array_fixed_type(unalias_type(expected)) {
			g.gen_c_static_fixed_array_initializer(value_id, fixed)
			return
		}
		if g.gen_c_static_array_literal_initializer(value_id, expected) {
			return
		}
		if value.kind in [.ident, .selector] {
			constant := g.global_scalar_static_initializer(value_id, expected) or {
				g.const_expr_to_string(value_id, []string{})
			}
			if trimmed_space(constant).len > 0 {
				g.write(constant)
				return
			}
		}
	}
	if g.gen_embed_file_payload_field(value_id, struct_name_id, field_name) {
		return
	}
	if raw_source_id, module_name := g.shared_array_field_raw_type(struct_name_id, field_name) {
		raw := raw_source_id
		value := g.a.node(value_id)
		if info := g.shared_array_info_from_raw(raw, module_name, false) {
			if value.kind in [.array_init, .array_literal, .struct_init]
				&& value.children_count == 0 {
				g.write('array_new(sizeof(${info.wrapper}*), 0, 0)')
				return
			}
			if value.kind == .call && value.children_count == 4 {
				callee := g.a.child_node(value, 0)
				if callee.kind == .ident && callee.value == 'array_new' {
					g.write('array_new(sizeof(${info.wrapper}*), ')
					g.gen_expr(g.a.child(value, 2))
					g.write(', ')
					g.gen_expr(g.a.child(value, 3))
					g.write(')')
					return
				}
			}
		}
	}
	if c_abi_fn := g.struct_field_c_abi_fn_ptr_type(struct_name_id, field_name) {
		if g.gen_callback_fn_value_for_field_c_abi(value_id, expected, c_abi_fn) {
			return
		}
	}
	if g.gen_shared_field_expr_for_field(value_id, struct_name_id, field_name, expected) {
		return
	}
	if g.static_c_initializer && g.gen_c_static_struct_initializer(value_id, expected) {
		return
	}
	g.gen_struct_field_expr(value_id, expected)
}

fn (mut g FlatGen) gen_embed_file_payload_field(value_id flat.NodeId, struct_name_id u32, field_name string) bool {
	if field_name !in ['uncompressed', 'compressed']
		|| struct_name_id != cgen_embed_file_data_source_type {
		return false
	}
	mut data_id := value_id
	value := g.a.node(value_id)
	if value.kind == .cast_expr && value.children_count > 0 {
		data_id = g.a.child(value, 0)
	}
	data := g.a.node(data_id)
	if data.kind != .string_literal || !data.is_embed_payload() {
		return false
	}
	// The objects are named after the bytes they hold, not after where in the AST
	// they turned up. That shares one copy between the same file embedded twice
	// and between the specializations of a generic that cloned the expression,
	// and it keeps the externally linked joined buffer nameable by a separately
	// generated translation unit, which is what the module cache produces.
	if g.embed_payload_uses_incbin(embed_blob_symbol(data.value)) {
		// The assembler puts the bytes in the object file; gen_embed_file_blobs
		// declares the object, and the driver assembles and links it.
		g.write('(u8*)_v_embed_blob_${embed_blob_symbol(data.value)}')
		return true
	}
	if data.value.len > c_max_object_size {
		// Split across several objects, which `_vinit` joins once into the buffer
		// named here. Reading a pointer rather than joining at every evaluation is
		// what keeps a `$embed_file` inside a called function from allocating a
		// copy per call, and doing it before any thread starts is what keeps two
		// readers of the same embedded constant off a lazy initialization.
		g.write('_v_embed_joined_${embed_blob_symbol(data.value)}')
		return true
	}
	if embed_payload_needs_blob(data.value.len) {
		// Too long to spell as a literal here; gen_embed_file_blobs defines the
		// object this points at, keyed by the same node.
		g.write('(u8*)_v_embed_blob_${embed_blob_symbol(data.value)}')
		return true
	}
	g.write('(u8*)"${c_byte_string_escape(data.value)}"')
	return true
}

// embed_blob_symbol names the objects holding `payload` after its content, in
// the same shape the module cache uses for ordinary literals. A whole-program
// AST node index would not do: a cached module's object file keeps an external
// reference to the joined buffer, and the next program to reuse that object can
// place the same payload at a different index.
fn embed_blob_symbol(payload string) string {
	return content_symbol_suffix(payload)
}

// embed_payload_node_indexes lists the `$embed_file` payload nodes in AST order.
fn (g &FlatGen) embed_payload_node_indexes() []i32 {
	if g.embed_payload_nodes_ready {
		return g.embed_payload_node_ids
	}
	mut ids := []i32{}
	for i in 0 .. g.a.nodes.len {
		node := unsafe { &g.a.nodes[i] }
		if node.kind == .string_literal && node.is_embed_payload() {
			ids << i32(i)
		}
	}
	return ids
}

// gen_embed_file_blobs defines the file scope arrays that hold the `$embed_file`
// payloads too long to write as string literals. They are emitted with the rest
// of the declaration prefix, ahead of every function that can name one.
//
// A payload past what C requires an implementation to accept in one object is
// split across several, listed in chunk tables. Those tables are objects too, so
// they are bounded the same way and linked to one another when one is not enough.
//
// The objects are `static`: a parallel C build repeats this prefix in each unit,
// and external linkage would then collide. It also means a payload that lands
// here is repeated per unit, which is why only payloads that have no other way
// of being spelled take this path.
fn (mut g FlatGen) gen_embed_file_blobs() {
	mut defined := 0
	mut seen := map[string]bool{}
	linkage_attr := g.object_file_variable_linkage()
	for i in g.embed_payload_node_indexes() {
		node := unsafe { &g.a.nodes[i] }
		if node.kind != .string_literal || !node.is_embed_payload() {
			continue
		}
		if !embed_payload_needs_blob(node.value.len) {
			continue
		}
		sym := embed_blob_symbol(node.value)
		if seen[sym] {
			continue
		}
		seen[sym] = true
		if g.embed_payload_uses_incbin(sym) {
			// Defined by the object the driver assembles from the payload with
			// `.incbin`; see embed_incbin_payloads. No size split is needed there:
			// the C object size limit is about initializers, which that object
			// does not have.
			g.writeln('${linkage_attr}extern const unsigned char _v_embed_blob_${sym}[];')
			defined++
			continue
		}
		if node.value.len <= c_max_object_size {
			g.write('static const unsigned char _v_embed_blob_${sym}')
			g.write_embed_blob_bytes(node.value, 0, node.value.len)
			defined++
			continue
		}
		g.write_embed_blob_chunks(sym, node.value)
		// The joined buffer has external linkage: a parallel C build repeats this
		// prefix per unit, and a `static` pointer would leave every unit but the
		// one that runs `_vinit` holding its own null copy. gen_embed_blob_joined
		// defines it, next to the `_vinit` that fills it.
		g.writeln('${linkage_attr}extern u8* _v_embed_joined_${sym};')
		defined++
	}
	if defined > 0 {
		g.writeln('')
	}
}

// EmbedBlobChunked is an embedded file whose payload had to be split.
struct EmbedBlobChunked {
	sym     string
	payload string
}

// chunked_embed_blobs lists every embedded file that had to be split. Both the
// declarations and the `_vinit` lines are derived from the AST this way, so the
// parallel tail worker, which generates `_vinit` from its own FlatGen, arrives
// at the same list.
fn (mut g FlatGen) chunked_embed_blobs() []EmbedBlobChunked {
	mut blobs := []EmbedBlobChunked{}
	mut seen := map[string]bool{}
	for i in g.embed_payload_node_indexes() {
		node := unsafe { &g.a.nodes[i] }
		if node.kind != .string_literal || !node.is_embed_payload() {
			continue
		}
		if node.value.len <= c_max_object_size {
			continue
		}
		sym := embed_blob_symbol(node.value)
		if seen[sym] {
			continue
		}
		seen[sym] = true
		if g.embed_payload_uses_incbin(sym) {
			continue
		}
		blobs << EmbedBlobChunked{
			sym:     sym
			payload: node.value
		}
	}
	return blobs
}

// has_chunked_embed_blobs reports whether `_vinit` has any payload to join.
fn (mut g FlatGen) has_chunked_embed_blobs() bool {
	for i in g.embed_payload_node_indexes() {
		node := unsafe { &g.a.nodes[i] }
		if node.kind == .string_literal && node.is_embed_payload()
			&& node.value.len > c_max_object_size
			&& !g.embed_payload_uses_incbin(embed_blob_symbol(node.value)) {
			return true
		}
	}
	return false
}

// EmbedIncbinPayload is one `$embed_file` payload that the C build stores through
// the assembler's `.incbin` directive rather than a C array initializer.
pub struct EmbedIncbinPayload {
pub:
	symbol  string // the suffix of the `_v_embed_blob_` object the generated C names
	payload string // the bytes that object holds
}

// embed_incbin_payloads lists the payloads that take the `.incbin` path when the
// driver has enabled it: every payload too long for a string literal, in AST
// order, except, under the module cache, those that a cached module refers to.
// A cached module is a file outside `program_files`; its object is reused by
// later builds that do not assemble this build's objects, so its payloads stay
// self contained C arrays. The same bytes referred to from both sides are one
// symbol, and go the self contained way too. The driver and the generator
// derive the list from the same inputs, so they agree on which objects exist.
pub fn embed_incbin_payloads(a &flat.FlatAst, program_files map[string]bool, module_cache bool) []EmbedIncbinPayload {
	mut candidates := []EmbedIncbinPayload{}
	mut seen := map[string]bool{}
	mut in_cached_module := map[string]bool{}
	mut cur_file_is_program := true
	mut program_file_memo := map[string]bool{}
	for i in 0 .. a.nodes.len {
		node := unsafe { &a.nodes[i] }
		if node.kind == .file {
			cur_file_is_program = !module_cache
				|| cache_program_file_matches(a, program_files, node.value, mut program_file_memo)
			continue
		}
		if node.kind != .string_literal || !node.is_embed_payload()
			|| !embed_payload_needs_blob(node.value.len) {
			continue
		}
		sym := embed_blob_symbol(node.value)
		if !cur_file_is_program {
			in_cached_module[sym] = true
		}
		if seen[sym] {
			continue
		}
		seen[sym] = true
		candidates << EmbedIncbinPayload{
			symbol:  sym
			payload: node.value
		}
	}
	return candidates.filter(!in_cached_module[it.symbol])
}

// embed_payload_uses_incbin reports whether the object named `sym` is one the
// driver assembles with `.incbin`, which decides how the generated C refers to
// it. The set is derived once from the AST and kept; the AST does not change
// under code generation.
fn (mut g FlatGen) embed_payload_uses_incbin(sym string) bool {
	if !g.embed_incbin {
		return false
	}
	if !g.embed_incbin_syms_ready {
		g.embed_incbin_syms = map[string]bool{}
		for entry in embed_incbin_payloads(g.a, g.cache_program_files, g.cache_stable_symbols) {
			g.embed_incbin_syms[entry.symbol] = true
		}
		g.embed_incbin_syms_ready = true
	}
	return g.embed_incbin_syms[sym]
}

// gen_embed_blob_joined defines the buffers that _vinit fills, and is emitted
// right before it so that the definition lands in the same translation unit.
fn (mut g FlatGen) gen_embed_blob_joined() {
	linkage_attr := g.object_file_variable_linkage()
	for blob in g.chunked_embed_blobs() {
		g.writeln('${linkage_attr}u8* _v_embed_joined_${blob.sym} = NULL;')
	}
}

// gen_embed_blob_joins writes the _vinit lines that put each split payload back
// together, once per program and before anything else _vinit does.
fn (mut g FlatGen) gen_embed_blob_joins() {
	chunk_ct := g.cname('embed_file.EmbedFileChunk')
	join_fn := g.cname('embed_file.join_chunks')
	for blob in g.chunked_embed_blobs() {
		g.write('\t_v_embed_joined_${blob.sym} = ${join_fn}((${chunk_ct}*)_v_embed_blob_${blob.sym}, ')
		g.sb.write_decimal(i64(blob.payload.len))
		g.writeln(');')
	}
}

// write_embed_blob_chunks emits `payload` as byte objects of an acceptable size,
// followed by the tables that list them. Table `n` is named with the suffix `_tn`,
// except the first, which carries the bare name the initializer points at.
fn (mut g FlatGen) write_embed_blob_chunks(sym string, payload string) {
	parts := embed_blob_part_count(payload.len)
	for part in 0 .. parts {
		offset := part * c_max_object_size
		mut part_len := payload.len - offset
		if part_len > c_max_object_size {
			part_len = c_max_object_size
		}
		g.write('static const unsigned char _v_embed_blob_${sym}_')
		g.sb.write_decimal(i64(part))
		g.write_embed_blob_bytes(payload, offset, part_len)
	}
	chunk_ct := g.cname('embed_file.EmbedFileChunk')
	tables := embed_blob_table_count(parts)
	per_table := embed_chunk_table_entries - 1
	// Later tables are declared before the one that links to them.
	for table := tables - 1; table >= 0; table-- {
		first := table * per_table
		mut listed := parts - first
		if listed > per_table {
			listed = per_table
		}
		g.write('static const ${chunk_ct} ')
		g.write_embed_blob_table_name(sym, table)
		g.sb.write_string('[')
		g.sb.write_decimal(i64(listed + 1))
		g.writeln('] = {')
		for entry in 0 .. listed {
			part := first + entry
			offset := part * c_max_object_size
			mut part_len := payload.len - offset
			if part_len > c_max_object_size {
				part_len = c_max_object_size
			}
			g.write('{.data = (u8*)_v_embed_blob_${sym}_')
			g.sb.write_decimal(i64(part))
			g.sb.write_string(', .len = ')
			g.sb.write_decimal(i64(part_len))
			g.writeln('},')
		}
		if table + 1 < tables {
			// A zero length entry that still carries a pointer continues the list.
			g.write('{.data = (u8*)')
			g.write_embed_blob_table_name(sym, table + 1)
			g.writeln(', .len = 0},')
		} else {
			g.writeln('{.data = NULL, .len = 0},')
		}
		g.writeln('};')
	}
}

fn (mut g FlatGen) write_embed_blob_table_name(sym string, table int) {
	g.sb.write_string('_v_embed_blob_${sym}')
	if table > 0 {
		g.sb.write_string('_t')
		g.sb.write_decimal(i64(table))
	}
}

// write_embed_blob_bytes finishes an array declaration whose name is already
// written, with `count` bytes of `payload` starting at `offset`.
fn (mut g FlatGen) write_embed_blob_bytes(payload string, offset int, count int) {
	g.sb.write_string('[')
	g.sb.write_decimal(i64(count))
	g.sb.write_string('] = {')
	for j in 0 .. count {
		if j % embed_blob_bytes_per_line == 0 {
			g.sb.write_u8(`\n`)
		}
		b := payload[offset + j]
		g.sb.write_string('0x')
		g.sb.write_u8(c_hex_digits[b >> 4])
		g.sb.write_u8(c_hex_digits[b & 0xf])
		// The trailing comma before `}` is allowed, and lets every byte be
		// written by the same step.
		g.sb.write_u8(`,`)
	}
	g.writeln('')
	g.writeln('};')
}

fn (mut g FlatGen) gen_unset_struct_field_default(struct_name_id u32, field_name string, field_type types.Type, field_c_name string, has_field bool) bool {
	mut has := has_field
	if raw_source_id_2, module_name := g.shared_array_field_raw_type(struct_name_id, field_name) {
		raw := raw_source_id_2
		if shared_array_raw_is_ptr(raw) {
			return has
		}
		if info := g.shared_array_info_from_raw(raw, module_name, false) {
			if has {
				g.write(', ')
			}
			g.write('.${field_c_name} = array_new(sizeof(${info.wrapper}*), 0, 0)')
			return true
		}
	}
	if g.shared_field_info(struct_name_id, field_name) != none {
		if has {
			g.write(', ')
		}
		g.write('.${field_c_name} = ')
		g.gen_shared_default_value_for_field(struct_name_id, field_name, field_type)
		return true
	}
	clean_type := unalias_type(field_type)
	if clean_type is types.Map {
		if has {
			g.write(', ')
		}
		g.write('.${field_c_name} = ')
		g.write_new_map(clean_type.key_type, clean_type.value_type)
		return true
	}
	if clean_type is types.Array {
		if has {
			g.write(', ')
		}
		g.write('.${field_c_name} = ')
		g.write(g.array_allocation_expr(clean_type.elem_type, '0', '0'))
		return true
	}
	if clean_type is types.Channel {
		if has {
			g.write(', ')
		}
		g.write('.${field_c_name} = sync__new_channel_st((u32)(0), (u32)(sizeof(${g.value_sizeof_target(clean_type.elem_type)})))')
		return true
	}
	if clean_type is types.String {
		if has {
			g.write(', ')
		}
		g.write('.${field_c_name} = ')
		g.gen_default_value_for_type(clean_type)
		return true
	}
	if clean_type is types.Enum {
		if has {
			g.write(', ')
		}
		g.write('.${field_c_name} = ')
		g.gen_default_value_for_type(clean_type)
		return true
	}
	if clean_type is types.SumType {
		if has {
			g.write(', ')
		}
		g.write('.${field_c_name} = ')
		g.gen_default_value_for_type(clean_type)
		return true
	}
	if fixed := array_fixed_type(clean_type) {
		if fixed.len > 0 && g.fixed_array_elem_needs_default_init(fixed.elem_type) {
			if has {
				g.write(', ')
			}
			g.write('.${field_c_name} = {')
			for idx in 0 .. fixed.len {
				if idx > 0 {
					g.write(', ')
				}
				g.gen_default_value_for_type(fixed.elem_type)
			}
			g.write('}')
			return true
		}
		if g.fixed_array_has_enum_default(fixed) {
			if has {
				g.write(', ')
			}
			g.write('.${field_c_name} = ${g.empty_fixed_array_initializer_string(fixed)}')
			return true
		}
	}
	if g.field_needs_default_init(clean_type) {
		if has {
			g.write(', ')
		}
		g.write('.${field_c_name} = ')
		g.gen_default_value_for_type(clean_type)
		return true
	}
	return has
}

// gen_struct_init emits struct init output for c.
fn (mut g FlatGen) gen_struct_init(id flat.NodeId) {
	mut node := g.a.nodes[int(id)]
	mut raw_init_value := u32(0)
	if g.struct_default_generic_params.len > 0 {
		// A literal in a recovered generic struct default (`Box[T]{}`, `chan T{}`)
		// names its type with that declaration's generic parameters.
		node.set_source_value_id(g.generic_default_type_id(node.source_value_id()))
		node.typ = g.generic_default_type_id(node.typ)
		raw_init_value = g.generic_default_type_id(g.struct_init_effective_type_name(id, node))
	} else {
		raw_init_value = g.struct_init_effective_type_name(id, node)
	}
	init_module := g.tc.cur_module
	canonical_init_value := g.canonical_import_alias_type_text_in_file(raw_init_value, g.node_source_file(&node))
	canonical_init_base_id := flat.source_type_syntax(flat.source_type_syntax(canonical_init_value).source_wrapper_base()).generic_base()
	// Transforms also use dotted synthetic names that resemble imported source
	// types. Only apply a file's import alias when it resolves to a declaration.
	init_value := if canonical_init_value != raw_init_value
		&& (canonical_init_base_id in g.tc.structs
			|| g.exact_known_import_type_text(canonical_init_base_id) != none) {
		canonical_init_value
	} else {
		raw_init_value
	}
	if flat.source_type_shape(init_value).has(.channel_type) {
		g.gen_channel_init(node)
		return
	}
	// A generic `T{}` can specialize to `&Struct`. The literal must then escape
	// on the heap; `(Struct*){...}` is neither valid C nor durable storage.
	if flat.source_type_shape(init_value).has(.pointer) {
		g.gen_pointer_struct_init(node, init_value)
		return
	}
	init_semantic_type := g.tc.parse_type(init_value)
	effective_type := unalias_type(types.unwrap_pointer(init_semantic_type))
	if effective_type is types.ArrayFixed && node.children_count == 0 {
		name := g.struct_init_c_type_name(init_value)
		initializer := g.empty_fixed_array_initializer_string(effective_type)
		g.write('(${name})${initializer}')
		return
	}
	if init_semantic_type !is types.OptionType && init_semantic_type !is types.ResultType
		&& (effective_type !is types.Struct || g.struct_init_is_lowered_sum_literal(node))
		&& g.gen_lowered_sum_init(node) {
		return
	}
	mut contextual_lookup_name := u32(0)
	expected_init_type := unalias_type(types.unwrap_all_pointers(g.expected_expr_type))
	mut contextual_ct := ''
	if expected_init_type is types.Struct {
		expected_name := expected_init_type.source_type_id()
		expected_ct := g.value_c_type(expected_init_type)
		if init_value == expected_name || g.generic_struct_init_context_matches(init_value, expected_name)
			|| (flat.source_type_syntax(init_value).underscored()
				&& g.flattened_generic_struct_c_type_short_name(expected_ct) == flat.source_type_name(init_value)) {
			// The same semantic nested generic can be materialized once with a
			// qualified inner argument and once with its in-module shorthand. Emit
			// the instance required by the call/field context and use its fields.
			contextual_ct = expected_ct
			contextual_lookup_name = expected_name
		}
	}
	mut name := if contextual_ct.len > 0 {
		contextual_ct
	} else {
		g.struct_init_c_type_name(init_value)
	}
	if flat.source_type_shape(init_value).has(.bracketed) {
		if qualified_name := g.unique_qualified_struct_c_type(name) {
			name = qualified_name
		}
	}
	// A bare generic struct literal (`Vec4{..}`) carries no type args; when the
	// surrounding expected type fixes them (e.g. a `Vec4[f32]` return), emit the
	// concrete instance name so it matches the materialized struct.
	if !flat.source_type_shape(init_value).has(.dotted) {
		if inst := g.generic_struct_init_instance_ct_for_node(node) {
			name = inst
		}
	}
	init_type := init_semantic_type
	node_type := g.parse_node_type(&node)
	is_legacy_option_init := init_value == struct_init_option_source_type
	is_optional_init := is_legacy_option_init || init_type is types.OptionType
		|| init_type is types.ResultType
	has_expected_optional := g.expected_expr_type is types.OptionType
		|| g.expected_expr_type is types.ResultType || g.expected_expr_is_optional_struct()
	init_has_pointer_payload := match init_type {
		types.OptionType { init_type.base_type is types.Pointer }
		types.ResultType { init_type.base_type is types.Pointer }
		else { false }
	}
	expected_has_pointer_payload := match g.expected_expr_type {
		types.OptionType { g.expected_expr_type.base_type is types.Pointer }
		types.ResultType { g.expected_expr_type.base_type is types.Pointer }
		else { false }
	}
	// Lowered optional literals can retain their concrete V spelling (`?IError`)
	// instead of the legacy synthetic `__v_option` name. The wrapper ABI still comes
	// from the expected option/result type; otherwise trimming the `?` above emits
	// the payload C type and attempts to initialize an interface with option fields.
	// A mutable optional struct parameter is the exception: its lowered payload is
	// a pointer, while the source-level expected type still names the value payload.
	if is_optional_init && !(init_has_pointer_payload && !expected_has_pointer_payload)
		&& (g.expected_expr_type is types.OptionType || g.expected_expr_type is types.ResultType) {
		name = g.optional_type_name(g.expected_expr_type)
	} else if is_legacy_option_init && g.expected_expr_is_optional_struct() {
		name = g.value_c_type(g.expected_expr_type)
	} else if is_legacy_option_init
		&& (node_type is types.OptionType || node_type is types.ResultType) {
		name = g.optional_type_name(node_type)
	} else if is_optional_init && !is_wrapped_c_type(name) {
		name = g.optional_type_name(init_type)
	}
	if is_optional_init {
		if err_id := g.optional_success_error_payload_err_expr(node) {
			g.write('(${name}){.ok = false, .err = ')
			if err := g.result_error_from_expr_string(err_id) {
				g.write(err)
			} else {
				g.gen_expr_with_expected_type(err_id, g.tc.parse_type(flat.source_type_id('IError')))
			}
			g.write('}')
			return
		}
		if g.optional_struct_init_is_none(node) {
			g.write('(${name}){.ok = false}')
			return
		}
		// A present generic ?T{} can lower to just the success flag. A map
		// needs its key operations and element size even before its first insert.
		if node.children_count == 1 && g.a.child_node(&node, 0).value == 'ok' {
			if payload := g.optional_struct_init_payload_type(init_type) {
				if unalias_type(payload) is types.Map {
					g.write('(${name}){.ok = true, .value = ')
					g.gen_default_value_for_type(payload)
					g.write('}')
					return
				}
			}
		}
		if g.gen_optional_fixed_array_struct_init(node, name, init_type) {
			return
		}
	}
	if is_optional_init && !has_expected_optional
		&& (g.cur_fn_is_specialized || g.name_uses_specialized_generic_abi(g.cur_fn_name)) {
		concrete_type := if node_type is types.OptionType || node_type is types.ResultType {
			node_type
		} else {
			g.cur_fn_ret
		}
		name = g.optional_type_name(concrete_type)
	}
	// A bare generic literal stores its fields under the concrete instance key (`Box[int]`);
	// the bare `node.value` (`Box`) entry is removed by monomorphization, so resolve the
	// instance for the fixed-array-field test, field-type lookups, and omitted-default emission.
	lookup_source_name := if is_optional_init {
		u32(0)
	} else if contextual_lookup_name != 0 {
		contextual_lookup_name
	} else if inst_source_id := g.generic_struct_init_instance_name_for_node(node) {
		inst_source_id
	} else {
		g.struct_init_lookup_type_name(init_value)
	}
	lookup_name := if is_optional_init {
		u32(0)
	} else {
		g.struct_init_fields_key(lookup_source_name, lookup_source_name)
	}
	is_union_init := init_value in g.tc.unions || lookup_source_name in g.tc.unions
		|| lookup_name in g.tc.unions
	if flat.source_type_shape(init_value).has(.bracketed) {
		if qualified_name := g.unique_qualified_struct_c_type(name) {
			name = qualified_name
		}
	}
	if node.children_count == 0 && g.is_scalar_zero_init_type(lookup_source_name, name) {
		g.write(g.scalar_zero_init(name))
		return
	}
	if is_union_init && !g.static_c_initializer {
		mut seen := map[u32]bool{}
		if g.type_contains_interface_storage(init_semantic_type, mut seen) {
			g.gen_zeroed_union_init(node, name, lookup_name, false)
			return
		}
	}
	if !g.static_c_initializer && !g.is_interface_type_name(node.source_value_id())
		&& g.struct_init_has_fixed_array_field(node, lookup_name) {
		g.gen_struct_init_with_fixed_array_fields(node, name, init_module)
		return
	}
	// A fixed array field of an interface cannot be initialized from another array
	// in the compound literal: it is copied into a temporary afterwards.
	interface_fixed_fields := if !g.static_c_initializer && !is_optional_init && !is_union_init
		&& g.is_interface_type_name(node.source_value_id()) {
		g.interface_init_fixed_array_fields(node)
	} else {
		[]int{}
	}
	interface_fixed_tmp := if interface_fixed_fields.len > 0 { g.tmp_name() } else { '' }
	cpp_start := g.sb.len
	if interface_fixed_fields.len > 0 {
		g.write('({${name} ${interface_fixed_tmp} = ')
	}
	if g.static_c_initializer && g.static_struct_initializer_id == int(id) + 1
		&& effective_type is types.Struct && !is_optional_init
		&& !g.is_interface_type_name(node.source_value_id()) {
		g.write('{')
	} else {
		g.write('(${name}){')
	}
	mut allowed_fields := map[string]bool{}
	if fields := g.struct_fields_for_type(lookup_name) {
		for f in fields {
			allowed_fields[f.name] = true
		}
	}
	mut set_fields := map[string]bool{}
	mut promoted_set_fields := map[string]bool{}
	mut promoted_roots := []PromotedStructInitField{}
	mut seen_promoted_roots := map[string]bool{}
	mut has_field := false
	if g.is_interface_type_name(node.source_value_id()) {
		if !g.struct_init_has_named_field(node, '_typ') {
			if tid := g.interface_init_typ_id(node) {
				g.write('._typ = ${tid}')
				has_field = true
			}
		}
		if !g.struct_init_has_named_field(node, '_object_is_boxed')
			&& g.interface_init_object_is_boxed(node) {
			if has_field {
				g.write(', ')
			}
			g.write('._object_is_boxed = true')
			has_field = true
		}
	}
	for i in 0 .. node.children_count {
		if i in interface_fixed_fields {
			continue
		}
		field := g.a.child_node(&node, i)
		mut promoted := PromotedStructInitField{}
		// `EmbedType: value` sets the embedded struct field itself. Its C field name
		// comes from the embed type (`veb__Context`), not the source key, and the two
		// collide when the outer struct shares the embed's short name
		// (`struct Context { veb.Context }`). Emit the correct embedded designator so
		// the value is not dropped (which flattens the embed's defaults) or written
		// under a non-existent member. A real field of the same name wins over the
		// embed short-name match, so only take this path when no direct field matches.
		if field.value.len > 0 && !g.struct_has_direct_named_field(lookup_name, field.value) {
			if emb := g.embedded_field_for_embed_key(lookup_name, field.value) {
				if has_field {
					g.write(', ')
				}
				g.write('.${c_field_name(emb.name)} = ')
				g.gen_struct_field_expr_for_field(g.a.child(field, 0), lookup_name, emb.name, emb.typ)
				// The embed's promoted fields are covered by initializing the whole
				// embedded value, so mark them (and any nested-embed fields) set, so the
				// flattened-defaults pass does not re-emit them. `emb.name` is the
				// qualified embed type (`veb.Context`), which resolves unambiguously.
				g.mark_embedded_promoted_fields_set(flat.source_type_id(emb.name), lookup_name, mut set_fields)
				has_field = true
				continue
			}
		}
		if field.value.len > 0 && allowed_fields.len > 0 && field.value !in allowed_fields
			&& !g.struct_has_direct_named_field(lookup_name, field.value) {
			promoted = g.promoted_struct_init_field(lookup_name, field.value) or { continue }
		}
		if has_field {
			g.write(', ')
		}
		value_id := g.a.child(field, 0)
		if field.value.len == 0 {
			if sf := g.struct_field_at(lookup_name, i) {
				g.gen_struct_field_expr_for_field(value_id, lookup_name, sf.name, sf.typ)
				set_fields[sf.name] = true
			} else {
				g.gen_expr(value_id)
			}
		} else {
			field_owner := if promoted.owner != 0 { promoted.owner } else { lookup_name }
			field_type := if promoted.owner != 0 {
				promoted.typ
			} else {
				g.struct_field_type(lookup_name, field.value) or {
					types.Type(types.Unknown{
						reason: 'unknown struct field'
					})
				}
			}
			designator := if promoted.designator.len > 0 {
				promoted.designator
			} else {
				g.init_field_c_name(lookup_name, field.value)
			}
			g.write('.${designator} = ')
			value_node := g.a.node(value_id)
			optional_payload_ct := if is_optional_init && field.value == 'value' {
				g.optional_payload_c_type_for_optional_ct(name, '')
			} else {
				''
			}
			if is_optional_init && field.value == 'value' && value_node.kind == .prefix
				&& value_node.op == .amp {
				g.gen_expr(value_id)
			} else if c_type_is_pointer_storage(optional_payload_ct) {
				g.gen_expr(value_id)
			} else if is_optional_init && field.value == 'value' && field.typ != 0 {
				g.gen_struct_field_expr(value_id, g.tc.parse_type(field.typ))
			} else {
				if field_type !is types.Unknown {
					if g.struct_field_value_is_plainly_incompatible(value_id, field_type) {
						g.gen_default_value_for_type(field_type)
					} else {
						g.gen_struct_field_expr_for_field(value_id, field_owner, field.value, field_type)
					}
				} else if is_optional_init && field.typ != 0 {
					g.gen_struct_field_expr_for_field(value_id, lookup_name, field.value, g.tc.parse_type(field.typ))
				} else {
					g.gen_expr(value_id)
				}
			}

			if promoted.root.len > 0 {
				set_fields[promoted.root] = true
				promoted_set_fields[promoted.designator] = true
				if !seen_promoted_roots[promoted.root] {
					seen_promoted_roots[promoted.root] = true
					promoted_roots << promoted
				}
			} else {
				set_fields[field.value] = true
			}
		}
		has_field = true
	}
	if is_optional_init {
		if !has_field {
			g.write('0')
		}
		g.write('}')
		return
	}
	after_fields_module := g.tc.cur_module
	g.tc.cur_module = init_module
	sname := g.struct_init_default_owner(lookup_source_name)
	g.tc.cur_module = after_fields_module
	if is_union_init {
		if !has_field {
			g.write('0')
		}
		g.write('}')
		return
	}
	for promoted in promoted_roots {
		has_field = g.gen_promoted_root_declared_default(sname, promoted.root, promoted.root_type, c_field_name(promoted.root), mut promoted_set_fields, has_field)
		has_field = g.gen_promoted_struct_defaults(promoted.root_type, c_field_name(promoted.root), mut promoted_set_fields, has_field)
	}
	has_field = g.gen_struct_default_fields(sname, mut set_fields, has_field)
	// Caller types can retain a main. lock while checked fields remain bare-keyed.
	// Resolve their declaration before selecting metadata for implicit defaults.
	resolved_defaults_key := if info := g.find_struct_decl(sname) {
		info.full_name
	} else {
		sname
	}
	defaults_key := if lookup_name in g.tc.structs {
		lookup_name
	} else {
		resolved_defaults_key
	}
	if defaults_key in g.tc.structs {
		for f in g.tc.structs[defaults_key] {
			if f.name in set_fields {
				continue
			}
			has_field = g.gen_unset_struct_field_default(sname, f.name, f.typ, g.init_field_c_name(sname, f.name), has_field)
		}
	}
	if !has_field {
		g.write(g.struct_zero_fill(lookup_name))
	}
	g.write('}')
	if interface_fixed_fields.len > 0 {
		g.write(';')
		for i in interface_fixed_fields {
			field := g.a.child_node(&node, i)
			cfield := g.init_field_c_name(lookup_name, field.value)
			g.write_fixed_field_copy('${interface_fixed_tmp}.${cfield}', g.a.child(field, 0), g.tc.parse_type(field.typ))
		}
		g.write(' ${interface_fixed_tmp};})')
	}
	g.cpp_order_struct_initializer(cpp_start, name, lookup_name)
}

// interface_init_fixed_array_fields returns the positions of the fields of an
// interface literal whose type is a fixed array.
fn (g &FlatGen) interface_init_fixed_array_fields(node flat.Node) []int {
	mut positions := []int{}
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 || field.typ == 0
			|| field.value in ['_typ', '_object', '_object_is_boxed'] {
			continue
		}
		if _ := array_fixed_type(g.tc.parse_type(field.typ)) {
			positions << i
		}
	}
	return positions
}

// C union initializers can leave bytes outside the selected member unspecified.
// Clear interface-bearing storage before writing a member, including nested unions,
// so an inactive interface cannot inherit a valid tag from reused stack memory.
fn (g &FlatGen) type_contains_interface_storage(typ types.Type, mut seen map[u32]bool) bool {
	clean := types.Type(*unalias_type(typ))
	match clean {
		types.Interface { return true }
		types.Struct {
			if clean.source_type_id() in seen { return false }
			seen[clean.source_type_id()] = true
			if fields := g.struct_fields_for_type(clean.source_type_id()) {
				for field in fields {
					if g.type_contains_interface_storage(field.typ, mut seen) { return true }
				}
			}
		}
		types.ArrayFixed { return g.type_contains_interface_storage(clean.elem_type, mut seen) }
		types.OptionType { return g.type_contains_interface_storage(clean.base_type, mut seen) }
		types.ResultType { return g.type_contains_interface_storage(clean.base_type, mut seen) }
		else {}
	}
	return false
}

fn (mut g FlatGen) gen_zeroed_union_init(node flat.Node, name string, lookup_name_id u32, heap bool) {
	tmp := g.tmp_name()
	if heap { g.write('(${name}*)') }
	g.write('({ ${name} ${tmp}; memset(&${tmp}, 0, sizeof(${tmp}));')
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.children_count == 0 { continue }
		field_name := if field.value.len > 0 {
			if !g.struct_has_direct_named_field(lookup_name_id, field.value) {
				if emb := g.embedded_field_for_embed_key(lookup_name_id, field.value) {
					emb.name
				} else {
					field.value
				}
			} else {
				field.value
			}
		} else if sf := g.struct_field_at(lookup_name_id, i) {
			sf.name
		} else {
			continue
		}
		field_type := g.struct_field_type(lookup_name_id, field_name) or { continue }
		cfield := g.init_field_c_name(lookup_name_id, field_name)
		value_id := g.a.child(field, 0)
		if _ := array_fixed_type(field_type) {
			g.write_fixed_field_copy('${tmp}.${cfield}', value_id, field_type)
		} else {
			g.write(' ${tmp}.${cfield} = ')
			g.gen_struct_field_expr_for_field(value_id, lookup_name_id, field_name, field_type)
			g.write(';')
		}
	}
	if heap {
		if align := g.struct_decl_alignment_for_init_names(node.source_value_id(), lookup_name_id) {
			align_arg := struct_decl_alignment_memdup_arg(align, name)
			g.write(' v_aligned_memdup(&${tmp}, sizeof(${name}), ${align_arg}); })')
		} else {
			mut seen := map[u32]bool{}
			if g.tc.requires_aligned_allocation(g.tc.parse_type(lookup_name_id)) || g.global_fixed_array_type_has_aligned_struct(g.tc.parse_type(lookup_name_id), mut seen) {
				g.write(' v_aligned_memdup(&${tmp}, sizeof(${name}), V_ALIGNOF(${name})); })')
			} else {
				g.write(' memdup(&${tmp}, sizeof(${name})); })')
			}
		}
	} else {
		g.write(' ${tmp}; })')
	}
}

fn (g &FlatGen) unique_qualified_struct_c_type(short_ct string) ?string {
	if short_ct.len == 0 || short_ct.starts_with('C.') || short_ct.starts_with('struct ')
		|| short_ct.starts_with('union ') {
		return none
	}
	mut short_ct_id := u32(0)
	if !isnil(g.unique_struct_ct_cache) {
		short_ct_id = flat.source_type_id(short_ct)
		mut cache := g.unique_struct_ct_cache
		if cached := cache.get_id(short_ct_id) {
			if cached == 0 {
				return none
			}
			return flat.source_type_name(cached)
		}
	}
	matches := g.qualified_struct_c_types(short_ct)
	if matches.len == 1 && matches[0] != short_ct {
		if !isnil(g.unique_struct_ct_cache) {
			mut cache := g.unique_struct_ct_cache
			cache.put_id(short_ct_id, flat.source_type_id(matches[0]))
		}
		return matches[0]
	}
	if !isnil(g.unique_struct_ct_cache) {
		mut cache := g.unique_struct_ct_cache
		cache.put_id(short_ct_id, 0)
	}
	return none
}

fn (g &FlatGen) qualified_struct_c_types(short_ct string) []string {
	if short_ct.len == 0 {
		return []string{}
	}
	if g.qualified_struct_c_types_ready {
		return g.qualified_struct_c_types_by_suffix.value(short_ct)
	}
	mut matches := []string{}
	for registry_type_name_id, _ in g.tc.structs {
		type_name := flat.source_type_name(registry_type_name_id)
		candidate_ct := g.struct_cname(type_name)
		if candidate_ct != short_ct && !candidate_ct.ends_with('__${short_ct}') {
			continue
		}
		if candidate_ct !in matches {
			matches << candidate_ct
		}
	}
	return matches
}

fn (mut g FlatGen) precompute_qualified_struct_c_types() {
	mut by_suffix := map[string][]string{}
	for registry_type_name_id, _ in g.tc.structs {
		type_name := flat.source_type_name(registry_type_name_id)
		candidate_ct := g.struct_cname(type_name)
		mut suffix := candidate_ct
		for {
			if candidate_ct !in by_suffix[suffix] {
				by_suffix[suffix] << candidate_ct
			}
			separator := suffix.index('__') or { break }
			suffix = suffix[separator + 2..]
		}
	}
	g.qualified_struct_c_types_by_suffix = flat.TypeTextListBindings.from_names(by_suffix)
	g.qualified_struct_c_types_ready = true
}

fn (g &FlatGen) stale_ambiguous_qualified_struct_c_type(short_ct string) bool {
	matches := g.qualified_struct_c_types(short_ct)
	return matches.len > 1 && short_ct !in matches
}

fn (g &FlatGen) stale_missing_qualified_struct_c_type(ct string) bool {
	if !ct.contains('__') {
		return false
	}
	short_ct := ct.all_after_last('__')
	matches := g.qualified_struct_c_types(short_ct)
	return matches.len > 0 && ct !in matches
}

fn (g &FlatGen) unique_qualified_interface_c_type(short_ct string) ?string {
	matches := g.qualified_interface_c_types(short_ct)
	if matches.len == 1 && matches[0] != short_ct {
		return matches[0]
	}
	return none
}

fn (g &FlatGen) qualified_interface_c_types(short_ct string) []string {
	if short_ct.len == 0 {
		return []string{}
	}
	mut matches := []string{}
	qualified_suffix := '__${short_ct}'
	for registry_type_name_id, _ in g.tc.interface_names {
		type_name := flat.source_type_name(registry_type_name_id)
		candidate_ct := g.cname(type_name)
		if candidate_ct != short_ct && !candidate_ct.ends_with(qualified_suffix) {
			continue
		}
		if candidate_ct !in matches {
			matches << candidate_ct
		}
	}
	return matches
}

fn (g &FlatGen) stale_ambiguous_qualified_interface_c_type(short_ct string) bool {
	matches := g.qualified_interface_c_types(short_ct)
	return matches.len > 1 && short_ct !in matches
}

fn (g &FlatGen) generic_struct_init_context_matches(init_name_id u32, expected_name_id u32) bool {
	init_base_source_id, init_args_source_ids, init_ok := g.shared_generic_app_parts(init_name_id)
	expected_base_source_id, expected_args_source_ids, expected_ok := g.shared_generic_app_parts(expected_name_id)
	if !init_ok || !expected_ok || init_args_source_ids.len != expected_args_source_ids.len
		|| flat.source_type_syntax(init_base_source_id).unqualified() != flat.source_type_syntax(expected_base_source_id).unqualified() {
		return false
	}
	for i, init_arg_source_id in init_args_source_ids {
		actual := g.tc.parse_resolution_type(init_arg_source_id)
		expected := g.tc.parse_resolution_type(expected_args_source_ids[i])
		if actual is types.Unknown || expected is types.Unknown
			|| g.tc.c_type(actual) != g.tc.c_type(expected) {
			return false
		}
	}
	return true
}

fn (mut g FlatGen) gen_optional_fixed_array_struct_init(node flat.Node, name string, init_type types.Type) bool {
	// The value of a `mut a ?[N]T` parameter (`?&[N]T`) holds a pointer, while the expected
	// type names the payload the body reads.
	if init_type is types.OptionType && init_type.base_type is types.Pointer {
		return false
	}
	payload_type := g.optional_struct_init_payload_type(init_type) or { return false }
	if _ := array_fixed_type(payload_type) {
		value_id := g.optional_struct_init_value_id(node) or { return false }
		tmp := g.tmp_name()
		g.write('({ ${name} ${tmp} = {.ok = true}; memcpy(${tmp}.value, ')
		g.gen_fixed_array_copy_source(value_id, payload_type)
		g.write(', sizeof(${tmp}.value)); ${tmp}; })')
		return true
	}
	return false
}

fn (g &FlatGen) optional_struct_init_value_id(node flat.Node) ?flat.NodeId {
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.value == 'value' && field.children_count > 0 {
			return g.a.child(field, 0)
		}
	}
	return none
}

fn (g &FlatGen) optional_struct_init_is_none(node flat.Node) bool {
	mut has_false_ok := false
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		if field.value in ['err', 'value'] {
			return false
		}
		if field.value == 'ok' {
			value := g.a.child_node(field, 0)
			has_false_ok = value.kind != .bool_literal || value.value != 'true'
		}
	}
	return has_false_ok
}

fn (g &FlatGen) optional_struct_init_payload_type(init_type types.Type) ?types.Type {
	if g.expected_expr_type is types.OptionType {
		return *g.expected_expr_type.base_type
	}
	if g.expected_expr_type is types.ResultType {
		return *g.expected_expr_type.base_type
	}
	if init_type is types.OptionType {
		return *init_type.base_type
	}
	if init_type is types.ResultType {
		return *init_type.base_type
	}
	return none
}

fn (g &FlatGen) optional_success_error_payload_err_expr(node flat.Node) ?flat.NodeId {
	mut has_true_ok := false
	mut value_id := flat.empty_node
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		child_id := g.a.child(field, 0)
		if field.value == 'ok' {
			child := g.a.nodes[int(child_id)]
			if child.kind == .bool_literal && child.value == 'true' {
				has_true_ok = true
			}
		} else if field.value == 'value' {
			value_id = child_id
		}
	}
	if !has_true_ok || int(value_id) < 0 {
		return none
	}
	return g.optional_error_payload_err_expr(value_id)
}

fn (mut g FlatGen) struct_init_has_fixed_array_field(node flat.Node, type_name_id u32) bool {
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.value.len == 0 {
			if sf := g.struct_field_at(type_name_id, i) {
				if _ := array_fixed_type(sf.typ) {
					return true
				}
			}
			continue
		}
		if ftyp := g.struct_field_type(type_name_id, field.value) {
			if _ := array_fixed_type(ftyp) {
				return true
			}
		}
	}
	if fields := g.struct_fields_for_type(type_name_id) {
		for field in fields {
			if fixed := array_fixed_type(field.typ) {
				// A declared default has to be copied into the array element by
				// element. Only asking whether the element type needs zero
				// initialization missed that: for `id [4]u64 = [...]!` the elements
				// are plain integers that need no zeroing, so the field took the
				// flat-literal path and emitted `.id = (u64[4]){...}`, which is a
				// compound literal decaying to a pointer rather than an array
				// initializer -- clang then initializes `id[0]` with it.
				if field.has_default || g.fixed_array_elem_needs_default_init(fixed.elem_type) {
					return true
				}
			}
		}
	}
	return false
}

fn (g &FlatGen) struct_has_large_fixed_array(type_name_id u32) bool {
	fields := g.struct_fields_for_type(type_name_id) or { return false }
	for field in fields {
		if fixed := array_fixed_type(field.typ) {
			// Match the long-standing conservative C-backend threshold. Exact element
			// sizes are unavailable here, and eight bytes avoids stack-sized compound
			// literals for every plausibly large fixed array.
			length := g.tc.fixed_array_len_value(fixed) or { fixed.len }
			if i64(length) * 8 > 65536 {
				return true
			}
		}
	}
	return false
}

fn (mut g FlatGen) gen_struct_init_with_fixed_array_fields(node flat.Node, name string, init_module string) {
	g.gen_struct_init_with_fixed_array_fields_impl(node, name, init_module, false)
}

// gen_struct_init_with_fixed_array_fields_impl builds a struct that has fixed-array
// fields via a temp + per-field `memcpy` (array members can't be assigned in a
// compound literal). When `heap`, the temp is `memdup`'d and a pointer returned,
// for `&Struct{...}` initializers.
fn (mut g FlatGen) gen_struct_init_with_fixed_array_fields_impl(node flat.Node, name string, init_module string, heap bool) {
	cpp_start := g.sb.len
	tmp := g.tmp_name()
	if heap {
		g.write('(${name}*)')
	}
	g.write('({${name} ${tmp} = (${name}){')
	// A bare generic literal stores its fields under the concrete instance key (`Box[int]`);
	// the bare `node.value` (`Box`) entry is removed by monomorphization, so resolve the
	// instance for the field lookups and omitted-default emission below.
	lookup_source_name := if inst_source_id := g.generic_struct_init_instance_name_for_node(node) {
		inst_source_id
	} else {
		node.source_value_id()
	}
	lookup_name := g.struct_init_fields_key(lookup_source_name, lookup_source_name)
	mut allowed_fields := map[string]bool{}
	if fields := g.struct_fields_for_type(lookup_name) {
		for f in fields {
			allowed_fields[f.name] = true
		}
	}
	mut fixed_fields := []string{}
	mut fixed_values := []flat.NodeId{}
	mut fixed_field_types := []types.Type{}
	mut set_fields := map[string]bool{}
	mut has_field := false
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		// `EmbedType: value` sets the embedded struct field itself. Its C field name comes
		// from the embed type (`veb__Context`), not the source key, and the source key can
		// be a short name (`Context`) that is not in `allowed_fields`. Mirror the non-fixed
		// -array path so the value is not dropped as "not allowed" or emitted under a
		// non-existent designator, which would leave the embed at defaults. A real field of
		// the same name wins over the embed short-name match. The embed is a struct value,
		// so it lives in the compound literal, not the memcpy tail.
		if field.value.len > 0 && !g.struct_has_direct_named_field(lookup_name, field.value) {
			if emb := g.embedded_field_for_embed_key(lookup_name, field.value) {
				if has_field {
					g.write(', ')
				}
				g.write('.${c_field_name(emb.name)} = ')
				g.gen_struct_field_expr_for_field(g.a.child(field, 0), lookup_name, emb.name, emb.typ)
				g.mark_embedded_promoted_fields_set(flat.source_type_id(emb.name), lookup_name, mut set_fields)
				has_field = true
				continue
			}
		}
		if field.value.len > 0 && allowed_fields.len > 0 && field.value !in allowed_fields
			&& !g.struct_has_direct_named_field(lookup_name, field.value) {
			continue
		}
		value_id := g.a.child(field, 0)
		if field.value.len == 0 {
			if sf := g.struct_field_at(lookup_name, i) {
				if _ := array_fixed_type(sf.typ) {
					if g.shared_field_info(lookup_name, sf.name) != none {
						// A shared fixed array is pointer-backed wrapper storage, not an inline
						// array field in the containing struct.
					} else {
						fixed_fields << sf.name
						fixed_values << value_id
						fixed_field_types << sf.typ
						set_fields[sf.name] = true
						continue
					}
				}
				if has_field {
					g.write(', ')
				}
				g.write('.${g.init_field_c_name(lookup_name, sf.name)} = ')
				g.gen_struct_field_expr_for_field(value_id, lookup_name, sf.name, sf.typ)
				set_fields[sf.name] = true
				has_field = true
			} else {
				if has_field {
					g.write(', ')
				}
				g.gen_expr(value_id)
				has_field = true
			}
		} else {
			ftyp := g.struct_field_type(lookup_name, field.value) or { types.Type(types.void_) }
			if _ := array_fixed_type(ftyp) {
				if g.shared_field_info(lookup_name, field.value) != none {
					// Emit through gen_shared_field_expr_for_field below.
				} else {
					fixed_fields << field.value
					fixed_values << value_id
					fixed_field_types << ftyp
					set_fields[field.value] = true
					continue
				}
			}
			if has_field {
				g.write(', ')
			}
			g.write('.${g.init_field_c_name(lookup_name, field.value)} = ')
			value_node := g.a.node(value_id)
			if is_wrapped_c_type(name) && field.value == 'value' && value_node.kind == .prefix
				&& value_node.op == .amp {
				g.gen_expr(value_id)
			} else if ftyp !is types.Void {
				if g.struct_field_value_is_plainly_incompatible(value_id, ftyp) {
					g.gen_default_value_for_type(ftyp)
				} else {
					g.gen_struct_field_expr_for_field(value_id, lookup_name, field.value, ftyp)
				}
			} else {
				g.gen_expr(value_id)
			}
			set_fields[field.value] = true
			has_field = true
		}
	}
	after_fields_module := g.tc.cur_module
	g.tc.cur_module = init_module
	sname := g.struct_init_default_owner(lookup_source_name)
	g.tc.cur_module = after_fields_module
	// A declared default for a fixed-array field has to be copied after the literal
	// closes, like the explicitly set ones above; emitting it as a designator would
	// produce `.id = (u64[4]){...}`, a compound literal that decays to a pointer.
	mut deferred_fixed_defaults := []DeferredFixedArrayDefault{}
	has_field = g.gen_struct_default_fields_deferring_fixed_arrays(sname, mut set_fields, has_field, true, mut deferred_fixed_defaults)
	resolved_defaults_key := if info := g.find_struct_decl(sname) {
		info.full_name
	} else {
		sname
	}
	defaults_key := if lookup_name in g.tc.structs {
		lookup_name
	} else {
		resolved_defaults_key
	}
	mut deferred_large_fixed := []DeferredLargeFixedArrayDefault{}
	if defaults_key in g.tc.structs {
		for f in g.tc.structs[defaults_key] {
			if f.name in set_fields {
				continue
			}
			if fixed := array_fixed_type(f.typ) {
				// A shared field needs its wrapper in the literal. Only an inline
				// array can receive element stores directly on the temporary.
				if fixed.len > 0 && g.fixed_array_default_init_is_large(fixed)
					&& g.shared_field_info(sname, f.name) == none
					&& g.fixed_array_elem_needs_default_init(fixed.elem_type) {
					deferred_large_fixed << DeferredLargeFixedArrayDefault{
						cfield: g.init_field_c_name(sname, f.name)
						fixed:  fixed
					}
					set_fields[f.name] = true
					continue
				}
			}
			has_field = g.gen_unset_struct_field_default(sname, f.name, f.typ, g.init_field_c_name(sname, f.name), has_field)

			// Its defaults are in the literal now: the element stores below
			// must not evaluate them a second time.
			set_fields[f.name] = true
		}
	}
	if !has_field {
		g.write(g.struct_zero_fill(lookup_name))
	}
	g.write('};')
	for i in 0 .. fixed_fields.len {
		cfield := g.init_field_c_name(lookup_name, fixed_fields[i])
		g.write_fixed_field_copy('${tmp}.${cfield}', fixed_values[i], fixed_field_types[i])
	}
	for d in deferred_fixed_defaults {
		// The default expression was written in the struct's own module (and, for a
		// specialized generic, over its generic parameters), so restore that scope
		// for the names it may mention.
		old_ctx := g.enter_struct_default_source(d.source)
		cfield := g.init_field_c_name(lookup_name, d.name)
		g.write_fixed_field_copy('${tmp}.${cfield}', d.value, d.typ)
		g.restore_struct_default_context(old_ctx)
	}
	if fields := g.struct_fields_for_type(lookup_name) {
		for field in fields {
			if field.name in set_fields {
				continue
			}
			if fixed := array_fixed_type(field.typ) {
				if fixed.len > 0 && g.shared_field_info(lookup_name, field.name) == none
					&& g.fixed_array_elem_needs_default_init(fixed.elem_type) {
					cfield := g.init_field_c_name(lookup_name, field.name)
					g.write_fixed_array_element_defaults('${tmp}.${cfield}', fixed)
				}
			}
		}
	}
	for d in deferred_large_fixed {
		g.write_fixed_array_element_defaults('${tmp}.${d.cfield}', d.fixed)
	}
	if heap {
		mut seen := map[u32]bool{}
		if align := g.struct_decl_alignment_for_init_names(node.source_value_id(), flat.source_type_id(name)) {
			align_arg := struct_decl_alignment_memdup_arg(align, name)
			g.write(' v_aligned_memdup(&${tmp}, sizeof(${name}), ${align_arg});})')
		} else if g.tc.requires_aligned_allocation(g.tc.parse_type(lookup_name)) || g.global_fixed_array_type_has_aligned_struct(g.tc.parse_type(lookup_name), mut seen) {
			g.write(' v_aligned_memdup(&${tmp}, sizeof(${name}), V_ALIGNOF(${name}));})')
		} else {
			g.write(' ${g.heap_copy_fn(g.tc.parse_type(lookup_name))}(&${tmp}, sizeof(${name}));})')
		}
	} else {
		g.write(' ${tmp};})')
	}
	g.cpp_order_struct_initializer(cpp_start, name, lookup_name)
}

// gen_fixed_array_copy_source emits a `memcpy` source for assigning into a fixed
// array. A raw array literal becomes a typed compound literal (a valid expression
// that decays to a pointer); a dynamic array value copies from its `.data` buffer;
// other fixed-array expressions (variables, fields, unwrapped calls) decay as-is.
// write_fixed_field_copy copies `value_id` into the fixed array `dst` of a struct being
// initialized. A string literal (`c'abc'` for a char array) can be shorter than the
// array: copy its bytes, terminator included, like a C string initializer; the rest of
// the zeroed array stays zero. Copying the whole array read past the literal.
fn (mut g FlatGen) write_fixed_field_copy(dst string, value_id flat.NodeId, typ types.Type) {
	orig := g.sb
	orig_line_start := g.line_start
	g.sb = strings.new_builder(64)
	g.line_start = false
	g.gen_fixed_array_copy_source(value_id, typ)
	source := g.sb.str()
	g.sb = orig
	g.line_start = orig_line_start
	g.write(' memcpy(${dst}, ${source}, ')
	if source.len >= 2 && source[0] == `"` && source[source.len - 1] == `"` {
		g.write('sizeof(${source}) < sizeof(${dst}) ? sizeof(${source}) : sizeof(${dst}));')
	} else {
		g.write('sizeof(${dst}));')
	}
}

fn (mut g FlatGen) gen_fixed_array_copy_source(value_id flat.NodeId, field_type types.Type) {
	val_node := g.a.node(value_id)
	if val_node.kind in [.array_init, .array_literal, .struct_init] {
		if fixed := array_fixed_type(field_type) {
			literal := g.fixed_array_compound_literal_expr(value_id, fixed)
			if trimmed_space(literal).len > 0 {
				g.write(g.cpp_copy_source(literal))
				return
			}
			g.gen_fixed_array_data_arg(value_id, fixed)
			return
		} else {
			g.write('(${g.tc.c_type(field_type)})')
		}
		g.gen_expr(value_id)
		return
	}
	if val_node.kind in [.cast_expr, .as_expr] && val_node.children_count > 0 {
		child_id := g.a.child(val_node, 0)
		child := g.a.node(child_id)
		if child.kind == .array_literal {
			g.gen_fixed_array_copy_source(child_id, field_type)
			return
		}
		if child.kind == .postfix && child.children_count > 0 {
			post_child_id := g.a.child(child, 0)
			if g.a.node(post_child_id).kind == .array_literal {
				g.gen_fixed_array_copy_source(post_child_id, field_type)
				return
			}
		}
	}
	// `[a, b]!` is a postfix `!` over the literal. It was only unwrapped when it sat
	// inside a cast, so a struct field's declared default -- where the literal is the
	// whole expression -- reached the fallback and emitted its own source text.
	if val_node.kind == .postfix && val_node.children_count > 0 {
		child_id := g.a.child(val_node, 0)
		if g.a.node(child_id).kind in [.array_literal, .array_init] {
			g.gen_fixed_array_copy_source(child_id, field_type)
			return
		}
	}
	if val_node.kind == .paren && val_node.children_count > 0 {
		g.gen_fixed_array_copy_source(g.a.child(val_node, 0), field_type)
		return
	}
	// `unsafe { [1]map[string]int{} }` yields its only expression. gen_expr emits that
	// expression bare, which for a fixed-array literal is an untyped `{...}` list, so
	// peel the block like a paren (keeping its unsafe context) to get a compound literal.
	if val_node.kind in [.block, .expr_stmt] && val_node.children_count == 1 {
		old_unsafe_depth := g.unsafe_depth
		if val_node.kind == .block && val_node.value == 'unsafe' {
			g.unsafe_depth++
		}
		g.gen_fixed_array_copy_source(g.a.child(val_node, 0), field_type)
		g.unsafe_depth = old_unsafe_depth
		return
	}
	if val_node.kind == .prefix && val_node.op == .mul && val_node.children_count > 0 {
		child_id := g.a.child(val_node, 0)
		child := g.a.node(child_id)
		if child.kind == .cast_expr && child.value_text().starts_with('&') {
			if _ := array_fixed_type(field_type) {
				g.gen_expr(g.a.child(child, 0))
				return
			}
		}
	}
	val_type := types.unwrap_pointer(g.usable_expr_type(value_id))
	if val_type is types.OptionType {
		if val_type.base_type is types.ArrayFixed {
			g.write('(')
			g.gen_expr(value_id)
			g.write(').value')
			return
		}
	} else if val_type is types.ResultType {
		if val_type.base_type is types.ArrayFixed {
			g.write('(')
			g.gen_expr(value_id)
			g.write(').value')
			return
		}
	}
	if val_type is types.Array {
		g.write('(')
		g.gen_expr(value_id)
		g.write(').data')
		return
	}
	g.gen_expr(value_id)
}

// lowered_struct_init_sum_name prefers a transform-made literal's canonical
// type metadata before interpreting its value as source text.
fn (g &FlatGen) lowered_struct_init_sum_name(node flat.Node) u32 {
	if node.children_count == 2 && node.typ != 0 {
		first := g.a.child_node(&node, 0)
		if first.value == 'typ' {
			canonical := g.resolve_sum_name(node.typ)
			if g.tc.sum_types.contains(canonical) { return canonical }
		}
	}
	return g.resolve_source_sum_name(node.source_value_id(), g.node_source_file(&node))
}

fn (g &FlatGen) struct_init_is_lowered_sum_literal(node flat.Node) bool {
	if node.children_count != 2 || node.source_value_id() == 0 {
		return false
	}
	first := g.a.child_node(&node, 0)
	if first.value != 'typ' {
		return false
	}
	if g.tc.sum_types.contains(g.lowered_struct_init_sum_name(node)) {
		return true
	}
	return g.lowered_sum_init_name(node) in g.tc.sum_types.ids
}

fn (g &FlatGen) lowered_sum_init_name(node flat.Node) u32 {
	for candidate in [node.typ, g.expected_expr_type.source_type_id()] {
		resolved := g.resolve_sum_name(candidate)
		if g.tc.sum_types.contains(resolved) { return resolved }
		if flat.source_type_shape(candidate).has(.bracketed) {
			ct := g.tc.c_type(g.tc.parse_type(candidate))
			for registry_sum_name_id, _ in g.tc.sum_types.ids {
				if g.tc.c_type(g.interface_concrete_type(registry_sum_name_id)) == ct {
					return registry_sum_name_id
				}
			}
		}
	}
	resolved_source := g.resolve_source_sum_name(node.source_value_id(), g.node_source_file(&node))
	if g.tc.sum_types.contains(resolved_source) { return resolved_source }
	if flat.source_type_shape(node.source_value_id()).has(.bracketed) {
		ct := g.tc.c_type(g.tc.parse_type(node.source_value_id()))
		for registry_sum_name_id, _ in g.tc.sum_types.ids {
			if g.tc.c_type(g.interface_concrete_type(registry_sum_name_id)) == ct {
				return registry_sum_name_id
			}
		}
	}
	return resolved_source
}

fn (g &FlatGen) lowered_sum_c_field_name(sum_name_id u32, field &flat.Node) string {
	if field.value == 'typ' {
		return 'typ'
	}
	if variant_source_id := g.lowered_sum_field_variant(sum_name_id, field) {
		variant := flat.source_type_name(variant_source_id)

		return sum_field_name(variant)
	}
	return c_field_name(field.value)
}

// gen_channel_init emits channel init output for c.
fn (mut g FlatGen) gen_channel_init(node flat.Node) {
	elem_type := g.tc.parse_type(flat.source_type_id(node.value_text()[5..]))
	elem_ct := g.value_sizeof_target(elem_type)
	g.write('sync__new_channel_st((u32)(')
	if cap_id := channel_init_field(node, g.a, 'cap') {
		g.gen_expr(cap_id)
	} else {
		g.write('0')
	}
	g.write('), (u32)(sizeof(${elem_ct})))')
}

// channel_init_field supports channel init field handling for c.
fn channel_init_field(node flat.Node, a &flat.FlatAst, name string) ?flat.NodeId {
	for i in 0 .. node.children_count {
		field := a.child_node(&node, i)
		if field.kind == .field_init && field.value == name && field.children_count > 0 {
			return a.child(field, 0)
		}
	}
	return none
}

// gen_pointer_struct_init emits the value of a struct literal `node` whose type
// `init_value` is a pointer `&U`: nil for a pointer to a scalar, otherwise a heap
// copy of `U{}`. For `&&U` and deeper that is a chain of heap slots, each pointing
// to the next, ending in `U{}`.
fn (mut g FlatGen) gen_pointer_struct_init(node flat.Node, init_value u32) {
	pointer_type := g.tc.parse_type(init_value)
	if pointer_type is types.Pointer && node.children_count == 0 {
		base_type := unalias_type(pointer_type.base_type)
		// The default value of a pointer to a scalar is nil. Pointer-to-struct
		// defaults retain V's heap-initialized `T{}` behavior below.
		if base_type is types.Primitive || base_type is types.String || base_type is types.Enum {
			g.write('V_NULL')
			return
		}
	}
	mut heap_node := node
	heap_node.set_source_value_id(flat.source_type_syntax(init_value).raw_base())
	g.gen_heap_struct_init(heap_node)
}

// heap_copy_fn names the C allocation helper for a heap copy of `typ`.
// Pointer-free values use memdup_noscan, so a conservative GC neither scans
// them nor keeps unrelated objects alive through stale-looking bytes.
fn (g &FlatGen) heap_copy_fn(typ types.Type) string {
	if g.tc.allocation_layout(&typ).has(.scanned) {
		return 'memdup'
	}
	return 'memdup_noscan'
}

// gen_heap_struct_init emits heap struct init output for c.
fn (mut g FlatGen) gen_heap_struct_init(node flat.Node) {
	cpp_start := g.sb.len
	canonical_value_id := g.canonical_import_alias_type_text_in_file(node.source_value_id(), g.node_source_file(&node))
	canonical_base := flat.source_type_syntax(flat.source_type_syntax(canonical_value_id).source_wrapper_base()).generic_base()
	if canonical_value_id != node.source_value_id() && g.exact_known_import_type_text(canonical_base) != none {
		mut canonical_node := node
		canonical_node.set_source_value_id(canonical_value_id)
		g.gen_heap_struct_init(canonical_node)
		return
	}
	init_module := g.tc.cur_module
	parsed_init_type := g.tc.parse_type(node.source_value_id())
	// A literal of pointer type `&U` (a generic `T{}` with `T = &&U`, or `&T{}` with
	// `T = &U`) is itself a pointer value, so its heap copy is one more pointer slot,
	// holding the literal's own value. Unwrapping every pointer below allocated `U`
	// and returned a `U*` where a `U**` was expected.
	if parsed_init_type is types.Pointer {
		slot_ct := g.struct_init_c_type_name(node.source_value_id())
		g.write('(${slot_ct}*)memdup(&(${slot_ct}){')
		g.gen_pointer_struct_init(node, node.source_value_id())
		g.write('}, sizeof(${slot_ct}))')
		return
	}
	clean_init_type := unalias_type(types.unwrap_all_pointers(parsed_init_type))
	// A heap sum literal (a generic `T{}` with `T = &Sum` lowers to the sum's tag and
	// variant fields) is written with the sum's own C type. Looked up by name as a
	// struct, it took another module's struct of that name, v.reflection's `SumType`
	// for the program's own, and dropped the tag and variant as unknown fields.
	if clean_init_type is types.SumType {
		sum_ct := g.value_c_type(clean_init_type)
		sum_name := g.resolve_sum_name(clean_init_type.source_type_id())
		g.write('(${sum_ct}*)${g.heap_copy_fn(clean_init_type)}(&(${sum_ct}){')
		for i in 0 .. node.children_count {
			field := g.a.child_node(&node, i)
			if i > 0 {
				g.write(', ')
			}
			g.write('.${c_field_name(field.value)} = ')
			// Fixed-array sum fields need a brace initializer, not a typed array literal.
			g.gen_lowered_sum_field_value(sum_name, field)
		}
		g.write('}, sizeof(${sum_ct}))')
		return
	}
	mut name := if clean_init_type is types.Struct {
		g.struct_init_value_c_type(clean_init_type)
	} else {
		g.struct_init_c_type_name(node.source_value_id())
	}
	if clean_init_type is types.ArrayFixed && node.children_count == 0 {
		initializer := g.empty_fixed_array_initializer_string(clean_init_type)
		if alignment := g.global_fixed_array_pointer_alignment(clean_init_type) {
			g.write('(${name}*)v_aligned_memdup(&(${name})${initializer}, sizeof(${name}), ${alignment})')
		} else {
			g.write('(${name}*)${g.heap_copy_fn(clean_init_type)}(&(${name})${initializer}, sizeof(${name}))')
		}
		return
	}
	// A bare generic heap literal (`&Vec4{..}`) carries no type args; when the
	// surrounding expected type fixes them (e.g. a `&Vec4[f32]` return), emit the
	// concrete instance name so the materialized struct matches the value path.
	if inst := g.generic_struct_init_instance_ct_for_node(node) {
		name = inst
	}
	sum_name := g.resolve_sum_name(node.source_value_id())
	is_sum_literal := g.tc.sum_types.contains(sum_name)
	// A bare generic literal stores its fields under the concrete instance key (`Box[int]`);
	// the bare `node.value` (`Box`) entry is removed by monomorphization, so resolve the
	// instance for the fixed-array-field test, field-type lookups, and omitted-default emission.
	lookup_source_name := if inst_source_id := g.generic_struct_init_instance_name_for_node(node) {
		inst_source_id
	} else {
		node.source_value_id()
	}
	lookup_name := g.struct_init_fields_key(lookup_source_name, lookup_source_name)
	is_union_init := node.source_value_id() in g.tc.unions || lookup_name in g.tc.unions
	if is_union_init {
		mut seen := map[u32]bool{}
		if g.type_contains_interface_storage(parsed_init_type, mut seen) {
			g.gen_zeroed_union_init(node, name, lookup_name, true)
			return
		}
	}
	if !is_sum_literal && !g.is_interface_type_name(node.source_value_id())
		&& g.struct_init_has_fixed_array_field(node, lookup_name) {
		// Fixed-array fields can't be set in the `&(T){...}` compound literal; build
		// via a temp + memcpy and memdup the result.
		g.gen_struct_init_with_fixed_array_fields_impl(node, name, init_module, true)
		return
	}
	interface_fixed_fields := if !is_sum_literal && g.is_interface_type_name(node.source_value_id()) {
		g.interface_init_fixed_array_fields(node)
	} else {
		[]int{}
	}
	interface_fixed_tmp := if interface_fixed_fields.len > 0 { g.tmp_name() } else { '' }
	if interface_fixed_fields.len > 0 {
		g.write('({${name} ${interface_fixed_tmp} = (${name}){')
	}
	// With -gc vgc, use a compile-time pointer map for plain structs whose
	// pointer-bearing fields are all direct pointers or strings. Everything
	// else (alignment, fixed arrays, unions, nested pointer layouts) keeps
	// the existing conservative memdup path.
	mut vgc_ptrmap := ''
	mut vgc_ptr_words := 0
	if g.uses_gc(.vgc) && !is_union_init && !is_sum_literal
		&& interface_fixed_fields.len == 0 && clean_init_type is types.Struct {
		vgc_ptrmap, vgc_ptr_words = g.vgc_struct_ptrmap_expr(lookup_name, name)
	}
	use_vgc_typed := vgc_ptrmap.len > 0
	mut align_arg := ''
	mut seen_aligned := map[u32]bool{}
	if align := g.struct_decl_alignment_for_init_names(node.source_value_id(), lookup_name) {
		align_arg = struct_decl_alignment_memdup_arg(align, name)
		if interface_fixed_fields.len == 0 {
			g.write('(${name}*)v_aligned_memdup(&(${name}){')
		}
	} else if g.tc.requires_aligned_allocation(clean_init_type) || g.global_fixed_array_type_has_aligned_struct(clean_init_type, mut seen_aligned) {
		align_arg = 'V_ALIGNOF(${name})'
		if interface_fixed_fields.len == 0 {
			g.write('(${name}*)v_aligned_memdup(&(${name}){')
		}
	} else {
		if interface_fixed_fields.len == 0 {
			g.write(if use_vgc_typed {
				'(${name}*)vgc_memdup_typed(&(${name}){'
			} else {
				'(${name}*)${g.heap_copy_fn(clean_init_type)}(&(${name}){'
			})
		}
	}
	mut allowed_fields := map[string]bool{}
	if fields := g.struct_fields_for_type(lookup_name) {
		for f in fields {
			allowed_fields[f.name] = true
		}
	}
	mut set_fields := map[string]bool{}
	mut promoted_set_fields := map[string]bool{}
	mut promoted_roots := []PromotedStructInitField{}
	mut seen_promoted_roots := map[string]bool{}
	mut has_field := false
	if g.is_interface_type_name(node.source_value_id()) {
		if !g.struct_init_has_named_field(node, '_typ') {
			if tid := g.interface_init_typ_id(node) {
				g.write('._typ = ${tid}')
				has_field = true
			}
		}
		if !g.struct_init_has_named_field(node, '_object_is_boxed')
			&& g.interface_init_object_is_boxed(node) {
			if has_field {
				g.write(', ')
			}
			g.write('._object_is_boxed = true')
			has_field = true
		}
	}
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if i in interface_fixed_fields {
			set_fields[field.value] = true
			continue
		}
		mut promoted := PromotedStructInitField{}
		// `EmbedType: value` sets the embedded struct field itself. Its C field name
		// comes from the embed type (`veb__Context`), not the source key, and the two
		// collide when the outer struct shares the embed's short name
		// (`struct Context { veb.Context }`). Emit the correct embedded designator so
		// the value is not dropped (which flattens the embed's defaults) or written
		// under a non-existent member. A real field of the same name wins over the
		// embed short-name match, so only take this path when no direct field matches.
		if field.value.len > 0 && !g.struct_has_direct_named_field(lookup_name, field.value) {
			if emb := g.embedded_field_for_embed_key(lookup_name, field.value) {
				if has_field {
					g.write(', ')
				}
				g.write('.${c_field_name(emb.name)} = ')
				g.gen_struct_field_expr_for_field(g.a.child(field, 0), lookup_name, emb.name, emb.typ)
				// The embed's promoted fields are covered by initializing the whole
				// embedded value, so mark them (and any nested-embed fields) set, so the
				// flattened-defaults pass does not re-emit them. `emb.name` is the
				// qualified embed type (`veb.Context`), which resolves unambiguously.
				g.mark_embedded_promoted_fields_set(flat.source_type_id(emb.name), lookup_name, mut set_fields)
				has_field = true
				continue
			}
		}
		if field.value.len > 0 && allowed_fields.len > 0 && field.value !in allowed_fields {
			promoted = g.promoted_struct_init_field(lookup_name, field.value) or { continue }
		}
		if has_field {
			g.write(', ')
		}
		value_id := g.a.child(field, 0)
		if field.value.len == 0 {
			// Positional initializer (empty field name): emit a positional C value mapped
			// to the field at this index (mirrors gen_struct_init); a `. = v` designator
			// is invalid C.
			if sf := g.struct_field_at(lookup_name, i) {
				g.gen_struct_field_expr_for_field(value_id, lookup_name, sf.name, sf.typ)
				set_fields[sf.name] = true
			} else {
				g.gen_expr(value_id)
			}
			has_field = true
			continue
		}
		field_owner := if promoted.owner != 0 { promoted.owner } else { lookup_name }
		field_type := if promoted.owner != 0 {
			promoted.typ
		} else {
			g.struct_field_type(lookup_name, field.value) or {
				types.Type(types.Unknown{
					reason: 'unknown struct field'
				})
			}
		}
		designator := if promoted.designator.len > 0 {
			promoted.designator
		} else {
			g.init_field_c_name(lookup_name, field.value)
		}
		g.write('.${designator} = ')
		value_node := g.a.node(value_id)
		if is_wrapped_c_type(name) && field.value == 'value' && value_node.kind == .prefix
			&& value_node.op == .amp {
			g.gen_expr(value_id)
		} else if is_sum_literal {
			g.gen_lowered_sum_field_value(sum_name, field)
		} else {
			if field_type !is types.Unknown {
				if g.struct_field_value_is_plainly_incompatible(value_id, field_type) {
					g.gen_default_value_for_type(field_type)
				} else {
					g.gen_struct_field_expr_for_field(value_id, field_owner, field.value, field_type)
				}
			} else {
				g.gen_expr(value_id)
			}
		}

		if promoted.root.len > 0 {
			set_fields[promoted.root] = true
			promoted_set_fields[promoted.designator] = true
			if !seen_promoted_roots[promoted.root] {
				seen_promoted_roots[promoted.root] = true
				promoted_roots << promoted
			}
		} else {
			set_fields[field.value] = true
		}
		has_field = true
	}
	after_fields_module := g.tc.cur_module
	g.tc.cur_module = init_module
	sname := g.struct_init_default_owner(lookup_source_name)
	g.tc.cur_module = after_fields_module
	if is_union_init {
		if !has_field {
			g.write('0')
		}
		if align_arg.len > 0 {
			g.write('}, sizeof(${name}), ${align_arg})')
		} else {
			g.write('}, sizeof(${name}))')
		}
		return
	}
	for promoted in promoted_roots {
		has_field = g.gen_promoted_root_declared_default(sname, promoted.root, promoted.root_type, c_field_name(promoted.root), mut promoted_set_fields, has_field)
		has_field = g.gen_promoted_struct_defaults(promoted.root_type, c_field_name(promoted.root), mut promoted_set_fields, has_field)
	}
	has_field = g.gen_struct_default_fields(sname, mut set_fields, has_field)
	resolved_defaults_key := if info := g.find_struct_decl(sname) {
		info.full_name
	} else {
		sname
	}
	defaults_key := if lookup_name in g.tc.structs {
		lookup_name
	} else {
		resolved_defaults_key
	}
	if defaults_key in g.tc.structs {
		for f in g.tc.structs[defaults_key] {
			if f.name in set_fields {
				continue
			}
			has_field = g.gen_unset_struct_field_default(sname, f.name, f.typ, g.init_field_c_name(sname, f.name), has_field)
		}
	}
	if !has_field {
		g.write(g.struct_zero_fill(lookup_name))
	}
	if interface_fixed_fields.len > 0 {
		g.write('};')
		for i in interface_fixed_fields {
			field := g.a.child_node(&node, i)
			cfield := g.init_field_c_name(lookup_name, field.value)
			g.write_fixed_field_copy('${interface_fixed_tmp}.${cfield}', g.a.child(field, 0), g.tc.parse_type(field.typ))
		}
		if align_arg.len > 0 {
			g.write(' (${name}*)v_aligned_memdup(&${interface_fixed_tmp}, sizeof(${name}), ${align_arg});})')
		} else {
			g.write(' (${name}*)memdup(&${interface_fixed_tmp}, sizeof(${name}));})')
		}
	} else if align_arg.len > 0 {
		g.write('}, sizeof(${name}), ${align_arg})')
	} else if use_vgc_typed {
		g.write('}, (int)sizeof(${name}), (u64)(${vgc_ptrmap}), (u8)${vgc_ptr_words})')
	} else {
		g.write('}, sizeof(${name}))')
	}
	g.cpp_order_struct_initializer(cpp_start, name, lookup_name)
}

// vgc_upper_words returns an upper bound, in pointer-sized words, for the
// storage of typ. Each field is rounded up to a whole word, so the sum
// overestimates actual offsets: a result below 64 words proves every pointer
// offset is representable in the u64 map. Unknown or unbounded layouts
// return 128 to force conservative scanning.
fn (g &FlatGen) vgc_upper_words(typ &types.Type, mut seen map[u32]bool) int {
	// On a non-64-bit target a u64 or f64 field spans several pointer words
	// and alignment padding can push later fields even further, so the word
	// count cannot be bounded cheaply. Conservative scanning is always safe.
	if g.target.pointer_bits != 64 {
		return 128
	}
	clean := unalias_type(typ)
	match clean {
		types.Pointer {
			return 1
		}
		types.String {
			// A V string is 24 bytes (pointer, length, capacity): three
			// pointer-sized words on a 64-bit target. Counting only two
			// would underestimate later pointer offsets and emit a 64-bit
			// map that cannot name them (for example `1ULL << 66`).
			return 3
		}
		types.Primitive {
			// size is in bits; size 0 is the platform int. Round up to words.
			if clean.size == 0 {
				return 1
			}
			return (int(clean.size) + 63) / 64
		}
		types.Char, types.Rune, types.ISize, types.USize, types.Enum {
			return 1
		}
		types.ArrayFixed {
			elem_w := g.vgc_upper_words(clean.elem_type, mut seen)
			if elem_w < 0 || clean.len < 0 {
				return 128
			}
			total := elem_w * clean.len
			return if total > 128 { 128 } else { total }
		}
		types.Struct {
			sid := clean.source_type_id()
			if sid in seen {
				return 128
			}
			seen[sid] = true
			fields := g.tc.structs[sid] or {
				g.tc.structs[flat.source_type_syntax(sid).unqualified()] or { []types.StructField{} }
			}
			mut total := 0
			for f in fields {
				w := g.vgc_upper_words(f.typ, mut seen)
				if w < 0 || total + w > 128 {
					seen.delete(sid)
					return 128
				}
				total += w
			}
			seen.delete(sid)
			return total
		}
		types.Alias {
			return g.vgc_upper_words(clean.base_type, mut seen)
		}
		types.OptionType, types.ResultType {
			return 128
		}
		else {
			// Dynamic arrays, maps, interfaces, sums, channels and anything
			// unrecognized: bound by the header alone when used for offset
			// tracking, but such fields already force conservative scanning
			// as non-direct references. Return a small header bound.
			return 4
		}
	}
}

// vgc_struct_ptrmap_expr builds a C expression with one bit per pointer word
// of a struct, using offsetof so the compiler, not the V code generator, owns
// the target's field layout. Only direct pointer/string fields are precise;
// a field that contains pointers in a nested layout makes the whole struct
// fall back to conservative scanning, which is always safe. A word count is
// returned alongside the expression for vgc_memdup_typed's ptr_words argument.
// A 64-bit map cannot name word 64 or later: any pointer whose upper-bound
// word offset reaches 64 (for example a pointer after a [64]u64 pad) falls
// back to conservative scanning so the shift never has undefined behavior
// and no reachable child is missed.
fn (g &FlatGen) vgc_struct_ptrmap_expr(source_id u32, c_name string) (string, int) {
	fields := g.struct_fields_for_type(source_id) or { return '', 0 }
	mut terms := []string{}
	mut words := 0
	mut off_words := 0
	for field in fields {
		typ := unalias_type(field.typ)
		direct := typ is types.Pointer || typ is types.String
		mut seen := map[u32]bool{}
		if !g.type_is_reftype(field.typ, mut seen) {
			mut wsz := map[u32]bool{}
			off_words += g.vgc_upper_words(field.typ, mut wsz)
			continue
		}
		if !direct {
			// Nested pointers, arrays, maps, interfaces and sums need a
			// layout-aware recursive map. Keep the conservative path for now.
			return '', 0
		}
		if words >= 64 {
			return '', 0
		}
		// The map is 64 bits: a pointer at word 64 or later cannot be named.
		// off_words overestimates the true offset, so this may fall back
		// more often than strictly needed, but never misses a required one.
		if off_words >= 64 {
			return '', 0
		}
		cfield := g.init_field_c_name(source_id, field.name)
		terms << '((u64)1 << ((offsetof(${c_name}, ${cfield})) / sizeof(voidptr)))'
		words++
		off_words += if typ is types.String {
			// Three words per string: see vgc_upper_words above. A 22-string
			// prefix already reaches word 66, past the 64-bit map, so the
			// off_words >= 64 guard falls back to conservative scanning.
			3
		} else {
			1
		}
	}
	if words == 0 {
		return '', 0
	}
	return terms.join(' | '), words
}

fn (g &FlatGen) struct_init_has_named_field(node flat.Node, name string) bool {
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.value == name {
			return true
		}
	}
	return false
}

// gen_struct_default_fields emits struct default fields output for c.
// DeferredFixedArrayDefault is a declared default for a fixed-array field that
// cannot go in the compound literal, because an array member is not assignable
// there. It carries the declaring source (module, file and, for a specialized
// generic, its concrete arguments) so the default expression is generated in the
// scope it was written in, after the literal has been closed.
struct DeferredFixedArrayDefault {
	name   string
	value  flat.NodeId
	typ    types.Type
	source StructDefaultDeclSource
}

// DeferredLargeFixedArrayDefault is a fixed array field whose uniform element
// defaults are assigned after the compound literal instead of being unrolled.
struct DeferredLargeFixedArrayDefault {
	cfield string
	fixed  types.ArrayFixed
}

fn (mut g FlatGen) gen_struct_default_fields(type_name_id u32, mut set_fields map[string]bool, has_field bool) bool {
	mut deferred := []DeferredFixedArrayDefault{}
	return g.gen_struct_default_fields_deferring_fixed_arrays(type_name_id, mut set_fields, has_field, false, mut deferred)
}

fn (mut g FlatGen) gen_struct_default_fields_deferring_fixed_arrays(type_name_id u32, mut set_fields map[string]bool, has_field bool, defer_fixed_arrays bool, mut deferred []DeferredFixedArrayDefault) bool {
	mut has := has_field
	source := g.struct_default_decl_source(type_name_id) or { return has }
	info := source.info
	old_ctx := g.enter_struct_default_source(source)
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind != .field_decl || field.children_count == 0 || field.value in set_fields {
			continue
		}
		field_default_type := g.struct_default_field_type_for_source(source, field)
		// A `shared` fixed array is pointer-backed wrapper storage, not an inline array
		// member, so it belongs in the compound literal below, where the wrapper is
		// allocated. Deferring it would memcpy into a null pointer. The two paths that
		// collect explicitly set fixed-array fields make the same exclusion.
		defer_this_field := defer_fixed_arrays && array_fixed_type(field_default_type) != none
			&& g.shared_field_info(info.full_name, field.value) == none
		if defer_this_field {
			deferred << DeferredFixedArrayDefault{
				name:   field.value
				value:  g.a.child(field, 0)
				typ:    field_default_type
				source: source
			}
			set_fields[field.value] = true
			continue
		}
		if has {
			g.write(', ')
		}
		g.write('.${g.cname(field.value)} = ')
		g.gen_struct_field_expr_for_field(g.a.child(field, 0), source.owner_name, field.value,
			field_default_type)
		set_fields[field.value] = true
		has = true
	}
	g.restore_struct_default_context(old_ctx)
	return has
}

// StructDefaultContext is the generator state that a declared struct default is
// emitted in: the declaring module and file, and the generic parameters that the
// default's type text is specialized with.
struct StructDefaultContext {
	module_name    string
	file           string
	default_module string
	generic_params []string
	generic_args   flat.TypeTextList
}

// enter_struct_default_source switches to the declaration context of `source`,
// so its default expressions resolve names (and generic parameters) the way they
// were written. It returns the previous context for restore_struct_default_context.
fn (mut g FlatGen) enter_struct_default_source(source StructDefaultDeclSource) StructDefaultContext {
	old := StructDefaultContext{
		module_name:    g.tc.cur_module
		file:           g.tc.cur_file
		default_module: g.struct_default_module
		generic_params: g.struct_default_generic_params
		generic_args:   g.struct_default_generic_args
	}
	g.tc.cur_module = source.info.module
	g.tc.cur_file = source.info.file
	g.struct_default_module = source.info.module
	g.struct_default_generic_params = source.params
	g.struct_default_generic_args = source.args
	return old
}

fn (mut g FlatGen) restore_struct_default_context(old StructDefaultContext) {
	g.tc.cur_module = old.module_name
	g.tc.cur_file = old.file
	g.struct_default_module = old.default_module
	g.struct_default_generic_params = old.generic_params
	g.struct_default_generic_args = old.generic_args
}

// struct_default_decl_source finds the declaration that holds the field defaults
// of `type_name`. A specialized generic (`Box[int]`) has no declaration of its
// own, so it resolves to the generic source declaration, together with the
// concrete arguments its default expressions are specialized with.
fn (g &FlatGen) struct_default_decl_source(type_name_id u32) ?StructDefaultDeclSource {
	if info := g.find_struct_decl(type_name_id) {
		return StructDefaultDeclSource{
			info:       info
			owner_name: info.full_name
		}
	}
	base_source_id, args_source_ids, ok := g.shared_generic_app_parts(type_name_id)
	base_source_id_2 := base_source_id

	if !ok || args_source_ids.len == 0 {
		return none
	}
	info := g.find_struct_decl(base_source_id_2) or { return none }
	params := info.node.generic_params()
	if params.len == 0 || params.len != args_source_ids.len {
		return none
	}
	return StructDefaultDeclSource{
		info:       info
		owner_name: type_name_id
		params:     params
		args:       flat.TypeTextList{ ids: g.struct_default_canonical_generic_args(args_source_ids.clone()) }
	}
}

fn (g &FlatGen) struct_default_canonical_generic_args(args_ids []u32) []u32 {
	mut canonical := []u32{cap: args_ids.len}
	for arg in args_ids {
		canonical << g.struct_default_canonical_type_text(arg, g.tc.cur_module, g.tc.cur_file)
	}
	return canonical
}

// shared_type_wrapper_composition preserves the legacy source wrapper precedence.
fn shared_type_wrapper_composition(shape flat.SourceTypeShape) ?flat.SourceTypeComposition {
	if shape.has(.pointer) { return .pointer }
	if shape.has(.mutable_type) { return .mutable_parameter }
	if shape.has(.option_type) { return .option }
	if shape.has(.result_type) { return .result }
	if shape.has(.variadic) { return .variadic_parameter }
	if shape.has(.shared_type) { return .shared_type }
	if shape.has(.atomic_type) { return .atomic_type }
	if shape.has(.channel_type) { return .channel }
	if shape.has(.thread_type) { return .thread }
	if shape.has(.array_type) { return .array }
	return none
}

fn (g &FlatGen) struct_default_canonical_type_text(typ_id u32, module_name string, file string) u32 {
	clean := flat.source_type_syntax(typ_id).trimmed()
	if clean == 0 { return typ_id }
	shape := flat.source_type_shape(clean)
	syntax := flat.source_type_syntax(clean)
	if kind := shared_type_wrapper_composition(shape) {
		return flat.source_type_composition_one(kind, g.struct_default_canonical_type_text(syntax.raw_base(), module_name, file))
	}
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		if !syntax.function_closed() { return clean }
		mut parts := []u32{cap: syntax.cgen_function_params().len + 1}
		for part in syntax.cgen_function_params() {
			if part == 0 { continue }
			parts << g.struct_default_canonical_fn_param_text(part, module_name, file)
		}
		if syntax.function_result() != 0 {
			parts << g.struct_default_canonical_type_text(syntax.function_result(), module_name, file)
		}
		kind := if syntax.function_result() != 0 {
			if shape.has(.function_spaced) {
				flat.SourceTypeComposition.function_type_spaced
			} else {
				flat.SourceTypeComposition.function_type
			}
		} else {
			if shape.has(.function_spaced) {
				flat.SourceTypeComposition.void_function_type_spaced
			} else {
				flat.SourceTypeComposition.void_function_type
			}
		}
		return flat.source_type_composition(kind, parts)
	}
	if shape.has(.map_type) && syntax.bracket_closed() {
		return flat.source_type_composition_two(.map,
			g.struct_default_canonical_type_text(syntax.bracket_raw_inner(), module_name, file),
			g.struct_default_canonical_type_text(syntax.raw_base(), module_name, file))
	}
	if shape.has(.leading_bracket) && syntax.bracket_closed() {
		return flat.source_type_composition_two(.fixed_array, syntax.bracket_raw_inner(),
			g.struct_default_canonical_type_text(syntax.raw_base(), module_name, file))
	}
	if syntax.tuple_like() && syntax.tuple_contains_comma() {
		mut parts := []u32{cap: syntax.tuple_components().len}
		for part in syntax.tuple_components() {
			parts << g.struct_default_canonical_type_text(part, module_name, file)
		}
		return flat.source_type_composition(.multi_return, parts)
	}
	if syntax.cgen_app_valid() {
		mut parts := []u32{cap: syntax.cgen_app_args().len + 1}
		parts << g.struct_default_canonical_type_text(syntax.cgen_app_base(), module_name, file)
		for arg in syntax.cgen_app_args() {
			parts << g.struct_default_canonical_type_text(arg, module_name, file)
		}
		return flat.source_type_composition(.generic, parts)
	}
	return g.struct_default_canonical_leaf_type_text(clean, module_name, file)
}

fn (g &FlatGen) struct_default_canonical_fn_param_text(param_id u32, module_name string, file string) u32 {
	clean := flat.source_type_syntax(param_id).trimmed()
	shape := flat.source_type_shape(clean)
	syntax := flat.source_type_syntax(clean)
	if shape.has(.mutable_type) {
		return flat.source_type_composition_one(.mutable_parameter,
			g.struct_default_canonical_fn_param_text(syntax.raw_base(), module_name, file))
	}
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		return g.struct_default_canonical_type_text(clean, module_name, file)
	}
	if syntax.top_space_valid() && syntax.top_space_tail() != 0 {
		return flat.source_type_composition_two(.named_parameter, syntax.top_space_head(),
			g.struct_default_canonical_type_text(syntax.top_space_tail(), module_name, file))
	}
	return g.struct_default_canonical_type_text(clean, module_name, file)
}

fn (g &FlatGen) struct_default_canonical_leaf_type_text(name_id u32, module_name string, file string) u32 {
	clean_id := g.canonical_import_alias_type_text_in_file(name_id, file)
	shape := flat.source_type_shape(clean_id)
	if shape.has(.dotted) || module_name.len == 0 || module_name == 'builtin'
		|| types.is_builtin_type_name_id(clean_id) {
		return clean_id
	}
	// Declaration indexes still use declaration-name text.
	clean := flat.source_type_name(clean_id)
	mut imported := u32(0)
	for candidate_id in g.tc.file_selective_import_ids(file, clean_id) or { []u32{} } {
		if !g.struct_default_type_id_known(candidate_id) { continue }
		if imported != 0 && imported != candidate_id { return clean_id }
		imported = candidate_id
	}
	if imported != 0 { return imported }
	lookup := qualify_name_in_module(module_name, clean)
	if g.struct_default_type_key_known(lookup) {
		if module_name == 'main' {
			return flat.source_type_composition_two(.qualified, flat.source_type_id('main'), clean_id)
		}
		return flat.source_type_id(lookup)
	}
	return clean_id
}

fn (g &FlatGen) struct_default_type_key_known(name string) bool {
	name_id := flat.source_type_existing_id(name) or { return false }
	return g.struct_default_type_id_known(name_id)
}

// struct_default_type_id_known reports whether a spelling ID names a declared type.
fn (g &FlatGen) struct_default_type_id_known(name_id u32) bool {
	return name_id in g.tc.structs || g.tc.type_aliases.contains(name_id) || name_id in g.tc.interface_names
		|| g.tc.sum_types.contains(name_id) || name_id in g.tc.enum_names || name_id in g.tc.flag_enums
		|| name_id in g.struct_decl_infos
}

fn promoted_struct_init_has_descendant(set_fields map[string]bool, designator string) bool {
	prefix := '${designator}.'
	for field, _ in set_fields {
		if field.starts_with(prefix) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) gen_promoted_root_declared_default(owner_type_id u32, field_name string, field_type_id u32, designator_prefix string, mut initialized_fields map[string]bool, has_field bool) bool {

	// A specialized generic outer (`Outer[i64]`) has no declaration of its own, so
	// the embedded root's declared initializer only exists on the generic source.
	// Recover it together with the concrete generic arguments the initializer's
	// expressions are specialized with.
	source := g.struct_default_decl_source(owner_type_id) or { return has_field }
	info := source.info
	old_ctx := g.enter_struct_default_source(source)
	mut has := has_field
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind != .field_decl || field.children_count == 0 {
			continue
		}
		if field.value != field_name && c_field_name(field.value) != c_field_name(field_name) {
			continue
		}
		has = g.gen_promoted_struct_literal_default(g.a.child(field, 0), field_type_id, designator_prefix, mut initialized_fields, has)
		break
	}
	g.restore_struct_default_context(old_ctx)
	return has
}

fn (mut g FlatGen) gen_promoted_struct_literal_default(value_id flat.NodeId, type_name_id u32, designator_prefix string, mut initialized_fields map[string]bool, has_field bool) bool {
	value := g.a.node(value_id)
	if value.kind != .struct_init {
		return has_field
	}
	lookup_name := g.struct_init_fields_key(g.struct_init_lookup_type_name(g.generic_default_type_id(value.source_value_id())), type_name_id)
	mut has := has_field
	for i in 0 .. value.children_count {
		field := g.a.child_node(value, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		field_info := if field.value.len > 0 {
			g.struct_field_named(lookup_name, field.value) or { continue }
		} else {
			g.struct_field_at(lookup_name, i) or { continue }
		}
		field_designator := '${designator_prefix}.${c_field_name(field_info.name)}'
		if field_designator in initialized_fields {
			continue
		}
		value_child := g.a.child(field, 0)
		if promoted_struct_init_has_descendant(initialized_fields, field_designator) {
			clean_type := unalias_type(field_info.typ)
			if clean_type is types.Struct {
				has = g.gen_promoted_struct_literal_default(value_child, clean_type.source_type_id(), field_designator, mut initialized_fields, has)
			}
			continue
		}
		if has {
			g.write(', ')
		}
		g.write('.${field_designator} = ')
		g.gen_struct_field_expr_for_field(value_child, lookup_name, field_info.name, field_info.typ)
		initialized_fields[field_designator] = true
		has = true
	}
	return has
}

// gen_promoted_struct_defaults emits the defaults that remain inside a partially
// initialized embedded struct. Nested designators keep the promoted expressions in
// source order while avoiding a second initializer for the whole embedded field.
fn (mut g FlatGen) gen_promoted_struct_defaults(type_name_id u32, designator_prefix string, mut promoted_set_fields map[string]bool, has_field bool) bool {
	mut has := has_field
	lookup_name := g.struct_init_fields_key(type_name_id, type_name_id)
	mut explicitly_defaulted := map[string]bool{}
	if source := g.struct_default_decl_source(type_name_id) {
		info := source.info
		old_ctx := g.enter_struct_default_source(source)
		for i in 0 .. info.node.children_count {
			field := g.a.child_node(&info.node, i)
			if field.kind != .field_decl || field.children_count == 0 {
				continue
			}
			field_designator := '${designator_prefix}.${c_field_name(field.value)}'
			if field_designator in promoted_set_fields {
				continue
			}
			if promoted_struct_init_has_descendant(promoted_set_fields, field_designator) {
				field_type := g.struct_default_field_type_for_source(source, field)
				clean_type := unalias_type(field_type)
				if clean_type is types.Struct {
					has = g.gen_promoted_struct_literal_default(g.a.child(field, 0), clean_type.source_type_id(), field_designator, mut promoted_set_fields, has)
				}
				continue
			}
			if has {
				g.write(', ')
			}
			g.write('.${field_designator} = ')
			g.gen_struct_field_expr_for_field(g.a.child(field, 0), source.owner_name, field.value,
				g.struct_default_field_type_for_source(source, field))
			explicitly_defaulted[field.value] = true
			has = true
		}
		g.restore_struct_default_context(old_ctx)
	}
	defaults_type_id := if lookup_name in g.tc.structs {
		lookup_name
	} else {
		g.tc.unlocked_struct_specialization(type_name_id) or { type_name_id }
	}
	if defaults_type_id !in g.tc.structs {
		return has
	}
	for field in g.tc.structs[defaults_type_id] {
		field_designator := '${designator_prefix}.${c_field_name(field.name)}'
		if field_designator in promoted_set_fields || field.name in explicitly_defaulted {
			continue
		}
		if promoted_struct_init_has_descendant(promoted_set_fields, field_designator) {
			clean_type := unalias_type(field.typ)
			if clean_type is types.Struct {
				has = g.gen_promoted_struct_defaults(clean_type.source_type_id(), field_designator, mut promoted_set_fields, has)
			}
			continue
		}
		has = g.gen_unset_struct_field_default(defaults_type_id, field.name, field.typ, field_designator, has)
	}
	return has
}

fn (mut g FlatGen) struct_default_field_type_for_source(
	source StructDefaultDeclSource,
	field flat.Node
) types.Type {
	field_type := if source.params.len > 0 && source.params.len == source.args.ids.len {
		substitute_shared_generic_type_text(field.typ, source.params, source.args.ids)
	} else {
		field.typ
	}
	return g.struct_default_field_type_text(source.info, field_type)
}

fn (mut g FlatGen) struct_default_field_type_text(
	info StructDeclInfo,
	field_type_id u32
) types.Type {
	field_type := flat.source_type_name(field_type_id)
	// A qualified name (including a `main.` generic argument canonicalized on the
	// caller's side) is exact. A bare name must keep resolving in the declaring
	// module first, or a same-named type of `main` would shadow it.
	if flat.source_type_shape(field_type_id).has(.dotted) {
		if exact := g.exact_known_import_type_text(field_type_id) {
			return exact
		}
	}
	if field_type_id != 0 && !flat.source_type_shape(field_type_id).has(.dotted) && info.module.len > 0 && info.module != 'main'
		&& info.module != 'builtin' {
		qtyp := '${info.module}.${field_type}'
		if qtyp_id := flat.source_type_existing_id(qtyp) {
			if qtyp_id in g.tc.enum_names || qtyp_id in g.tc.structs || g.tc.sum_types.contains(qtyp_id)
				|| qtyp_id in g.tc.interface_names {
				return *g.tc.parse_type(qtyp_id)
			}
		}
	}
	return *g.tc.parse_type(field_type_id)
}

// generic_default_type_text specializes type text from a generic struct's
// declared default (`sizeof(T)`, `[]T{}`) with the concrete arguments of the
// specialization whose default is being emitted.
fn (g &FlatGen) generic_default_type_text(type_text string) string {
	if g.struct_default_generic_params.len > 0
		&& g.struct_default_generic_params.len == g.struct_default_generic_args.ids.len {
		return flat.source_type_name(substitute_shared_generic_type_text(flat.source_type_id(type_text), g.struct_default_generic_params,
			g.struct_default_generic_args.ids))
	}
	return type_text
}

// generic_default_type_id specializes a source spelling while retaining unchanged IDs.
fn (g &FlatGen) generic_default_type_id(type_id u32) u32 {
	if g.struct_default_generic_params.len > 0
		&& g.struct_default_generic_params.len == g.struct_default_generic_args.ids.len {
		return substitute_shared_generic_type_text(type_id, g.struct_default_generic_params,
			g.struct_default_generic_args.ids)
	}
	return type_id
}

// generic_default_display_type_text is generic_default_type_text for a type
// name that is displayed (`typeof[T]().name`). Canonical arguments qualify
// program types as `main.X`, which is not part of their displayed name.
fn (g &FlatGen) generic_default_display_type_text(type_text string) string {
	specialized := g.generic_default_type_text(type_text)
	if specialized == type_text {
		return type_text
	}
	return types.strip_main_module_qualifier(specialized)
}

// generic_default_param_type_name returns the display name (`T.name`) of the
// concrete argument bound to generic parameter `name` in a recovered default.
fn (g &FlatGen) generic_default_param_type_name(name string) ?string {
	if g.struct_default_generic_params.len == 0
		|| g.struct_default_generic_params.len != g.struct_default_generic_args.ids.len {
		return none
	}
	for i, param in g.struct_default_generic_params {
		if param == name {
			return typeof_display_type_name(types.strip_main_module_qualifier(flat.source_type_name(g.struct_default_generic_args.ids[i])))
		}
	}
	return none
}

// resolved_struct_decl_name is the name that finds the declaration of a resolved struct type
// in any module. A program struct has a bare name there, which a lookup in another module
// takes for the struct of that module if it has one with the same name.
fn (g &FlatGen) resolved_struct_decl_name(type_name_id u32) u32 {
	if g.tc.cur_module in ['', 'main', 'builtin'] { return type_name_id }
	shape := flat.source_type_shape(type_name_id)
	if shape.has(.dotted) || shape.has(.bracketed) { return type_name_id }
	decl_module := g.tc.struct_modules[type_name_id] or { return type_name_id }
	if decl_module !in ['', 'main'] { return type_name_id }
	return flat.source_type_composition_two(.qualified, flat.source_type_id('main'), type_name_id)
}

// registered_struct_name returns the name that the fields of a struct are registered
// under: `mod.Box[Doc]` for `mod.Box[main.Doc]`, which locks the program type `Doc`.
fn (g &FlatGen) registered_struct_name(type_name_id u32) u32 {
	if type_name_id in g.tc.structs { return type_name_id }
	return g.tc.unlocked_struct_specialization(type_name_id) or {
		g.tc.qualify_type_name(type_name_id)
	}
}

// gen_default_value_for_type emits default value for type output for c.
fn (mut g FlatGen) gen_default_value_for_type(typ types.Type) {
	clean_typ := unalias_type(typ)
	tracks_recursive_default := clean_typ is types.Struct || clean_typ is types.SumType
		|| clean_typ is types.Pointer
	if tracks_recursive_default {
		key := clean_typ.source_type_id()
		if g.default_value_stack[key] {
			if clean_typ is types.Pointer {
				g.write('V_NULL')
			} else if clean_typ is types.SumType && g.shallow_default_value_depth == 0 {
				mut recursive_sums := map[u32]bool{}
				g.gen_recursive_default_sum_value(clean_typ, mut recursive_sums)
			} else {
				ct := g.value_c_type(clean_typ)
				if clean_typ is types.Struct {
					g.write('${g.default_aggregate_open(ct)}${g.struct_zero_fill(clean_typ.source_type_id())}}')
				} else {
					g.write('${g.default_aggregate_open(ct)}0}')
				}
			}
			return
		}
		g.default_value_stack[key] = true
		g.gen_default_value_for_clean_type(clean_typ)
		g.default_value_stack.delete(key)
		return
	}
	g.gen_default_value_for_clean_type(clean_typ)
}

fn (mut g FlatGen) gen_default_value_for_clean_type(clean_typ types.Type) {
	if clean_typ is types.Primitive && (clean_typ.size > 64 || types.is_packed_integer(clean_typ)) && types.is_custom_integer(clean_typ) {
		g.write(g.default_aggregate_open(g.value_c_type(clean_typ)) + '{0}}')
		return
	}
	if clean_typ is types.Map {
		g.write_new_map(clean_typ.key_type, clean_typ.value_type)
		return
	}
	if clean_typ is types.Array {
		g.write(g.array_allocation_expr(clean_typ.elem_type, '0', '0'))
		return
	}
	if clean_typ is types.Channel {
		g.write('sync__new_channel_st((u32)(0), (u32)(sizeof(${g.value_sizeof_target(clean_typ.elem_type)})))')
		return
	}
	if clean_typ is types.String {
		if g.static_c_initializer {
			g.write('{(u8*)"", 0, 1}')
			return
		}
		sid := g.intern_string('')
		g.write('_s${sid}')
		return
	}
	if clean_typ is types.Enum {
		if expr := g.enum_default_value_expr_for_type(clean_typ.source_type_id()) {
			g.write(expr)
		} else {
			g.write('0')
		}
		return
	}
	if clean_typ is types.Pointer {
		base_type := unalias_type(clean_typ.base_type)
		if base_type is types.SumType {
			ct := g.tc.c_type(clean_typ)
			base_ct := g.value_c_type(base_type)
			g.write('(${ct})memdup((${base_ct}[]){')
			g.gen_default_value_for_type(base_type)
			g.write('}, sizeof(${base_ct}))')
			return
		}
	}
	if clean_typ is types.SumType {
		if g.shallow_default_value_depth > 0 {
			ct := g.value_c_type(clean_typ)
			g.write('(${ct}){0}')
			return
		}
		sum_name_id := g.resolve_sum_name(clean_typ.source_type_id())
		variants := g.tc.sum_types.type_ids(sum_name_id) or { []u32{} }
		if variants.len > 0 {
			variant := variants[0]
			variant_type := unalias_type(g.tc.parse_type(variant))
			ct := g.value_c_type(clean_typ)
			variant_field := string(sum_field_name(flat.source_type_name(variant)))
			g.write(g.sum_initializer_prefix(sum_name_id, ct, g.sum_type_index(sum_name_id, variant), variant_field, false))
			if variant_type is types.Pointer {
				g.write('V_NULL')
				g.write(g.sum_initializer_suffix(false))
				return
			}
			if variant_type is types.ArrayFixed {
				g.write(g.empty_fixed_array_initializer_string(variant_type))
			} else {
				g.gen_default_value_for_type(variant_type)
			}
			g.write(g.sum_initializer_suffix(false))
			return
		}
	}
	raw_typ := clean_typ
	if clean_typ is types.OptionType || clean_typ is types.ResultType {
		ct := g.optional_type_name(clean_typ)
		g.write('${g.default_aggregate_open(ct)}.ok = false}')
		return
	}
	if clean_typ is types.Struct
		&& (!flat.source_type_query(clean_typ.source_type_id()).has(.c_prefix) || g.struct_needs_default_init(clean_typ.source_type_id())) {
		ct := g.tc.c_type(raw_typ)
		init := flat.Node{
			kind:  .struct_init
			value: flat.source_type_name(clean_typ.source_type_id())
			typ:   clean_typ.source_type_id()
		}
		if !g.static_c_initializer
			&& g.struct_init_has_fixed_array_field(init, clean_typ.source_type_id()) {
			// Nested defaults need the same array-member copies as an explicit literal.
			g.gen_struct_init_with_fixed_array_fields(init, ct, g.tc.cur_module)
			return
		}
		cpp_start := g.sb.len
		g.write(g.default_aggregate_open(ct))
		mut set_fields := map[string]bool{}
		type_name_id := clean_typ.source_type_id()
		mut has_field := g.gen_struct_default_fields(g.resolved_struct_decl_name(type_name_id), mut set_fields, false)
		sname_id := g.registered_struct_name(type_name_id)
		if sname_id in g.tc.structs {
			for f in g.tc.structs[sname_id] {
				if f.name in set_fields {
					continue
				}
				has_field = g.gen_unset_struct_field_default(sname_id, f.name, f.typ, g.cname(f.name), has_field)
			}
		}
		if !has_field {
			g.write(g.struct_zero_fill(sname_id))
		}
		g.write('}')
		g.cpp_order_struct_initializer(cpp_start, ct, sname_id)
		return
	}
	ct := g.value_c_type(clean_typ)
	if g.is_scalar_c_type(ct) {
		g.write(g.scalar_zero_init(ct))
		return
	}
	if clean_typ is types.ArrayFixed {
		mut seen := map[u32]bool{}
		if g.field_zero_fill(clean_typ, mut seen) != '0' {
			g.write('${g.default_aggregate_open(ct)}}')
			return
		}
	}
	g.write('${g.default_aggregate_open(ct)}0}')
}

// default_aggregate_open opens the initializer of a default aggregate value. A C static
// initializer already supplies its type, and GCC before 12 rejects compound literals nested
// in the compound literal of a static (`(Heap){.central = {(Central){...}}}`) as not
// constant, so it gets bare braces there. C++ keeps the typed form that
// cpp_order_struct_initializer reorders.
fn (g &FlatGen) default_aggregate_open(ct string) string {
	if g.static_c_initializer && g.ccompiler != 'cplusplus' {
		return '{'
	}
	return '(${ct}){'
}

fn (g &FlatGen) enum_default_value_expr_for_type(type_name_id u32) ?string {
	if g.enum_type_name_is_flag(type_name_id) {
		return '0'
	}
	fields := g.enum_fields_for_type(type_name_id) or { return none }
	if fields.len == 0 {
		return none
	}
	if expr := g.enum_value_expr_for_type(type_name_id, fields[0]) {
		return expr
	}
	return '0'
}

// enum_nonzero_default_expr returns the C value of an enum's default, its first member,
// when that value is not 0, or comes from C (`a = C.FOO`) and may not be 0. Zeroed storage
// already holds the default of the other enums, and of flag enums, whose default is 0.
fn (g &FlatGen) enum_nonzero_default_expr(typ types.Type) ?string {
	clean := default_init_unalias_type(typ)
	if clean !is types.Enum {
		return none
	}
	enum_type := clean as types.Enum
	type_name_id := enum_type.name_id
	if enum_type.is_flag || g.enum_type_name_is_flag(type_name_id) {
		return none
	}
	fields := g.enum_fields_for_type(type_name_id) or { return none }
	if fields.len == 0 {
		return none
	}
	if !isnil(g.tc) {
		enum_name := if flat.source_type_query(type_name_id).has(.main_prefix) {
			flat.source_type_syntax(type_name_id).main_base()
		} else {
			type_name_id
		}
		if value := g.tc.comptime_enum_decl_first_value(enum_name) {
			if value == 0 {
				return none
			}
		}
		// Unknown C-derived defaults still require initialization with their member symbol.
		return g.enum_value_expr_for_type(type_name_id, fields[0])
	}
	mut first_value := i64(0)
	if value := g.enum_value_for_type(type_name_id, fields[0]) {
		first_value = i64(value)
	} else {
		return none
	}
	if first_value == 0 {
		// A value from C has a 0 placeholder.
		if g.enum_values_from_c.len == 0 {
			return none
		}
		expr := g.enum_value_expr_for_type(type_name_id, fields[0]) or { return none }
		if expr !in g.enum_values_from_c {
			return none
		}
		return expr
	}
	return g.enum_value_expr_for_type(type_name_id, fields[0])
}

// fixed_array_has_enum_default reports whether the default elements of `fixed` hold an enum
// whose default is not 0, so zeroed storage does not hold them.
fn (g &FlatGen) fixed_array_has_enum_default(fixed types.ArrayFixed) bool {
	mut visited := map[u32]bool{}
	return g.type_has_enum_default(fixed.elem_type, mut visited)
}

// type_has_enum_default reports whether the default value of `typ` holds an enum whose
// default is not 0: the enum itself, or a fixed array element or by-value struct field of it.
fn (g &FlatGen) type_has_enum_default(typ types.Type, mut visited map[u32]bool) bool {
	clean := default_init_unalias_type(typ)
	if clean is types.ArrayFixed {
		return g.type_has_enum_default(clean.elem_type, mut visited)
	}
	if clean is types.Struct {
		type_id := clean.source_type_id()
		if flat.source_type_query(clean.source_type_id()).has(.c_prefix) || visited[type_id] {
			return false
		}
		visited[type_id] = true
		fields := g.struct_fields_for_type(type_id) or { return false }
		for field in fields {
			if g.type_has_enum_default(field.typ, mut visited) {
				return true
			}
		}
		return false
	}
	if _ := g.enum_nonzero_default_expr(clean) {
		return true
	}
	return false
}

fn (g &FlatGen) enum_type_name_is_flag(type_name_id u32) bool {
	type_name := flat.source_type_name(type_name_id)
	if type_name_id in g.tc.flag_enums || g.tc.qualify_type_name(type_name_id) in g.tc.flag_enums {
		return true
	}
	if !flat.source_type_shape(type_name_id).has(.dotted) {
		for registry_candidate_id, _ in g.tc.flag_enums {
			candidate := flat.source_type_name(registry_candidate_id)
			if candidate.all_after_last('.') == type_name {
				return true
			}
		}
	}
	return false
}

fn (g &FlatGen) enum_fields_for_type(type_name_id u32) ?[]string {
	type_name := flat.source_type_name(type_name_id)
	if fields := g.tc.enum_fields[type_name_id] {
		return fields
	}
	if !flat.source_type_shape(type_name_id).has(.dotted) && g.tc.cur_module.len > 0 && g.tc.cur_module != 'main'
		&& g.tc.cur_module != 'builtin' {
		qname := '${g.tc.cur_module}.${type_name}'
		if qname_id := flat.source_type_existing_id(qname) {
			if fields := g.tc.enum_fields[qname_id] {
				return fields
			}
		}
	}
	if !flat.source_type_shape(type_name_id).has(.dotted) {
		mut found := []string{}
		mut ok := false
		for registry_ename_id, fields in g.tc.enum_fields {
			ename := flat.source_type_name(registry_ename_id)
			if ename.all_after_last('.') != type_name {
				continue
			}
			if ok {
				return none
			}
			found = fields.clone()
			ok = true
		}
		if ok {
			return found
		}
	}
	return none
}

fn (mut g FlatGen) gen_default_value_addr_for_type(typ types.Type) {
	ct := g.value_c_type(typ)
	g.write('&(${ct}[]){')
	g.gen_default_value_for_type(typ)
	g.write('}')
}

fn (g &FlatGen) struct_field_value_is_plainly_incompatible(value_id flat.NodeId, field_type &types.Type) bool {
	value_type := g.tc.resolve_type(value_id)
	if field_type is types.Primitive && value_type is types.Struct {
		return true
	}
	if field_type is types.Primitive && value_type is types.SumType {
		return true
	}
	return false
}

// field_needs_default_init reports whether an unset field of type `typ` must be
// explicitly default-initialized in a struct literal: either because the by-value
// struct has source defaults, or because its own omitted fields need runtime
// metadata defaults such as dynamic arrays/maps.
fn (mut g FlatGen) field_needs_default_init(typ types.Type) bool {
	clean_type := unalias_type(typ)
	if clean_type is types.Struct {
		return g.struct_needs_default_init(clean_type.source_type_id())
	}
	return false
}

// fixed_array_elem_needs_runtime_header reports whether the elements of a fixed
// array field are maps, dynamic arrays or channels, which are unusable when zero
// filled: they need their runtime headers.
fn fixed_array_elem_needs_runtime_header(elem_type &types.Type) bool {
	clean_type := unalias_type(elem_type)
	return clean_type is types.Map || clean_type is types.Array || clean_type is types.Channel
}

// fixed_array_elem_needs_default_init reports whether a struct literal must
// initialize the elements of a fixed array field explicitly: elements that need
// a runtime header, or structs with defaults of their own.
fn (mut g FlatGen) fixed_array_elem_needs_default_init(elem_type types.Type) bool {
	return fixed_array_elem_needs_runtime_header(elem_type)
		|| g.field_needs_default_init(elem_type)
}

// fixed_array_default_init_is_large reports whether the uniform element defaults
// of `fixed` should be assigned in a C loop rather than unrolled.
fn (g &FlatGen) fixed_array_default_init_is_large(fixed types.ArrayFixed) bool {
	length := g.tc.fixed_array_len_value(fixed) or { fixed.len }
	return length > fixed_array_default_loop_threshold
}

// write_fixed_array_element_defaults assigns the default element value to each
// element of `target`, using a C loop for large arrays to keep the generated
// compound literal and stack frame small.
fn (mut g FlatGen) write_fixed_array_element_defaults(target string, fixed types.ArrayFixed) {
	if g.fixed_array_default_init_is_large(fixed) {
		length := g.tc.fixed_array_len_value(fixed) or { fixed.len }
		idx := g.tmp_name()
		g.write(' for (int ${idx} = 0; ${idx} < ${length}; ++${idx}) { ${target}[${idx}] = ')
		g.gen_default_value_for_type(fixed.elem_type)
		g.write('; }')
		return
	}
	for idx in 0 .. fixed.len {
		g.write(' ${target}[${idx}] = ')
		g.gen_default_value_for_type(fixed.elem_type)
		g.write(';')
	}
}

// struct_needs_default_init reports whether building `type_name` as a struct
// literal would set any field that C's `{0}` would not: a field with an explicit
// default (`x int = 5`), an omitted dynamic array/map, or a by-value struct field
// whose own type needs those defaults.
fn (mut g FlatGen) struct_needs_default_init(type_name_id u32) bool {
	mut visited := map[u32]bool{}
	return g.struct_needs_default_init_inner(type_name_id, mut visited)
}

fn (mut g FlatGen) struct_needs_default_init_inner(struct_name_id u32, mut visited map[u32]bool) bool {
	type_name_id := g.resolved_struct_decl_name(struct_name_id)
	if type_name_id in visited {
		return false
	}
	visited[type_name_id] = true
	mut found := false
	if source := g.struct_default_decl_source(type_name_id) {
		info := source.info
		for i in 0 .. info.node.children_count {
			field := g.a.child_node(&info.node, i)
			if field.kind != .field_decl || field.children_count == 0 {
				continue
			}
			found = true
		}
	}
	fields := g.struct_fields_for_type(type_name_id) or { return found }
	for field in fields {
		clean_ftyp := unalias_type(field.typ)
		if clean_ftyp is types.Array || clean_ftyp is types.Channel || clean_ftyp is types.Map {
			found = true
			continue
		}
		if clean_ftyp is types.String || clean_ftyp is types.Enum {
			found = true
			continue
		}
		if clean_ftyp is types.Struct
			&& g.struct_needs_default_init_inner(clean_ftyp.source_type_id(), mut visited) {
			found = true
			continue
		}
		if fixed := array_fixed_type(clean_ftyp) {
			if fixed_array_elem_needs_runtime_header(fixed.elem_type)
				|| g.fixed_array_has_enum_default(fixed) {
				found = true
				continue
			}
			// `e [6]Ratio` with `den i64 = 1` needs each element's defaults, also when
			// the struct holding it is itself a field.
			clean_elem := unalias_type(fixed.elem_type)
			if clean_elem is types.Struct
				&& g.struct_needs_default_init_inner(clean_elem.source_type_id(), mut visited) {
				found = true
			}
		}
	}
	return found
}

// gen_params_struct_arg emits a struct literal for a `@[params]` argument passed as
// trailing `key: value` call args (e.g. `atof64(s, allow_extra_chars: true)`).
// `node` is the call node; field_init children are read from `field_start` onward.
fn (mut g FlatGen) gen_params_struct_arg(typ types.Type, node flat.Node, field_start int) {
	raw_typ := typ
	if typ is types.Struct {
		ct := g.tc.c_type(raw_typ)
		g.write('(${ct}){')
		mut set_fields := map[string]bool{}
		mut has_field := false
		for i in field_start .. node.children_count {
			field := g.a.child_node(&node, i)
			if field.kind != .field_init || field.children_count == 0 {
				continue
			}
			if has_field {
				g.write(', ')
			}
			g.write('.${g.cname(field.value)} = ')
			if ftyp := g.struct_field_type(typ.source_type_id(), field.value) {
				g.gen_struct_field_expr_for_field(g.a.child(field, 0), typ.source_type_id(), field.value, ftyp)
			} else {
				g.gen_expr(g.a.child(field, 0))
			}
			set_fields[field.value] = true
			has_field = true
		}
		type_name_id := typ.source_type_id()
		sname_id := g.registered_struct_name(type_name_id)
		has_field = g.gen_struct_default_fields(typ.source_type_id(), mut set_fields, has_field)
		if sname_id in g.tc.structs {
			for f in g.tc.structs[sname_id] {
				if f.name in set_fields {
					continue
				}
				has_field = g.gen_unset_struct_field_default(sname_id, f.name, f.typ, g.cname(f.name), has_field)
			}
		}
		g.write('}')
		return
	}
	g.gen_default_value_for_type(typ)
}

// is_scalar_zero_init_type reports whether is scalar zero init type applies in c.
fn (g &FlatGen) is_scalar_zero_init_type(type_name_id u32, c_type string) bool {
	if type_name_id in g.tc.structs || g.tc.qualify_type_name(type_name_id) in g.tc.structs {
		return false
	}
	if _ := g.find_struct_decl(type_name_id) {
		return false
	}
	return g.is_scalar_c_type(c_type)
}

// is_scalar_c_type reports whether is scalar c type applies in c.
fn (g &FlatGen) is_scalar_c_type(c_type string) bool {
	if c_type.ends_with('*') {
		return true
	}
	return c_type in ['bool', 'char', 'byte', 'u8', 'i8', 'u16', 'i16', 'u32', 'i32', 'u64', 'i64',
		'int', 'isize', 'uint', 'size_t', 'ptrdiff_t', 'float', 'double', 'voidptr',
		types.portable_int_c_type]
}

// is_aggregate_zero_init_type reports whether is aggregate zero init type applies in c.
fn (g &FlatGen) is_aggregate_zero_init_type(typ &types.Type, c_type string) bool {
	if g.is_scalar_c_type(c_type) {
		return false
	}
	return match typ {
		types.Alias {
			g.is_aggregate_zero_init_type(typ.base_type, c_type)
		}
		types.Array, types.ArrayFixed, types.Channel, types.Map, types.String, types.Struct, types.Interface,
		types.SumType, types.OptionType, types.ResultType, types.MultiReturn {
			true
		}
		else {
			false
		}
	}
}

// can_use_global_brace_zero_init reports whether can use global brace zero init applies in c.
fn (mut g FlatGen) can_use_global_brace_zero_init(typ types.Type, c_type string) bool {
	return g.is_aggregate_zero_init_type(typ, c_type) && !g.has_zero_sized_leading_init_slot(typ)
}

// has_zero_sized_leading_init_slot reports whether has zero sized leading init slot applies in c.
fn (mut g FlatGen) has_zero_sized_leading_init_slot(typ types.Type) bool {
	clean := unalias_type(typ)
	if clean !is types.Struct && clean !is types.ArrayFixed && clean !is types.MultiReturn {
		return false
	}
	mut visited := map[u32]bool{}
	return g.has_zero_sized_leading_init_slot_inner(typ, mut visited)
}

// has_zero_sized_leading_init_slot_inner reports has_zero_sized_leading_init_slot_inner logic in c.
fn (mut g FlatGen) has_zero_sized_leading_init_slot_inner(typ types.Type, mut visited map[u32]bool) bool {
	return match typ {
		types.Alias {
			g.has_zero_sized_leading_init_slot_inner(typ.base_type, mut visited)
		}
		types.MultiReturn {
			typ.types.len == 0 || g.has_zero_sized_leading_init_slot_inner(typ.types[0], mut visited)
		}
		types.ArrayFixed {
			if g.fixed_array_len_is_zero(typ) {
				true
			} else {
				g.has_zero_sized_leading_init_slot_inner(typ.elem_type, mut visited)
			}
		}
		types.Struct {
			if info := g.find_struct_decl(typ.source_type_id()) {
				if info.full_name in visited {
					false
				} else {
					visited[info.full_name] = true
					old_module := g.tc.cur_module
					g.tc.cur_module = info.module
					first := g.struct_field_at(info.full_name, 0) or {
						g.tc.cur_module = old_module
						return true
					}
					has := g.has_zero_sized_leading_init_slot_inner(first.typ, mut visited)
					g.tc.cur_module = old_module
					has
				}
			} else {
				if typ.source_type_id() in visited {
					false
				} else {
					visited[typ.source_type_id()] = true
					first := g.struct_field_at(typ.source_type_id(), 0) or { return true }
					g.has_zero_sized_leading_init_slot_inner(first.typ, mut visited)
				}
			}
		}
		else {
			false
		}
	}
}

// scalar_zero_init supports scalar zero init handling for FlatGen.
fn (g &FlatGen) scalar_zero_init(c_type string) string {
	if c_type in ['float', 'double'] {
		return '0.0'
	}
	return '0'
}

// StructDeclInfo stores struct decl info metadata used by c.
struct StructDeclInfo {
	node    flat.Node
	node_id int
	module  string
	file    string
	// Native ownership follows the original V declaration, while file keeps the
	// parsed header's import context for expressions such as field defaults.
	original_file string
	full_name     u32
	shared_fields []flat.NodeId
}

struct StructDefaultDeclSource {
	info       StructDeclInfo
	owner_name u32
	params     []string
	args       flat.TypeTextList
}

struct SoaFieldInfo {
	name           string
	soa_name       string
	c_type         u32
	is_fixed_array bool
}

struct SharedFieldInfo {
	inner   u32
	wrapper string
	module  string
}

struct SharedArrayInfo {
	inner   u32
	wrapper string
	module  string
	is_ptr  bool
}

struct SharedTypeInfo {
	inner  u32
	module string
}

fn shared_inner_type_text(raw_id u32) ?u32 {
	clean := flat.source_type_syntax(raw_id).trimmed()
	if !flat.source_type_shape(clean).has(.shared_type) { return none }
	return flat.source_type_syntax(flat.source_type_syntax(clean).raw_base()).trimmed()
}

fn shared_array_inner_type_text(raw_id u32) ?u32 {
	clean := flat.source_type_syntax(raw_id).pointer_base()
	if !flat.source_type_shape(clean).has(.array_type) { return none }
	return shared_inner_type_text(flat.source_type_syntax(clean).raw_base())
}

fn shared_array_raw_is_ptr(raw_id u32) bool {
	return flat.source_type_shape(flat.source_type_syntax(raw_id).trimmed()).has(.pointer)
}

fn (g &FlatGen) shared_alias_pointer_type_from_text(raw_id u32) ?types.Type {
	shape := flat.source_type_shape(raw_id)
	if g.shared_alias_index_ready && g.shared_alias_pointer_shorts.len == 0
		&& !shape.has(.padded) && !shape.has(.pointer) && !shape.has(.shared_type) {
		return none
	}
	clean_id := flat.source_type_syntax(raw_id).trimmed()
	clean_shape := flat.source_type_shape(clean_id)
	if clean_id == 0 || clean_shape.has(.option_type) || clean_shape.has(.result_type) {
		return none
	}
	if clean_shape.has(.pointer) {
		inner := g.shared_alias_pointer_type_from_text(flat.source_type_syntax(clean_id).raw_base()) or { return none }
		return types.Type(types.Pointer{ base_type: types.new_type_reference(types.Type(inner)) })
	}
	if inner := shared_inner_type_text(clean_id) {
		return types.Type(types.Pointer{ base_type: g.tc.parse_type(inner) })
	}
	if g.shared_alias_index_ready && g.shared_alias_pointer_shorts.len == 0 { return none }
	for candidate_id in [clean_id, g.tc.qualify_type_name(clean_id)] {
		if target_source_id := g.tc.type_aliases.type_id(candidate_id) {
			if inner := shared_inner_type_text(target_source_id) {
				return types.Type(types.Pointer{ base_type: g.tc.parse_type(inner) })
			}
		}
	}
	if !clean_shape.has(.dotted) {
		if found := g.shared_alias_pointer_shorts[clean_id] {
			if found == 0 { return none }
			return types.Type(types.Pointer{ base_type: g.tc.parse_type(found) })
		}
	}
	return none
}

fn (mut g FlatGen) precompute_shared_alias_pointer_shorts() {
	g.shared_alias_index_ready = true
	for registry_name_id, target_id in g.tc.type_aliases.ids {
		inner := shared_inner_type_text(target_id) or { continue }
		short := if flat.source_type_shape(registry_name_id).has(.dotted) {
			flat.source_type_syntax(registry_name_id).unqualified()
		} else {
			registry_name_id
		}
		if existing := g.shared_alias_pointer_shorts[short] {
			if existing != inner {
				g.shared_alias_pointer_shorts[short] = 0
			}
		} else {
			g.shared_alias_pointer_shorts[short] = inner
		}
	}
}

fn (g &FlatGen) shared_alias_pointer_type(typ types.Type) ?types.Type {
	if typ is types.Alias {
		return g.shared_alias_pointer_type_from_text(typ.source_type_id())
	}
	return none
}

fn decl_assign_is_shared_marker(value string) bool {
	return value == 'shared' || value.starts_with('shared:')
}

struct GenericAppInfo {
	base u32
	args flat.TypeTextList
	ok   bool
}

@[heap]
struct GenericAppCache {
mut:
	entries map[u32]GenericAppInfo
	base    &GenericAppCache = unsafe { nil }
}

fn (g &FlatGen) shared_generic_app_parts(typ_id u32) (u32, []u32, bool) {
	if g.skip_generics { return 0, []u32{}, false }
	shape := flat.source_type_shape(typ_id)
	if !shape.has(.bracketed) || shape.has(.leading_bracket)
		|| shape.has(.function_compact) || shape.has(.function_spaced) {
		return 0, []u32{}, false
	}
	if !isnil(g.generic_app_cache) {
		if cached := g.generic_app_cache.entries[typ_id] {
			return cached.base, cached.args.ids.clone(), cached.ok
		}
		if !isnil(g.generic_app_cache.base) {
			if cached := g.generic_app_cache.base.entries[typ_id] {
				return cached.base, cached.args.ids.clone(), cached.ok
			}
		}
	}
	syntax := flat.source_type_syntax(typ_id)
	base_id := syntax.cgen_raw_app_base()
	args_ids := syntax.cgen_raw_app_args().clone()
	ok := syntax.cgen_raw_app_valid()
	if !isnil(g.generic_app_cache) {
		mut cache := g.generic_app_cache
		cache.entries[typ_id] = GenericAppInfo{
			base: base_id
			args: flat.TypeTextList{ ids: args_ids.clone() }
			ok:   ok
		}
	}
	return base_id, args_ids, ok
}

fn parse_shared_generic_app_parts_id(typ_id u32) (u32, []u32, bool) {
	shape := flat.source_type_shape(typ_id)
	if !shape.has(.bracketed) || shape.has(.leading_bracket)
		|| shape.has(.function_compact) || shape.has(.function_spaced) {
		return 0, []u32{}, false
	}
	syntax := flat.source_type_syntax(typ_id)
	return syntax.cgen_raw_app_base(), syntax.cgen_raw_app_args(), syntax.cgen_raw_app_valid()
}

fn parse_shared_generic_app_parts(typ string) (string, []string, bool) {
	// The parts need the bracketed shape, which requires a `[`; skip interning
	// every plain spelling only to learn that.
	if !typ.contains_u8(`[`) {
		return '', []string{}, false
	}
	base, args, ok := parse_shared_generic_app_parts_id(flat.source_type_id(typ))
	return flat.source_type_name(base), flat.TypeTextList{ ids: args }.names(), ok
}

fn shared_generic_matching_bracket(s string, start int) int {
	mut depth := 0
	for i in start .. s.len {
		if s[i] == `[` {
			depth++
		} else if s[i] == `]` {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return s.len
}

fn shared_split_generic_args(s string) []string {
	return flat.TypeTextList{ ids: flat.source_type_syntax(flat.source_type_id(s)).cgen_parts() }.names()
}

// substitute_shared_generic_type_text retains the source ID of exact generic arguments.
fn substitute_shared_generic_type_text(typ_id u32, params []string, args []u32) u32 {
	if args.len == 0 { return typ_id }
	return substitute_shared_generic_type_id(typ_id, flat.TypeTextList.from_names(params).ids, args)
}

fn substitute_shared_generic_type_id(typ_id u32, params []u32, args []u32) u32 {
	clean := flat.source_type_syntax(typ_id).trimmed()
	if clean == 0 { return typ_id }
	for i, param in params {
		if clean == param { return if i < args.len { args[i] } else { clean } }
	}
	shape := flat.source_type_shape(clean)
	syntax := flat.source_type_syntax(clean)
	if kind := shared_type_wrapper_composition(shape) {
		return flat.source_type_composition_one(kind, substitute_shared_generic_type_id(syntax.raw_base(), params, args))
	}
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		if !syntax.function_closed() { return clean }
		mut parts := []u32{cap: syntax.cgen_function_params().len + 1}
		for part in syntax.cgen_function_params() {
			if part == 0 { continue }
			parts << substitute_shared_generic_fn_param_id(part, params, args)
		}
		if syntax.function_result() != 0 {
			parts << substitute_shared_generic_type_id(syntax.function_result(), params, args)
		}
		kind := if syntax.function_result() != 0 {
			if shape.has(.function_spaced) {
				flat.SourceTypeComposition.function_type_spaced
			} else {
				flat.SourceTypeComposition.function_type
			}
		} else {
			if shape.has(.function_spaced) {
				flat.SourceTypeComposition.void_function_type_spaced
			} else {
				flat.SourceTypeComposition.void_function_type
			}
		}
		return flat.source_type_composition(kind, parts)
	}
	if shape.has(.map_type) && syntax.bracket_closed() {
		return flat.source_type_composition_two(.map,
			substitute_shared_generic_type_id(syntax.bracket_raw_inner(), params, args),
			substitute_shared_generic_type_id(syntax.raw_base(), params, args))
	}
	if shape.has(.leading_bracket) && syntax.bracket_closed() {
		return flat.source_type_composition_two(.fixed_array, syntax.bracket_raw_inner(),
			substitute_shared_generic_type_id(syntax.raw_base(), params, args))
	}
	if syntax.tuple_like() && syntax.tuple_contains_comma() {
		mut parts := []u32{cap: syntax.tuple_components().len}
		for part in syntax.tuple_components() {
			parts << substitute_shared_generic_type_id(part, params, args)
		}
		return flat.source_type_composition(.multi_return, parts)
	}
	if syntax.cgen_app_valid() {
		mut parts := []u32{cap: syntax.cgen_app_args().len + 1}
		parts << syntax.cgen_app_base()
		for arg in syntax.cgen_app_args() {
			parts << substitute_shared_generic_type_id(arg, params, args)
		}
		return flat.source_type_composition(.generic, parts)
	}
	return clean
}

fn substitute_shared_generic_fn_param_id(param_id u32, params []u32, args []u32) u32 {
	clean := flat.source_type_syntax(param_id).trimmed()
	shape := flat.source_type_shape(clean)
	syntax := flat.source_type_syntax(clean)
	if shape.has(.mutable_type) {
		return flat.source_type_composition_one(.mutable_parameter,
			substitute_shared_generic_fn_param_id(syntax.raw_base(), params, args))
	}
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		return substitute_shared_generic_type_id(clean, params, args)
	}
	if syntax.top_space_valid() && syntax.top_space_tail() != 0 {
		return flat.source_type_composition_two(.named_parameter, syntax.top_space_head(),
			substitute_shared_generic_type_id(syntax.top_space_tail(), params, args))
	}
	return substitute_shared_generic_type_id(clean, params, args)
}

fn shared_type_text_uses_generic_params(typ_id u32, params []string) bool {
	if params.len == 0 { return false }
	return shared_type_id_uses_generic_params(typ_id, flat.TypeTextList.from_names(params).ids)
}

fn shared_type_id_uses_generic_params(typ_id u32, params []u32) bool {
	clean := flat.source_type_syntax(typ_id).trimmed()
	if clean == 0 { return false }
	for param in params { if clean == param { return true } }
	shape := flat.source_type_shape(clean)
	syntax := flat.source_type_syntax(clean)
	if _ := shared_type_wrapper_composition(shape) {
		return shared_type_id_uses_generic_params(syntax.raw_base(), params)
	}
	if shape.has(.map_type) && syntax.bracket_closed() {
		return shared_type_id_uses_generic_params(syntax.bracket_raw_inner(), params)
			|| shared_type_id_uses_generic_params(syntax.raw_base(), params)
	}
	if shape.has(.leading_bracket) && syntax.bracket_closed() {
		return shared_type_id_uses_generic_params(syntax.raw_base(), params)
	}
	if syntax.tuple_like() {
		for part in syntax.tuple_components() {
			if shared_type_id_uses_generic_params(part, params) { return true }
		}
		return false
	}
	if (shape.has(.function_compact) || shape.has(.function_spaced)) && syntax.function_closed() {
		for part in syntax.cgen_function_params() {
			if shared_type_id_uses_generic_params(shared_fn_param_type_id(part), params) {
				return true
			}
		}
		return shared_type_id_uses_generic_params(syntax.function_result(), params)
	}
	if syntax.cgen_app_valid() {
		if shared_type_id_uses_generic_params(syntax.cgen_app_base(), params) { return true }
		for arg in syntax.cgen_app_args() {
			if shared_type_id_uses_generic_params(arg, params) { return true }
		}
	}
	return false
}

fn shared_fn_param_type_id(param_id u32) u32 {
	clean := flat.source_type_syntax(param_id).trimmed()
	shape := flat.source_type_shape(clean)
	syntax := flat.source_type_syntax(clean)
	if shape.has(.mutable_type) { return shared_fn_param_type_id(syntax.raw_base()) }
	if shape.has(.function_compact) || shape.has(.function_spaced) { return clean }
	if syntax.top_space_valid() && syntax.top_space_tail() != 0 { return syntax.top_space_tail() }
	return clean
}

fn shared_fn_param_type_text(param string) string {
	return flat.source_type_name(shared_fn_param_type_id(flat.source_type_id(param)))
}

fn (g &FlatGen) shared_qualify_type_text(typ_id u32, module_name string) u32 {
	clean := flat.source_type_syntax(typ_id).trimmed()
	if clean == 0 { return typ_id }
	shape := flat.source_type_shape(clean)
	syntax := flat.source_type_syntax(clean)
	// Qualification historically strips only these wrappers, leaving channels,
	// threads, atomics and function types to declaration lookup.
	if !shape.has(.atomic_type) && !shape.has(.channel_type) && !shape.has(.thread_type) {
		if kind := shared_type_wrapper_composition(shape) {
			return flat.source_type_composition_one(kind, g.shared_qualify_type_text(syntax.raw_base(), module_name))
		}
	}
	if shape.has(.map_type) && syntax.bracket_closed() {
		return flat.source_type_composition_two(.map,
			g.shared_qualify_type_text(syntax.bracket_raw_inner(), module_name),
			g.shared_qualify_type_text(syntax.raw_base(), module_name))
	}
	if shape.has(.leading_bracket) && syntax.bracket_closed() {
		return flat.source_type_composition_two(.fixed_array, syntax.bracket_raw_inner(),
			g.shared_qualify_type_text(syntax.raw_base(), module_name))
	}
	if syntax.cgen_app_valid() {
		mut parts := []u32{cap: syntax.cgen_app_args().len + 1}
		parts << g.shared_qualify_leaf_type_text(syntax.cgen_app_base(), module_name)
		for arg in syntax.cgen_app_args() { parts << g.shared_qualify_type_text(arg, module_name) }
		return flat.source_type_composition(.generic, parts)
	}
	return g.shared_qualify_leaf_type_text(clean, module_name)
}

fn (g &FlatGen) shared_qualify_leaf_type_text(name_id u32, module_name string) u32 {
	if module_name.len == 0 || module_name == 'main' || module_name == 'builtin' { return name_id }
	mut clean_id := name_id
	if flat.source_type_shape(name_id).has(.dotted) {
		if name_id in g.tc.structs || g.tc.type_aliases.contains(name_id) || name_id in g.tc.interface_names
			|| g.tc.sum_types.contains(name_id) || name_id in g.tc.enum_names || name_id in g.tc.flag_enums {
			return name_id
		}
		clean_id = flat.source_type_qualified_suffix(name_id, flat.source_type_id(module_name)) or { return name_id }
	}
	clean := flat.source_type_name(clean_id)
	mut imported := u32(0)
	for candidate_id in g.tc.file_selective_import_ids(g.tc.cur_file, clean_id) or { []u32{} } {
		if candidate_id !in g.tc.structs && !g.tc.type_aliases.contains(candidate_id) && candidate_id !in g.tc.interface_names
			&& !g.tc.sum_types.contains(candidate_id) && candidate_id !in g.tc.enum_names && candidate_id !in g.tc.flag_enums {
			continue
		}
		if imported != 0 && imported != candidate_id { return name_id }
		imported = candidate_id
	}
	if imported != 0 { return imported }
	if candidate_id := flat.source_type_existing_id('${module_name}.${clean}') {
		if candidate_id in g.tc.structs || g.tc.type_aliases.contains(candidate_id) || candidate_id in g.tc.interface_names
			|| g.tc.sum_types.contains(candidate_id) || candidate_id in g.tc.enum_names || candidate_id in g.tc.flag_enums {
			return candidate_id
		}
	}
	return name_id
}

fn shared_generic_base_matches_decl(base_id u32, info StructDeclInfo) bool {
	if base_id == info.full_name {
		return true
	}
	return !flat.source_type_shape(info.full_name).has(.dotted) && base_id == info.node.source_value_id()
}

fn (mut g FlatGen) collect_shared_type_names() {
	g.shared_type_names = map[string]SharedTypeInfo{}
	g.needs_shared_runtime = false
	old_module := g.tc.cur_module
	for _, info in g.struct_decl_infos {
		g.tc.cur_module = info.module
		if info.node.generic_params().len > 0 || struct_decl_is_generic(info.node) {
			g.collect_generic_shared_type_names(info)
			continue
		}
		g.collect_shared_type_names_from_info(info, []u32{})
	}
	g.collect_local_shared_type_names()
	g.tc.cur_module = old_module
}

@[direct_array_access]
fn (mut g FlatGen) collect_local_shared_type_names() {
	mut cur_module := 'main'
	if g.shared_scan_bits_ready {
		// The info scan marked the few metadata nodes the loop below acts on;
		// visit those in node order instead of every call, param and init.
		for word_idx, word in g.shared_scan_bits {
			mut bits := word
			for bits != 0 {
				bit := int(cgen_trailing_zeros_u64(bits))
				bits &= bits - 1
				cur_module = g.collect_local_shared_type_names_at(word_idx * 64 + bit,
					cur_module)
			}
		}
		return
	}
	metadata_nodes := g.type_metadata_nodes()
	for metadata_pos in 0 .. metadata_nodes.len {
		// `metadata_pos` is in range; read the id without a bounds check.
		i := unsafe { metadata_nodes[metadata_pos] }
		// Most metadata nodes are calls, struct inits and params; skip them before
		// copying the node.
		kind := g.a.node(flat.NodeId(i)).kind
		if kind != .module_decl && kind != .global_decl && kind != .fn_decl
			&& kind != .decl_assign {
			continue
		}
		cur_module = g.collect_local_shared_type_names_at(i, cur_module)
	}
}

@[inline]
fn cgen_trailing_zeros_u64(x u64) int {
	mut n := 0
	mut v := x
	for v & 1 == 0 {
		v >>= 1
		n++
	}
	return n
}

// shared_scan_node_relevant reports whether collect_local_shared_type_names_at
// can do anything for a type metadata node: track a module, or register the
// wrapper of a `shared` global, parameter or declaration. It only reads type
// texts, so the parallel info scan can classify nodes with it.
fn shared_scan_node_relevant(a &flat.FlatAst, node &flat.Node) bool {
	match node.kind {
		.module_decl, .global_decl {
			return true
		}
		.fn_decl {
			for i in 0 .. node.children_count {
				param := a.child_node(node, i)
				if param.kind != .param {
					continue
				}
				if _ := shared_inner_type_text(param.typ) {
					return true
				}
				if _ := shared_array_inner_type_text(param.typ) {
					return true
				}
			}
			return false
		}
		.decl_assign {
			if decl_assign_is_shared_marker(node.value) {
				return true
			}
			for j := 0; j + 1 < node.children_count; j += 2 {
				rhs := a.child_node(node, j + 1)
				if _ := shared_array_inner_type_text(rhs.typ) {
					return true
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

// collect_local_shared_type_names_at handles one type metadata node of
// collect_local_shared_type_names and returns the module that follows it.
fn (mut g FlatGen) collect_local_shared_type_names_at(i int, module_before string) string {
	cur_module := module_before
	node := g.a.nodes[i]
	if node.kind == .module_decl {
		return if node.value.len == 0 { 'main' } else { node.value }
	}
	if node.kind == .global_decl {
		g.tc.cur_module = cur_module
		for j in 0 .. node.children_count {
			field := g.a.child_node(&node, j)
			inner := shared_inner_type_text(field.typ) or { continue }
			g.register_shared_type_name(g.shared_qualify_type_text(inner, cur_module), cur_module)
		}
		return cur_module
	}
	if node.kind != .decl_assign || !decl_assign_is_shared_marker(node.value) {
		if node.kind == .fn_decl {
			module_name := g.a.specialized_fn_modules[i] or { cur_module }
			g.collect_fn_shared_param_type_names(node, module_name)
		} else if node.kind == .decl_assign {
			// `mut items := []shared T{}` stores `shared T` wrappers, although the
			// declaration itself is not `shared`.
			g.tc.cur_module = cur_module
			for j := 0; j + 1 < node.children_count; j += 2 {
				rhs := g.a.child_node(&node, j + 1)
				inner := shared_array_inner_type_text(rhs.typ) or { continue }
				g.register_shared_type_name_in_file(inner, cur_module, node.pos.id)
			}
		}
		return cur_module
	}
	g.tc.cur_module = cur_module
	for j := 0; j + 1 < node.children_count; j += 2 {
		rhs_id := g.a.child(&node, j + 1)
		rhs := g.a.nodes[int(rhs_id)]
		if inner := shared_array_inner_type_text(rhs.typ) {
			g.register_shared_type_name(g.shared_qualify_type_text(inner, cur_module), cur_module)
			continue
		}
		inner_type := shared_local_value_type(g.tc.resolve_type(rhs_id))
		if inner_type is types.Unknown || inner_type is types.Void {
			continue
		}
		inner := g.shared_qualify_type_text(inner_type.source_type_id(), cur_module)
		g.register_shared_type_name(inner, cur_module)
	}
	return cur_module
}

fn shared_local_value_type(typ types.Type) types.Type {
	if typ is types.Pointer {
		return *typ.base_type
	}
	return typ
}

fn (mut g FlatGen) collect_fn_shared_param_type_names(node flat.Node, module_name string) {
	g.tc.cur_module = module_name
	for i in 0 .. node.children_count {
		param := g.a.child_node(&node, i)
		if param.kind != .param {
			continue
		}
		if inner := shared_inner_type_text(param.typ) {
			if shared_type_text_uses_generic_params(inner, node.generic_params()) {
				continue
			}
			g.register_shared_type_name_in_file(inner, module_name, node.pos.id)
			continue
		}
		// The elements of a `[]shared T` parameter are `shared T` wrappers too.
		inner := shared_array_inner_type_text(param.typ) or { continue }
		if shared_type_text_uses_generic_params(inner, node.generic_params()) {
			continue
		}
		g.register_shared_type_name_in_file(inner, module_name, node.pos.id)
	}
}

// register_shared_type_name_in_file registers the wrapper of a `shared T` value. The type is
// resolved in its source file (`file_id`, so `renamed.T` after `import m as renamed` is `m.T`)
// and then named outside it, as the code that uses the wrapper names it.
fn (mut g FlatGen) register_shared_type_name_in_file(inner u32, module_name string, file_id int) {
	qualified := g.shared_canonical_inner(inner, module_name, file_id)
	old_file := g.tc.cur_file
	g.tc.cur_file = ''
	g.register_shared_type_name(qualified, module_name)
	g.tc.cur_file = old_file
}

// shared_canonical_inner qualifies the type spelled in a `shared` declaration of the source
// file `file_id` and returns the name that the checker declared it under.
fn (mut g FlatGen) shared_canonical_inner(inner u32, module_name string, file_id int) u32 {
	old_file := g.tc.cur_file
	if source_file := g.a.source_files[file_id] {
		g.tc.cur_file = source_file.name
	}
	mut qualified := g.shared_qualify_type_text(inner, module_name)
	typ := g.tc.parse_type(qualified)
	if typ !is types.Unknown && typ !is types.Void {
		qualified = typ.source_type_id()
	}
	g.tc.cur_file = old_file
	return qualified
}

fn (mut g FlatGen) register_shared_type_name(inner u32, module_name string) {
	if inner == 0 || inner in [flat.source_type_unknown, flat.source_type_void] {
		return
	}
	wrapper := g.shared_wrapper_c_name(inner)
	g.shared_type_names[wrapper] = SharedTypeInfo{
		inner:  inner
		module: module_name
	}
	g.needs_shared_runtime = true
}

fn (mut g FlatGen) collect_generic_shared_type_names(info StructDeclInfo) {
	// Registration below depends only on field type texts, not on the generic
	// arguments: a declaration without shared fields registers nothing for any
	// application, so skip the scan over every checked struct.
	if !struct_decl_has_shared_fields(g.a, info.node) {
		return
	}
	for registry_type_name_id, _ in g.tc.structs {
		base_source_id, args_source_ids, ok := g.shared_generic_app_parts(registry_type_name_id)

		if !ok || !shared_generic_base_matches_decl(base_source_id, info) {
			continue
		}
		g.collect_shared_type_names_from_info(info, args_source_ids.clone())
	}
}

fn struct_decl_has_shared_fields(a &flat.FlatAst, node flat.Node) bool {
	for i in 0 .. node.children_count {
		field := a.child_node(&node, i)
		if field.kind != .field_decl {
			continue
		}
		if _ := shared_array_inner_type_text(field.typ) {
			return true
		}
		if _ := shared_inner_type_text(field.typ) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) collect_shared_type_names_from_info(info StructDeclInfo, args_ids []u32) {
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind != .field_decl {
			continue
		}
		if array_inner := shared_array_inner_type_text(field.typ) {
			concrete_inner := substitute_shared_generic_type_text(array_inner, info.node.generic_params(), args_ids)
			g.register_shared_type_name_in_file(concrete_inner, info.module, info.node.pos.id)
			continue
		}
		inner := shared_inner_type_text(field.typ) or { continue }
		concrete_inner :=
			substitute_shared_generic_type_text(inner, info.node.generic_params(), args_ids)
		g.register_shared_type_name_in_file(concrete_inner, info.module, info.node.pos.id)
	}
}

fn (g &FlatGen) sorted_shared_wrapper_names() []string {
	mut names := []string{}
	for name in g.shared_type_names.keys() {
		names << name
	}
	names.sort()
	return names
}

// shared_inner_type parses the type that a `shared` wrapper holds. A spelling through an
// import alias (`renamed.T` for `import m as renamed`) parsed in another file becomes a
// placeholder struct named `m.T`; parse `m.T` outside any file instead, so every use names
// the same wrapper.
fn (mut g FlatGen) shared_inner_type(inner u32) types.Type {
	typ := g.tc.parse_type(inner)
	if typ is types.Struct && typ.source_type_id() !in g.tc.structs {
		old_file := g.tc.cur_file
		g.tc.cur_file = ''
		resolved := g.tc.parse_type(typ.source_type_id())
		g.tc.cur_file = old_file
		if resolved !is types.Unknown && resolved !is types.Void {
			return *resolved
		}
	}
	return *typ
}

fn (mut g FlatGen) shared_value_type_name(inner u32) string {
	mut typ := g.shared_inner_type(inner)
	// An alias of an array or map has the same storage as its target, and both spellings
	// reach this function (`[]shared Names` elements, or `[]shared []string` after
	// alias normalization), so they must name the same wrapper.
	unaliased := cgen_unalias_type(typ)
	if unaliased is types.Array || unaliased is types.Map {
		typ = unaliased
	}
	if typ is types.Array {
		return 'Array_${naming.type_name_part(g.tc.c_type(typ.elem_type))}'
	}
	if typ is types.Map {
		key := naming.type_name_part(g.tc.c_type(typ.key_type))
		val := naming.type_name_part(g.tc.c_type(typ.value_type))
		return 'Map_${key}_${val}'
	}
	if typ is types.OptionType || typ is types.ResultType {
		return naming.type_name_part(g.optional_type_name(typ))
	}
	if enum_ct := g.backed_enum_storage_c_type(typ) {
		return naming.type_name_part(enum_ct)
	}
	mut ct := g.tc.c_type(typ)
	if ct.starts_with('fn_ptr:') {
		ct = g.resolve_fn_ptr_type(ct)
	}
	if ct == 'void' {
		ct = 'int'
	}
	return naming.type_name_part(ct)
}

// backed_enum_storage_c_type returns the C storage type of a value that is an enum with a
// backing type (`enum E as u8`), or a fixed array of them. `TypeChecker.c_type` spells
// every enum `int`, while cgen stores a backed enum, and the elements of a fixed array of
// it, in the backing type, so code that names the type of such a value (a `shared`
// wrapper, a pointer cast that reads it back) must take it from cgen too.
fn (mut g FlatGen) backed_enum_storage_c_type(typ types.Type) ?string {
	if !g.type_is_backed_enum_storage(typ) {
		return none
	}
	return g.value_c_type(typ)
}

fn (g &FlatGen) type_is_backed_enum_storage(typ types.Type) bool {
	clean := cgen_unalias_type(typ)
	if clean is types.ArrayFixed {
		return g.type_is_backed_enum_storage(clean.elem_type)
	}
	if clean is types.Enum {
		if _ := g.enum_backing_info(clean.source_type_id()) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) shared_value_c_type(inner u32) string {
	typ := g.shared_inner_type(inner)
	if enum_ct := g.backed_enum_storage_c_type(typ) {
		return enum_ct
	}
	mut ct := if typ is types.OptionType || typ is types.ResultType {
		g.optional_type_name(typ)
	} else {
		g.tc.c_type(typ)
	}
	if ct.starts_with('fn_ptr:') {
		ct = g.resolve_fn_ptr_type(ct)
	}
	if ct == 'void' {
		ct = 'int'
	}
	return ct
}

fn (mut g FlatGen) shared_wrapper_c_name(inner u32) string {
	name := g.shared_value_type_name(inner)
	// A `main` struct that reached here through a container (`Array_`, `Map_`, ...)
	// has lost its module in the wrapper name, so it is restored here. A plain
	// struct name already carries it and must not get a second `main__`.
	if !name.starts_with('main__') {
		if info := g.find_struct_decl(inner) {
			if info.module == 'main' {
				return '__shared__main__${name}'
			}
		}
		typ := g.tc.parse_type(inner)
		if typ is types.Struct {
			struct_type := typ as types.Struct
			if info := g.find_struct_decl(struct_type.source_type_id()) {
				if info.module == 'main' {
					return '__shared__main__${name}'
				}
			}
		}
	}
	return '__shared__${name}'
}

fn (mut g FlatGen) shared_array_info_from_raw(raw_id u32, module_name string, is_ptr bool) ?SharedArrayInfo {
	inner := shared_array_inner_type_text(raw_id) or { return none }
	qualified := g.shared_qualify_type_text(inner, module_name)
	return SharedArrayInfo{
		inner:   qualified
		wrapper: g.shared_wrapper_c_name(qualified)
		module:  module_name
		is_ptr:  is_ptr
	}
}

fn (mut g FlatGen) shared_array_field_raw_type(type_name_id u32, field_name string) ?(u32, string) {
	info := g.find_struct_decl(type_name_id) or { return none }
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind == .field_decl && field.value == field_name {
			return field.typ, info.module
		}
	}
	return none
}

fn (mut g FlatGen) shared_array_info_for_expr(id flat.NodeId) ?SharedArrayInfo {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.shared_array_info_for_expr(g.a.child(&node, 0))
	}
	if node.kind == .prefix && node.op in [.amp, .mul] && node.children_count > 0 {
		info := g.shared_array_info_for_expr(g.a.child(&node, 0))?
		if node.op == .amp {
			return info
		}
		return SharedArrayInfo{
			inner:   info.inner
			wrapper: info.wrapper
			module:  info.module
			is_ptr:  false
		}
	}
	if node.kind == .ident {
		raw := g.local_storage_raw_type(node.value) or { node.typ }
		if info := g.shared_array_info_from_raw(raw, g.tc.cur_module, shared_array_raw_is_ptr(raw)) {
			return info
		}
	}
	if node.kind == .selector && node.children_count > 0 {
		base_id := g.a.child(&node, 0)
		base_type0 := g.usable_expr_type(base_id)
		mut base_type := types.unwrap_pointer(base_type0)
		if base_type is types.Alias {
			base_type = types.unwrap_pointer(base_type.base_type)
		}
		if base_type is types.Struct {
			struct_type := base_type as types.Struct
			raw_source_id_3, module_name := g.shared_array_field_raw_type(struct_type.source_type_id(), node.value) or {
				return none
			}
			raw := raw_source_id_3
			return g.shared_array_info_from_raw(raw, module_name, shared_array_raw_is_ptr(raw))
		}
	}
	return none
}

fn (mut g FlatGen) gen_shared_array_index_storage_expr(base_id flat.NodeId, index_id flat.NodeId) bool {
	info := g.shared_array_info_for_expr(base_id) or { return false }
	g.write('(*(${info.wrapper}**)array_get(')
	if info.is_ptr {
		g.write('*')
	}
	g.gen_expr(base_id)
	g.write(', ')
	g.gen_expr(index_id)
	g.write('))')
	return true
}

fn (mut g FlatGen) gen_shared_array_index_value_expr(base_id flat.NodeId, index_id flat.NodeId) bool {
	if int(base_id) >= 0 && int(base_id) < g.a.nodes.len {
		base := g.a.nodes[int(base_id)]
		if base.kind == .ident && g.local_storage_is_shared(base.value) {
			mut typ := types.unwrap_pointer(g.usable_expr_type(base_id))
			if typ is types.Alias {
				typ = types.unwrap_pointer(typ.base_type)
			}
			if typ is types.Array {
				g.write('(*(${g.value_c_type(typ.elem_type)}*)array_get(')
				g.gen_expr(base_id)
				g.write(', ')
				g.gen_expr(index_id)
				g.write('))')
				return true
			}
		}
	}
	if !g.gen_shared_array_index_storage_expr(base_id, index_id) {
		return false
	}
	g.write('->val')
	return true
}

fn (mut g FlatGen) shared_interface_storage_expr(id flat.NodeId) ?string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.shared_interface_storage_expr(g.a.child(&node, 0))
	}
	if node.kind == .prefix && node.value == 'shared' && node.children_count > 0 {
		return g.shared_interface_storage_expr(g.a.child(&node, 0))
	}
	mut is_shared_interface := false
	if node.kind == .ident && g.local_storage_is_shared(node.value) {
		typ := types.unwrap_pointer(g.usable_expr_type(id))
		is_shared_interface = typ is types.Interface
	} else if node.kind == .selector && node.children_count > 0 {
		base_id := g.a.child(&node, 0)
		base_type0 := g.usable_expr_type(base_id)
		mut base_type := types.unwrap_pointer(base_type0)
		if base_type is types.Alias {
			base_type = types.unwrap_pointer(base_type.base_type)
		}
		if base_type is types.Struct {
			struct_type := base_type as types.Struct
			if info := g.shared_field_info(struct_type.source_type_id(), node.value) {
				is_shared_interface = g.is_interface_type_name(info.inner)
			}
		}
	}
	if !is_shared_interface {
		return none
	}
	return g.shared_arg_storage_c_expr(id)
}

fn (mut g FlatGen) generic_shared_field_info(type_name_id u32, field_name string) ?SharedFieldInfo {
	base_source_id, args_source_ids, ok := g.shared_generic_app_parts(type_name_id)
	base_source_id_3 := base_source_id

	if !ok {
		return none
	}
	info := g.find_struct_decl(base_source_id_3) or { return none }
	old_module := g.tc.cur_module
	g.tc.cur_module = info.module
	defer {
		g.tc.cur_module = old_module
	}
	for field_id in info.shared_fields {
		field := g.a.node(field_id)
		if field.value != field_name {
			continue
		}
		inner := shared_inner_type_text(field.typ) or { return none }
		concrete_inner :=
			substitute_shared_generic_type_text(inner, info.node.generic_params(), args_source_ids)
		qualified_inner := g.shared_qualify_type_text(concrete_inner, info.module)
		return SharedFieldInfo{
			inner:   qualified_inner
			wrapper: g.shared_wrapper_c_name(qualified_inner)
			module:  info.module
		}
	}
	return none
}

// index_shared_field_names collects the names of all `shared` struct fields:
// those of the registered declarations, which shared_field_info looks fields up
// in, and those of the checker's index, which struct_field_is_shared reads.
// Both are complete once collect_gen_info registered the declarations.
fn (mut g FlatGen) index_shared_field_names() {
	g.shared_field_names = map[string]bool{}
	// A later declaration of a full name replaces its entry, while the short
	// name keeps the first one: read both tables.
	for _, info in g.struct_decl_infos {
		for field_id in info.shared_fields {
			g.shared_field_names[g.a.node(field_id).value] = true
		}
	}
	for _, info in g.struct_decl_short_infos {
		for field_id in info.shared_fields {
			g.shared_field_names[g.a.node(field_id).value] = true
		}
	}
	for _, fields in g.tc.struct_shared_fields {
		for field_name, _ in fields {
			g.shared_field_names[field_name] = true
		}
	}
	g.shared_field_names_ready = true
}

// shared_storage_known_absent reports that this body already found no shared
// storage for the field of the struct. Like the struct declaration lookups
// that decide it, the answer depends only on the names, the module and the
// file, so the body memo keeps it per module and file.
@[direct_array_access]
fn (g &FlatGen) shared_storage_known_absent(type_id u32, field string) bool {
	memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.shared_absent.len == 0 {
		return false
	}
	entry := unsafe { &memo.shared_absent[shared_absent_slot(type_id, field)] }
	return entry.generation == memo.name_generation && entry.type_id == type_id
		&& entry.field == field
}

@[direct_array_access]
fn (g &FlatGen) note_shared_storage_absent(type_id u32, field string) {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.shared_absent.len == 0 {
		return
	}
	memo.shared_absent[shared_absent_slot(type_id, field)] = BodySharedAbsentQuery{
		type_id:    type_id
		generation: memo.name_generation
		field:      field
	}
}

@[inline]
fn shared_absent_slot(type_id u32, field string) int {
	mut h := u64(type_id) * u64(0x9e3779b1) + u64(field.len)
	if field.len > 0 {
		h += u64(field[0]) * 31 + u64(field[field.len - 1]) * 131
	}
	return int((h >> 7) & u64(body_shared_absent_slots - 1))
}

// field_name_may_be_shared is false for a field name that no struct declares
// `shared`: every shared-field lookup of it fails.
@[inline]
fn (g &FlatGen) field_name_may_be_shared(field_name string) bool {
	return !g.shared_field_names_ready || field_name in g.shared_field_names
}

fn (mut g FlatGen) shared_field_info(type_name_id u32, field_name string) ?SharedFieldInfo {
	if !g.field_name_may_be_shared(field_name) {
		return none
	}
	type_name := flat.source_type_name(type_name_id)
	if wrapper := g.shared_type_names[type_name] {
		return g.shared_field_info(wrapper.inner, field_name)
	}
	info := g.find_struct_decl(type_name_id) or {
		return g.generic_shared_field_info(type_name_id, field_name)
	}
	old_module := g.tc.cur_module
	g.tc.cur_module = info.module
	defer {
		g.tc.cur_module = old_module
	}
	for field_id in info.shared_fields {
		field := g.a.node(field_id)
		if field.value != field_name {
			continue
		}
		inner := shared_inner_type_text(field.typ) or { return none }
		qualified_inner := g.shared_canonical_inner(inner, info.module, info.node.pos.id)
		old_file := g.tc.cur_file
		g.tc.cur_file = ''
		wrapper := g.shared_wrapper_c_name(qualified_inner)
		g.tc.cur_file = old_file
		return SharedFieldInfo{
			inner:   qualified_inner
			wrapper: wrapper
			module:  info.module
		}
	}
	return none
}

fn (mut g FlatGen) atomic_selector_type(id flat.NodeId) ?types.Type {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.node(id)
	if node.kind != .selector || node.children_count == 0 {
		return none
	}
	base_id := g.a.child(node, 0)
	mut base_type := types.unwrap_pointer(g.usable_expr_type(base_id))
	if base_type is types.Alias {
		base_type = types.unwrap_pointer(base_type.base_type)
	}
	if base_type !is types.Struct {
		return none
	}
	struct_type := base_type as types.Struct
	info := g.find_struct_decl(struct_type.source_type_id()) or { return none }
	old_module := g.tc.cur_module
	g.tc.cur_module = info.module
	defer {
		g.tc.cur_module = old_module
	}
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind == .field_decl && field.value == node.value
			&& flat.source_type_shape(flat.source_type_syntax(field.typ).trimmed()).has(.atomic_type) {
			return *g.tc.parse_type(flat.source_type_syntax(flat.source_type_syntax(field.typ).trimmed()).raw_base())
		}
	}
	return none
}

fn (g &FlatGen) atomic_helper_suffix(typ &types.Type) string {
	ct := g.tc.c_type(typ)
	return match ct {
		'i8', 'u8', 'byte', 'bool', 'char' { 'byte' }
		'i16', 'u16' { 'u16' }
		'i64', 'u64', 'isize', 'uint' { 'u64' }
		// Portable C defines the `_w` helpers for the C compiler's `int` width.
		types.portable_int_c_type { pointer_width_suffix }
		else { 'u32' }
	}
}

fn (mut g FlatGen) shared_type_forward_decls() {
	for name in g.sorted_shared_wrapper_names() {
		if name == 'mach_timebase_info_data_t' {
			continue
		}
		g.writeln('typedef struct ${name} ${name};')
		g.writeln('static inline void* __dup${name}(void* src, int sz);')
	}
}

fn (mut g FlatGen) shared_struct_decls() {
	names := g.sorted_shared_wrapper_names()
	if names.len == 0 {
		return
	}
	g.writeln('// V shared types:')
	old_module := g.tc.cur_module
	for name in names {
		info := g.shared_type_names[name] or { continue }
		g.tc.cur_module = info.module
		val_ct := g.shared_value_c_type(info.inner)
		g.writeln('struct ${name} {')
		g.writeln('\tsync__RwMutex mtx;')
		if g.is_interface_type_name(info.inner) {
			g.writeln('\tsync__RwMutex* mtx_ptr;')
		}
		g.writeln('\t${val_ct} val;')
		g.writeln('};')
	}
	g.tc.cur_module = old_module
	g.writeln('')
}

fn (mut g FlatGen) shared_dup_fns() {
	names := g.sorted_shared_wrapper_names()
	if names.len == 0 {
		return
	}
	for name in names {
		g.writeln('static inline void* __dup${name}(void* src, int sz) {')
		g.writeln('#if defined(_VPREALLOC)')
		g.writeln('\t${name}* dest = (${name}*)malloc((size_t)sz);')
		g.writeln('\tmemcpy(dest, src, (size_t)sz);')
		g.writeln('#else')
		// Shared aliases and worker stacks keep the non-moving wrapper alive.
		// Uncollectable storage would permanently root it and its payload.
		g.writeln('\t${name}* dest = (${name}*)memdup(src, (ptrdiff_t)sz);')
		g.writeln('#endif')
		g.writeln('\tsync__RwMutex__init(&dest->mtx);')
		g.writeln('\treturn dest;')
		g.writeln('}')
	}
	g.writeln('')
}

fn (mut g FlatGen) gen_shared_storage_expr(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.gen_shared_storage_expr(g.a.child(&node, 0))
	}
	if node.kind == .prefix && (node.value == 'shared' || node.value.starts_with('shared:'))
		&& node.children_count > 0 {
		return g.gen_shared_storage_expr(g.a.child(&node, 0))
	}
	if node.kind == .ident && g.local_storage_is_shared(node.value) {
		g.write(g.shared_storage_ident_c_name(node.value))
		return true
	}
	if node.kind == .index && node.children_count > 1 {
		return g.gen_shared_array_index_storage_expr(g.a.child(&node, 0), g.a.child(&node, 1))
	}
	if node.kind != .selector || node.children_count == 0 {
		return false
	}
	base_id := g.a.child(&node, 0)
	base_type0 := g.usable_expr_type(base_id)
	return g.gen_shared_field_storage_selector(base_id, base_type0, node.value, node.op)
}

fn (mut g FlatGen) gen_local_shared_value_selector(base_id flat.NodeId, field string) bool {
	if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return false
	}
	base := g.a.nodes[int(base_id)]
	if base.kind != .ident || !g.local_storage_is_shared(base.value) {
		return false
	}
	mut base_type := types.unwrap_pointer(g.usable_expr_type(base_id))
	if base_type is types.Alias {
		base_type = types.unwrap_pointer(base_type.base_type)
	}
	g.write(g.shared_storage_ident_c_name(base.value))
	if field == 'len' && cgen_type_is_map(base_type) {
		g.write('->val.data->count')
		return true
	}
	g.write('->val.')
	// Shared storage is handled before the general synthetic sum-tag selector.
	if field == '__v_sum_type_tag__' && g.sum_type_name_for_type(base_type) != none {
		g.write('typ')
	} else {
		g.write(c_field_name(field))
	}
	if base_type is types.Struct {
		if _ := g.shared_field_info(base_type.source_type_id(), field) {
			g.write('->val')
		}
	}
	return true
}

fn (mut g FlatGen) gen_shared_field_storage_selector(base_id flat.NodeId, base_type0 types.Type, field string, op flat.Op) bool {
	if !g.field_name_may_be_shared(field) {
		return false
	}
	mut base_type := types.unwrap_pointer(base_type0)
	if base_type is types.Alias {
		base_type = types.unwrap_pointer(base_type.base_type)
	}
	if base_type !is types.Struct {
		return false
	}
	struct_type := base_type as types.Struct
	struct_id := struct_type.source_type_id()
	if g.shared_storage_known_absent(struct_id, field) {
		return false
	}
	_ = g.shared_field_info(struct_id, field) or {
		// The checker keeps an independent, fully qualified shared-field index.
		// Use it when a worker has a stale short struct name in synthetic code.
		if !g.tc.struct_field_is_shared(struct_id, field) {
			g.note_shared_storage_absent(struct_id, field)
			return false
		}
		SharedFieldInfo{}
	}
	base := g.a.nodes[int(base_id)]
	if base.kind == .ident && g.local_storage_is_shared(base.value) {
		g.write(g.shared_storage_ident_c_name(base.value))
		g.write('->val.')
		g.write(c_field_name(field))
		return true
	}
	needs_paren := base.kind !in [.ident, .selector]
	if needs_paren {
		g.write('(')
	}
	g.gen_expr(base_id)
	if needs_paren {
		g.write(')')
	}
	if op == .arrow || base_type0 is types.Pointer {
		g.write('->')
	} else {
		g.write('.')
	}
	g.write(c_field_name(field))
	return true
}

fn (mut g FlatGen) gen_shared_field_value_selector(base_id flat.NodeId, base_type0 types.Type, field string, op flat.Op) bool {
	// Both storage selector attempts below fail for such a field.
	if !g.field_name_may_be_shared(field) {
		return false
	}
	if g.gen_shared_field_storage_selector(base_id, base_type0, field, op) {
		g.write('->val')
		return true
	}
	if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return false
	}
	base := g.a.nodes[int(base_id)]
	if base.typ == 0 {
		return false
	}
	// Synthetic string methods can retain a stale short-name scope type while the
	// exact qualified receiver type remains on the selector's base node.
	annotated_base_type := g.parse_node_type(&base)
	if annotated_base_type is types.Unknown || annotated_base_type is types.Void
		|| !g.gen_shared_field_storage_selector(base_id, annotated_base_type, field, op) {
		return false
	}
	g.write('->val')
	return true
}

fn (mut g FlatGen) gen_shared_field_expr_for_field(value_id flat.NodeId, struct_name_id u32, field_name string, expected types.Type) bool {
	info := g.shared_field_info(struct_name_id, field_name) or { return false }
	if g.gen_shared_interface_field_expr(value_id, expected, info) {
		return true
	}
	if g.gen_shared_storage_expr(value_id) {
		return true
	}
	if fixed := array_fixed_type(expected) {
		literal := g.fixed_array_compound_literal_expr(value_id, fixed)
		brace := literal.index_u8(`{`)
		if brace >= 0 {
			g.write('(${info.wrapper}*)__dup${info.wrapper}(&(${info.wrapper}){.mtx = {0}, .val = ')
			g.write(literal[brace..])
			g.write('}, sizeof(${info.wrapper}))')
			return true
		}
		// A non-literal fixed-array value cannot initialize the array member in a
		// compound literal (`.val = arr` is invalid C), so build the wrapper in a
		// temp and memcpy the value in, mirroring the non-shared fixed-array path.
		tmp := g.tmp_name()
		g.write('({ ${info.wrapper} ${tmp} = {.mtx = {0}}; memcpy(${tmp}.val, ')
		g.gen_struct_field_expr(value_id, expected)
		g.write(', sizeof(${tmp}.val)); (${info.wrapper}*)__dup${info.wrapper}(&${tmp}, sizeof(${info.wrapper})); })')
		return true
	}
	g.write('(${info.wrapper}*)__dup${info.wrapper}(&(${info.wrapper}){.mtx = {0}, .val = ')
	g.gen_struct_field_expr(value_id, expected)
	g.write('}, sizeof(${info.wrapper}))')
	return true
}

fn (mut g FlatGen) gen_shared_interface_field_expr(value_id flat.NodeId, expected types.Type, info SharedFieldInfo) bool {
	iface_type := if expected is types.Alias { *expected.base_type } else { expected }
	if iface_type !is types.Interface {
		return false
	}
	storage := g.shared_arg_storage_c_expr(value_id) or { return false }
	actual := types.unwrap_pointer(g.usable_expr_type(value_id))
	if actual is types.Interface || actual is types.Unknown || actual is types.Void {
		return false
	}
	iface := iface_type as types.Interface
	type_id := g.iface_type_id_for_concrete(iface.source_type_id(), actual)
	if type_id == 0 {
		return false
	}
	iface_ct := g.tc.c_type(types.Type(iface))
	g.write('(${info.wrapper}*)__dup${info.wrapper}(&(${info.wrapper}){.mtx = {0}, .mtx_ptr = &${storage}->mtx, .val = (${iface_ct}){._typ = ${type_id}, ._object = &${storage}->val')
	for field in g.tc.interface_fields[iface.source_type_id()] or { []types.StructField{} } {
		if interface_field_type_contains_self_by_value(field.typ, iface.source_type_id()) {
			continue
		}
		g.write(', .${g.cname(field.name)} = ${storage}->val.${g.cname(field.name)}')
	}
	g.write('}}, sizeof(${info.wrapper}))')
	return true
}

fn (mut g FlatGen) gen_shared_default_value_for_field(struct_name_id u32, field_name string, field_type types.Type) bool {
	info := g.shared_field_info(struct_name_id, field_name) or { return false }
	old_module := g.tc.cur_module
	g.tc.cur_module = info.module
	inner_type := g.tc.parse_type(info.inner)
	g.write('(${info.wrapper}*)__dup${info.wrapper}(&(${info.wrapper}){.mtx = {0}, .val = ')
	if inner_type is types.Map {
		g.write_new_map(inner_type.key_type, inner_type.value_type)
	} else if inner_type is types.Array {
		g.write(g.array_allocation_expr(inner_type.elem_type, '0', '0'))
	} else if fixed := array_fixed_type(inner_type) {
		// `.val` is an array member: a `(Array_fixed_T_N){0}` compound literal would decay
		// to a pointer there and initialize the first element with its address.
		g.write(g.empty_fixed_array_initializer_string(fixed))
	} else {
		g.gen_default_value_for_type(inner_type)
	}
	g.write('}, sizeof(${info.wrapper}))')
	g.tc.cur_module = old_module
	_ = field_type
	return true
}

// struct_init_c_type_name supports struct init c type name handling for FlatGen.
// generic_struct_init_instance_ct returns the concrete-instance C type name for a
// bare generic struct literal whose type args are pinned by the surrounding expected
// type (e.g. `Vec4{..}` written where a `Vec4[f32]` is expected). Returns none when
// the literal is already specialized, the base is not a generic struct, or the
// expected type is not a matching concrete instance.
fn (g &FlatGen) generic_struct_init_instance_ct(type_name_id u32) ?string {
	return g.struct_init_value_c_type(g.generic_struct_init_instance_type(type_name_id)?)
}

fn (g &FlatGen) struct_init_value_c_type(typ &types.Type) string {
	clean := unalias_type(types.unwrap_all_pointers(typ))
	if clean is types.Struct && !flat.source_type_query(clean.source_type_id()).has(.c_prefix) {
		// A bare (unqualified) struct name that is not itself a registered struct is
		// the short form of a type reached through a selective import (`import flag
		// { Command }`, then `Command{...}`). Resolve it to the declaring module's
		// qualified name so the C declaration type matches the struct initializer
		// (`flag__Command`), not a bare `Command`.
		if !flat.source_type_shape(clean.source_type_id()).has(.dotted) && clean.source_type_id() !in g.tc.structs {
			if info := g.find_struct_decl(clean.source_type_id()) {
				if !flat.source_type_query(info.full_name).has(.c_prefix) && info.full_name != clean.source_type_id() {
					return g.struct_cname(info.full_name_text())
				}
			}
		}
		// Route through the struct type mapper so user declarations that collide
		// with runtime C names (`Array`, `map`, ...) keep their collision-safe name.
		return g.struct_cname(clean.name())
	}
	if info := g.find_struct_decl(typ.source_type_id()) {
		return if flat.source_type_query(info.full_name).has(.c_prefix) {
			g.struct_cname(info.full_name_text())
		} else {
			g.cname(info.full_name_text())
		}
	}
	return g.tc.c_type(typ)
}

fn (g &FlatGen) generic_struct_init_instance_ct_for_node(node flat.Node) ?string {
	if g.skip_generics {
		return none
	}
	if node.typ != 0 {
		candidate := g.parse_node_type(&node)
		base := unalias_type(types.unwrap_all_pointers(candidate))
		if base !is types.Array && base !is types.ArrayFixed {
			name_id := base.source_type_id()
			base_short := flat.source_type_syntax(flat.source_type_syntax(name_id).generic_base()).unqualified()
			node_short := flat.source_type_syntax(node.source_value_id()).unqualified()
			if flat.source_type_shape(name_id).has(.bracketed) {
				if ct := g.concrete_generic_struct_init_ct(name_id) {
					if base_short == node_short
						|| g.flattened_generic_struct_c_type_short_name(ct) == node.value_text() {
						return ct
					}
				}
				if base_short == node_short {
					return g.struct_init_value_c_type(base)
				}
			}
		}
	}
	return g.generic_struct_init_instance_ct(node.source_value_id())
}

fn (g &FlatGen) generic_struct_init_instance_name_for_node(node flat.Node) ?u32 {
	if node.typ != 0 {
		candidate := g.parse_node_type(&node)
		base := unalias_type(types.unwrap_all_pointers(candidate))
		if base !is types.Array && base !is types.ArrayFixed {
			base_id := base.source_type_id()
			base_syntax := flat.source_type_syntax(base_id)
			if flat.source_type_shape(base_id).has(.bracketed)
				&& flat.source_type_syntax(base_syntax.generic_base()).unqualified() == flat.source_type_syntax(node.source_value_id()).unqualified() {
				return base_id
			}
		}
	}
	return g.generic_struct_init_instance_name(node.source_value_id())
}

// generic_struct_init_instance_name is the concrete-instance V type name (`Box[int]`)
// for a bare generic struct literal, so field and default lookups use the materialized
// key under which the struct's fields are stored (the bare `Box` entry is removed by
// monomorphization), not just the emitted C type.
fn (g &FlatGen) generic_struct_init_instance_name(type_name_id u32) ?u32 {
	return g.generic_struct_init_instance_type(type_name_id)?.source_type_id()
}

// generic_struct_init_instance_type resolves the concrete generic instance a bare literal
// adopts from the surrounding expected/return type (e.g. `Vec4{..}` -> `Vec4[f32]`).
// Returns none when the literal is already specialized, the base is not a generic struct,
// or the expected type is not a matching concrete instance.
fn (g &FlatGen) generic_struct_init_instance_type(type_name_id u32) ?types.Type {
	if g.skip_generics {
		return none
	}
	if flat.source_type_shape(type_name_id).has(.bracketed) {
		return none
	}
	short_id := flat.source_type_syntax(type_name_id).unqualified()
	// Prefer the explicit expected type; fall back to the enclosing function's return
	// type ONLY for a literal in return position (a bare generic literal there carries
	// no expected_expr_type) — otherwise a `Box{...}` in a local decl / argument whose
	// expected type is the bare `Box` would be wrongly materialised as `Box_int`. Only
	// adopt a candidate whose generic base matches the literal's base, so unrelated
	// expected types never rename the struct.
	//
	// Note: `tc.struct_generic_params` is empty by cgen time, so the candidate's
	// shape (a `Base[args]` instance whose base short-name equals the literal's) is
	// the sole evidence that this bare literal is a generic struct instantiation.
	mut candidates := [g.expected_expr_type]
	if g.in_return {
		candidates << g.cur_fn_ret
	}
	for cand in candidates {
		// Unwrap a pointer so a `&Box[int]` expected type still matches a bare `Box`
		// literal — the heap path (`&Box{..}`) needs the struct (`Box_int`), not the
		// pointer, type name.
		base_cand := unalias_type(types.unwrap_all_pointers(cand))
		// A fixed/dynamic array type is not a generic struct instance even though its
		// `.name()` renders like one (`[2]Foo` -> `Foo[2]`); skip it so a `Foo{..}` element
		// of a `[2]Foo` literal keeps its element type instead of adopting the array type.
		if base_cand is types.ArrayFixed || base_cand is types.Array {
			continue
		}
		cand_id := base_cand.source_type_id()
		if !flat.source_type_shape(cand_id).has(.bracketed) { continue }
		cand_base_id := flat.source_type_syntax(cand_id).generic_base()
		if cand_base_id == 0 || flat.source_type_syntax(cand_base_id).unqualified() != short_id {
			continue
		}
		return *base_cand
	}
	return none
}

// struct_init_c_type_name returns the C type of a struct literal spelled
// `type_name_id`. Unless the spelling is a generic application or a flattened
// generic name, which take the C type of the expected or returned value, the
// answer only depends on the spelling within one body: the body memo keeps it.
fn (mut g FlatGen) struct_init_c_type_name(type_name_id u32) string {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.struct_init_names.len == 0 {
		return g.struct_init_c_type_name_uncached(type_name_id)
	}
	slot := int(((u64(type_name_id) * u64(0x9e3779b1)) >> 7) & u64(body_struct_init_name_slots - 1))
	entry := unsafe { &memo.struct_init_names[slot] }
	if entry.generation == memo.generation && entry.type_id == type_name_id {
		return entry.name
	}
	name := g.struct_init_c_type_name_uncached(type_name_id)
	if !g.struct_init_c_type_name_reads_context(g.struct_init_import_alias_type_name(type_name_id)) {
		memo.struct_init_names[slot] = BodyStructInitNameQuery{
			type_id:    type_name_id
			generation: memo.generation
			name:       name
		}
	}
	return name
}

// struct_init_c_type_name_reads_context reports whether struct_init_c_type_name
// may consult the expected or returned type for the import-resolved spelling
// `init_id` (see generic_struct_init_app_ct_from_context and
// flattened_generic_struct_init_ct_from_context).
fn (g &FlatGen) struct_init_c_type_name_reads_context(init_id u32) bool {
	clean_id := flat.source_type_syntax(init_id).trimmed()
	_, args_source_ids, ok := g.shared_generic_app_parts(clean_id)
	if ok && args_source_ids.len > 0 {
		return true
	}
	return clean_id != 0 && !flat.source_type_shape(clean_id).has(.bracketed)
		&& flat.source_type_syntax(clean_id).underscored()
}

fn (mut g FlatGen) struct_init_c_type_name_uncached(type_name_id u32) string {
	init_type_name_source_id := g.struct_init_import_alias_type_name(type_name_id)
	init_type_name_shape := flat.source_type_shape(init_type_name_source_id)
	typ := g.tc.parse_type(init_type_name_source_id)
	if typ is types.OptionType || typ is types.ResultType {
		return g.optional_type_name(typ)
	}
	if typ is types.MultiReturn {
		return g.value_c_type(typ)
	}
	if typ is types.Alias {
		return g.value_c_type(typ)
	}
	if ct := g.generic_struct_init_app_ct_from_context(init_type_name_source_id) {
		return ct
	}
	if init_type_name_shape.has(.bracketed) {
		if ct := g.concrete_generic_struct_init_ct(init_type_name_source_id) {
			return ct
		}
		if info := g.find_struct_decl(init_type_name_source_id) {
			return if flat.source_type_query(info.full_name).has(.c_prefix) {
				g.struct_cname(info.full_name_text())
			} else {
				g.cname(info.full_name_text())
			}
		}
		if typ is types.Struct && !flat.source_type_query(typ.source_type_id()).has(.c_prefix) {
			return g.cname(typ.name())
		}
		return g.tc.c_type(typ)
	}
	if ct := g.flattened_generic_struct_init_ct_from_context(init_type_name_source_id) {
		return ct
	}
	if ct := g.flattened_generic_struct_init_ct(init_type_name_source_id) {
		return ct
	}
	info := g.find_struct_decl(init_type_name_source_id) or {
		return g.tc.c_type(g.tc.parse_type(init_type_name_source_id))
	}
	if flat.source_type_query(info.full_name).has(.c_prefix) {
		return g.tc.c_type(g.tc.parse_type(info.full_name))
	}
	return g.struct_cname(info.full_name_text())
}

// concrete_generic_struct_init_ct finds the C type of the materialized struct
// instance a generic application spelling names. It scans the whole struct
// registry, which cgen no longer changes, so the answer is memoized per spelling.
fn (g &FlatGen) concrete_generic_struct_init_ct(type_name_id u32) ?string {
	if !isnil(g.generic_init_ct_cache) {
		mut cache := g.generic_init_ct_cache
		if cached := cache.get_id(type_name_id) {
			if cached == 0 {
				return none
			}
			return flat.source_type_name(cached)
		}
	}
	if result := g.concrete_generic_struct_init_ct_uncached(type_name_id) {
		if result.len > 0 && !isnil(g.generic_init_ct_cache) {
			mut cache := g.generic_init_ct_cache
			cache.put_id(type_name_id, flat.source_type_id(result))
		}
		return result
	}
	if !isnil(g.generic_init_ct_cache) {
		mut cache := g.generic_init_ct_cache
		cache.put_id(type_name_id, 0)
	}
	return none
}

fn (g &FlatGen) concrete_generic_struct_init_ct_uncached(type_name_id u32) ?string {
	base_source_id, args_source_ids, ok := g.shared_generic_app_parts(type_name_id)
	if !ok || args_source_ids.len == 0 {
		return none
	}
	wanted_suffix := generic_receiver_type_suffixes(args_source_ids)
	wanted_suffix_key := wanted_suffix.replace('_', '')
	wanted_base := flat.source_type_syntax(base_source_id).unqualified()
	mut matches := []string{}
	mut base_matches := []string{}
	// Iterate the registry in place (same order as keys()) and resolve a name
	// only for the generic applications that can match.
	for registry_candidate_id, _ in g.tc.structs {
		candidate_base_source_id, candidate_args_source_ids, candidate_ok := g.shared_generic_app_parts(registry_candidate_id)
		if !candidate_ok || candidate_args_source_ids.len != args_source_ids.len
			|| flat.source_type_syntax(candidate_base_source_id).unqualified() != wanted_base {
			continue
		}
		candidate := flat.source_type_name(registry_candidate_id)
		ct := g.struct_cname(candidate)
		if ct !in base_matches {
			base_matches << ct
		}
		if generic_receiver_type_suffixes(candidate_args_source_ids).replace('_', '') != wanted_suffix_key {
			continue
		}
		if ct !in matches {
			matches << ct
		}
	}
	if matches.len == 1 {
		return matches[0]
	}
	if base_matches.len == 1 {
		return base_matches[0]
	}
	return none
}

const cgen_compact_generic_open = flat.source_type_id('[')
const cgen_compact_generic_close = flat.source_type_id(']')
const cgen_compact_generic_separator = flat.source_type_id(',')

// cgen_compact_generic_type_id retains the compact comma spelling of legacy Cgen helpers.
fn cgen_compact_generic_type_id(base u32, args []u32) u32 {
	mut parts := [base, cgen_compact_generic_open]
	for index, arg in args {
		if index > 0 { parts << cgen_compact_generic_separator }
		parts << arg
	}
	parts << cgen_compact_generic_close
	return flat.source_type_composition(.concat, parts)
}

fn (g &FlatGen) struct_init_import_alias_type_name(type_name_id u32) u32 {
	// The rewrite depends on the spelling and the current file's imports, which a
	// body memo keeps fixed.
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.alias_type_names.len == 0 {
		return g.struct_init_import_alias_type_name_uncached(type_name_id)
	}
	slot := int(((u64(type_name_id) * u64(0x9e3779b1)) >> 7) & u64(body_alias_type_name_slots - 1))
	entry := unsafe { &memo.alias_type_names[slot] }
	if entry.generation == memo.name_generation && entry.type_id == type_name_id {
		return entry.value
	}
	result := g.struct_init_import_alias_type_name_uncached(type_name_id)
	memo.alias_type_names[slot] = BodyAliasTypeNameQuery{
		type_id:    type_name_id
		generation: memo.name_generation
		value:      result
	}
	return result
}

fn (g &FlatGen) struct_init_import_alias_type_name_uncached(type_name_id u32) u32 {
	base_source_id, args_source_ids, is_generic := g.shared_generic_app_parts(type_name_id)
	if is_generic && args_source_ids.len > 0 && !flat.source_type_shape(base_source_id).has(.dotted) {
		mut resolved := []u32{}
		if g.tc.cur_file.len > 0 {
			if candidates := g.tc.file_selective_import_ids(g.tc.cur_file, base_source_id) {
				for candidate in candidates {
					if candidate != 0 && candidate !in resolved {
						resolved << candidate
					}
				}
			}
		}
		if resolved.len == 0 {
			// Specialized function bodies can be emitted after the top-level file
			// cursor has moved. Recover a selective type import only when its short
			// name has one unambiguous target across the checked files.
			for _, info in g.tc.selective_import_files {
				candidates := info.selective_imports[base_source_id] or { continue }
				for candidate in candidates {
					if candidate != 0 && candidate !in resolved {
						resolved << candidate
					}
				}
			}
		}
		if resolved.len == 1 {
			return cgen_compact_generic_type_id(resolved[0], args_source_ids)
		}
	}
	if !flat.source_type_shape(type_name_id).has(.dotted) {
		return type_name_id
	}
	if type_name_id in g.struct_decl_infos || type_name_id in g.tc.structs {
		return type_name_id
	}
	syntax := flat.source_type_syntax(type_name_id)
	if syntax.first_dot_prefix() == 0 || syntax.first_dot_suffix() == 0 {
		return type_name_id
	}
	if mod := g.import_alias_module(flat.source_type_name(syntax.first_dot_prefix())) {
		return flat.source_type_composition_two(.qualified, flat.source_type_id(mod), syntax.first_dot_suffix())
	}
	return type_name_id
}

fn (g &FlatGen) generic_struct_init_app_ct_from_context(type_name_id u32) ?string {
	base_source_id, args_source_ids, ok := g.shared_generic_app_parts(flat.source_type_syntax(type_name_id).trimmed())
	if !ok || args_source_ids.len == 0 {
		return none
	}
	base_short_id := flat.source_type_syntax(base_source_id).unqualified()
	arg_suffix := generic_receiver_type_suffixes(args_source_ids)
	for candidate in [g.expected_expr_type, g.cur_fn_ret] {
		candidate_type0 := types.unwrap_pointer(candidate)
		candidate_type := if candidate_type0 is types.OptionType {
			*candidate_type0.base_type
		} else if candidate_type0 is types.ResultType {
			*candidate_type0.base_type
		} else {
			candidate_type0
		}
		if candidate_type is types.Void || candidate_type is types.Unknown {
			continue
		}
		candidate_base_source_id, candidate_args_source_ids, candidate_ok := g.shared_generic_app_parts(candidate_type.source_type_id())
		if !candidate_ok || candidate_args_source_ids.len != args_source_ids.len {
			continue
		}
		if flat.source_type_syntax(candidate_base_source_id).unqualified() != base_short_id {
			continue
		}
		if generic_receiver_type_suffixes(candidate_args_source_ids) == arg_suffix {
			context_ct := g.tc.c_type(candidate_type)
			mut context_ct_id := u32(0)
			if !isnil(g.generic_struct_context_ct_cache) {
				context_ct_id = flat.source_type_id(context_ct)
				mut cache := g.generic_struct_context_ct_cache
				if cached := cache.get_id(context_ct_id) {
					return flat.source_type_name(cached)
				}
			}
			mut matches := []string{}
			for _, info in g.struct_decl_infos {
				candidate_ct := g.struct_cname(info.full_name_text())
				if candidate_ct == context_ct
					|| g.flattened_generic_struct_c_type_short_name(candidate_ct) == context_ct {
					if candidate_ct !in matches {
						matches << candidate_ct
					}
				}
			}
			result := if matches.len == 1 { matches[0] } else { context_ct }
			if !isnil(g.generic_struct_context_ct_cache) {
				mut cache := g.generic_struct_context_ct_cache
				cache.put_id(context_ct_id, flat.source_type_id(result))
			}
			return result
		}
	}
	return none
}

fn (g &FlatGen) flattened_generic_struct_init_ct_from_context(type_name_id u32) ?string {
	clean_id := flat.source_type_syntax(type_name_id).trimmed()
	if clean_id == 0 || flat.source_type_shape(clean_id).has(.bracketed)
		|| !flat.source_type_syntax(clean_id).underscored() {
		return none
	}
	clean := flat.source_type_name(clean_id)
	for candidate in [g.expected_expr_type, g.cur_fn_ret] {
		base := types.unwrap_pointer(candidate)
		if base is types.Void || base is types.Unknown {
			continue
		}
		if !flat.source_type_shape(base.source_type_id()).has(.bracketed) {
			continue
		}
		ct := g.tc.c_type(base)
		if g.flattened_generic_struct_c_type_short_name(ct) == clean {
			return ct
		}
	}
	return none
}

fn (g &FlatGen) flattened_generic_struct_init_ct(type_name_id u32) ?string {
	clean_id := flat.source_type_syntax(type_name_id).trimmed()
	if clean_id == 0 || flat.source_type_shape(clean_id).has(.bracketed)
		|| !flat.source_type_syntax(clean_id).underscored() {
		return none
	}
	clean := flat.source_type_name(clean_id)
	mut matches := []string{}
	for registry_struct_name_id, _ in g.tc.structs {
		base_source_id, args_source_ids, ok := g.shared_generic_app_parts(registry_struct_name_id)
		if !ok || args_source_ids.len == 0 {
			continue
		}
		short_base := flat.source_type_name(flat.source_type_syntax(base_source_id).unqualified())
		ct := g.tc.c_type(g.tc.parse_type(registry_struct_name_id))
		candidates := [
			'${short_base}_${generic_receiver_type_suffixes(args_source_ids)}',
			g.flattened_generic_struct_c_type_short_name(ct),
		]
		if clean !in candidates {
			continue
		}
		if ct !in matches {
			matches << ct
		}
	}
	if matches.len == 1 {
		return matches[0]
	}
	if ct := g.same_module_flattened_generic_struct_ct(clean) {
		return ct
	}
	return none
}

fn (g &FlatGen) same_module_flattened_generic_struct_ct(clean string) ?string {
	if g.tc.cur_module.len == 0 || g.tc.cur_module == 'main' || g.tc.cur_module == 'builtin'
		|| !clean.contains('_') {
		return none
	}
	base := clean.all_before('_')
	suffix := clean.all_after('_')
	if base.len == 0 || suffix.len == 0 {
		return none
	}
	info := g.find_struct_decl(flat.source_type_id(base)) or { return none }
	if info.module != g.tc.cur_module || info.node.generic_params().len == 0 {
		return none
	}
	return '${g.cname(g.tc.cur_module)}__${g.cname(base)}_${g.cname(g.tc.cur_module)}__${suffix}'
}

fn (g &FlatGen) flattened_generic_struct_c_type_short_name(ct string) string {
	mut ct_id := u32(0)
	if !isnil(g.flattened_generic_name_cache) {
		ct_id = flat.source_type_id(ct)
		mut cache := g.flattened_generic_name_cache
		if cached := cache.get_id(ct_id) {
			return flat.source_type_name(cached)
		}
	}
	clean := trimmed_space(ct)
	if clean.len == 0 {
		return clean
	}
	mut out := []u8{}
	mut i := 0
	for i < clean.len {
		mut j := i
		for j < clean.len && ((clean[j] >= `a` && clean[j] <= `z`)
			|| (clean[j] >= `0` && clean[j] <= `9`)) {
			j++
		}
		if j > i && j + 1 < clean.len && clean[j] == `_` && clean[j + 1] == `_` {
			i = j + 2
			continue
		}
		out << clean[i]
		i++
	}
	result := out.bytestr()
	if !isnil(g.flattened_generic_name_cache) {
		mut cache := g.flattened_generic_name_cache
		cache.put_id(ct_id, flat.source_type_id(result))
	}
	return result
}

// find_struct_decl resolves find struct decl information for c.
fn (g &FlatGen) find_struct_decl(type_name_id u32) ?StructDeclInfo {
	// The declaration of a spelling depends on the current file's imports and the
	// current module, which a body memo keeps fixed.
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.struct_decls.len == 0 {
		return g.find_struct_decl_uncached(type_name_id)
	}
	slot := int(((u64(type_name_id) * u64(0x9e3779b1)) >> 7) & u64(body_struct_decl_query_slots - 1))
	entry := unsafe { &memo.struct_decls[slot] }
	if entry.generation == memo.name_generation && entry.type_id == type_name_id {
		if entry.found {
			return entry.info
		}
		return none
	}
	info := g.find_struct_decl_uncached(type_name_id) or {
		memo.struct_decls[slot] = BodyStructDeclQuery{
			type_id:    type_name_id
			generation: memo.name_generation
		}
		return none
	}
	memo.struct_decls[slot] = BodyStructDeclQuery{
		type_id:    type_name_id
		generation: memo.name_generation
		found:      true
		info:       info
	}
	return info
}

fn (g &FlatGen) find_struct_decl_uncached(type_name_id u32) ?StructDeclInfo {
	// A bare name belongs to the file that wrote it: `import model { Context }`
	// must select `model.Context` here even when another imported module declares
	// a same-named struct, or that homonym's declarations (fields, defaults)
	// leak into this file's literals. Checked before the per-module cache below,
	// because two files of one module can import different homonyms.
	if !flat.source_type_shape(type_name_id).has(.dotted) && g.tc.cur_file.len > 0 {
		for candidate_id in g.tc.file_selective_import_ids(g.tc.cur_file, type_name_id) or {
			[]u32{}
		} {
			if info := g.struct_decl_infos[candidate_id] {
				return info
			}
			// The selected name can be a type alias to a struct
			// (`import iam { Alias }`, `type Alias = Real`).
			if alias_target_source_id := g.struct_type_alias_target(candidate_id) {
				if info := g.find_struct_decl_preferred(alias_target_source_id) {
					return info
				}
				if info := g.find_struct_decl_fallback(alias_target_source_id) {
					return info
				}
			}
		}
	}
	if info := g.find_struct_decl_preferred(type_name_id) {
		return info
	}
	if alias_target_source_id := g.struct_type_alias_target(type_name_id) {
		if info := g.find_struct_decl_preferred(alias_target_source_id) {
			return info
		}
		if info := g.find_struct_decl_fallback(alias_target_source_id) {
			return info
		}
	}
	if g.bare_name_is_interface_or_sum_type(type_name_id) {
		return none
	}
	return g.find_struct_decl_fallback(type_name_id)
}

// bare_name_is_interface_or_sum_type reports whether the unqualified name `type_name_id` is
// that of an interface or a sum type here. Such a name never stands for a struct with the same
// short name in another module, which find_struct_decl_fallback finds for it: a boxed value
// is a literal of its interface.
fn (g &FlatGen) bare_name_is_interface_or_sum_type(type_name_id u32) bool {
	shape := flat.source_type_shape(type_name_id)
	if shape.has(.dotted) || shape.has(.bracketed) {
		return false
	}
	if type_name_id in g.tc.interface_names || type_name_id in g.tc.sum_types.ids {
		return true
	}
	qualified_id := g.tc.qualify_type_name(type_name_id)
	return qualified_id in g.tc.interface_names || qualified_id in g.tc.sum_types.ids
}

// StructFieldIndexBase maps each large checked field list, by the identity of
// its storage, to the position of every field name. The checker's struct
// tables do not change during codegen, so the index is built once before the
// body workers start and then shared by all of them read-only.
@[heap]
struct StructFieldIndexBase {
mut:
	by_fields map[u64]map[string]int
}

// TypeNameShortIndex holds the last name component of every struct, alias,
// enum, sum type and interface declaration. A name whose last component is not
// in it cannot denote such a type, qualified or not. Generic applications
// (names with `[`) are left out; lookups with `[` must not use the index.
// `alias_shorts` covers only the type aliases, `enum_shorts` the enums, flag
// enums and type aliases.
@[heap]
struct TypeNameShortIndex {
mut:
	shorts       map[u32]bool
	alias_shorts map[u32]bool
	enum_shorts  map[u32]bool
}

fn add_type_name_short(mut shorts map[u32]bool, name_id u32) {
	if flat.source_type_shape(name_id).has(.bracketed) {
		return
	}
	short_id := flat.source_type_syntax(name_id).unqualified()
	if short_id !in shorts {
		shorts[short_id] = true
	}
}

fn new_type_name_short_index(tc &types.TypeChecker) &TypeNameShortIndex {
	mut index := &TypeNameShortIndex{}
	for registry_name_id, _ in tc.structs {
		add_type_name_short(mut index.shorts, registry_name_id)
	}
	for registry_name_id, _ in tc.type_aliases.ids {
		add_type_name_short(mut index.shorts, registry_name_id)
		add_type_name_short(mut index.alias_shorts, registry_name_id)
		add_type_name_short(mut index.enum_shorts, registry_name_id)
	}
	for registry_name_id, _ in tc.enum_names {
		add_type_name_short(mut index.shorts, registry_name_id)
		add_type_name_short(mut index.enum_shorts, registry_name_id)
	}
	for registry_name_id, _ in tc.flag_enums {
		add_type_name_short(mut index.enum_shorts, registry_name_id)
	}
	for registry_name_id, _ in tc.sum_types.ids {
		add_type_name_short(mut index.shorts, registry_name_id)
	}
	for registry_name_id, _ in tc.interface_names {
		add_type_name_short(mut index.shorts, registry_name_id)
	}
	return index
}

// name_may_be_type_alias is false when no type alias can have the last name
// component of `name`.
@[inline]
fn (g &FlatGen) name_may_be_type_alias(name string) bool {
	return g.type_id_may_be_alias(flat.source_type_id(name))
}

// type_id_may_be_alias checks the cached final source type component.
@[inline]
fn (g &FlatGen) type_id_may_be_alias(name_id u32) bool {
	if isnil(g.type_name_short_index) { return true }
	shape := flat.source_type_shape(name_id)
	if shape.has(.bracketed) { return true }
	short_id := if shape.has(.dotted) {
		flat.source_type_syntax(name_id).unqualified()
	} else {
		name_id
	}
	return short_id in g.type_name_short_index.alias_shorts
}

// name_may_reach_enum is false when neither an enum nor a type alias can have
// the last name component of `name`.
@[inline]
fn (g &FlatGen) name_may_reach_enum(name string) bool {
	return g.type_id_may_reach_enum(flat.source_type_id(name))
}

// type_id_may_reach_enum checks the cached final source type component.
@[inline]
fn (g &FlatGen) type_id_may_reach_enum(name_id u32) bool {
	if isnil(g.type_name_short_index) { return true }
	shape := flat.source_type_shape(name_id)
	if shape.has(.bracketed) { return true }
	short_id := if shape.has(.dotted) {
		flat.source_type_syntax(name_id).unqualified()
	} else {
		name_id
	}
	return short_id in g.type_name_short_index.enum_shorts
}

// ident_may_name_type is false when `name` (as written, or as the checker
// qualifies it) cannot be the name of a struct, alias, enum, sum type or
// interface.
@[inline]
fn (g &FlatGen) ident_may_name_type(name string) bool {
	if isnil(g.type_name_short_index) { return true }
	// The short index holds interned ids, so a spelling that was never interned only
	// matches through its bracket or its unqualified suffix.
	name_id := flat.source_type_existing_id(name) or {
		if name.contains('[') { return true }
		if !name.contains('.') { return false }
		short_id := flat.source_type_existing_id(name.all_after_last('.')) or { return false }
		return short_id in g.type_name_short_index.shorts
	}
	shape := flat.source_type_shape(name_id)
	if shape.has(.bracketed) { return true }
	short_id := if shape.has(.dotted) {
		flat.source_type_syntax(name_id).unqualified()
	} else {
		name_id
	}
	return short_id in g.type_name_short_index.shorts
}

// struct_field_list_key identifies a field list by its storage and length.
@[inline]
fn struct_field_list_key(fields []types.StructField) u64 {
	// uint keeps a 32-bit address zero-extended, clear of the length bits.
	return u64(uint(voidptr(fields.data))) | (u64(fields.len) << 48)
}

// new_struct_field_index_base indexes the checked field lists that
// struct_field_type_cached would otherwise index once per worker batch.
fn new_struct_field_index_base(structs map[u32][]types.StructField) &StructFieldIndexBase {
	mut base := &StructFieldIndexBase{}
	for _, fields in structs {
		if fields.len < 32 || fields.len >= 65536 {
			continue
		}
		key := struct_field_list_key(fields)
		if key in base.by_fields {
			continue
		}
		mut indexed := map[string]int{}
		indexed.reserve(u32(fields.len))
		for i, field in fields {
			if field.name !in indexed {
				indexed[field.name] = i
			}
		}
		base.by_fields[key] = indexed
	}
	return base
}

// StructDeclPrefCache memoizes find_struct_decl_preferred per module context.
// The struct declaration tables are immutable during codegen; each worker owns
// a private instance (new_parallel_worker_config).
struct StructDeclPrefCache {
mut:
	texts              flat.TypeTextTable
	module             string
	entries            map[u32]StructDeclInfo
	misses             map[u32]bool
	field_entries      map[u32][]types.StructField
	field_indices      map[u32]map[string]int
	field_misses       map[u32]bool
	field_last_name    u32
	field_last_value   []types.StructField
	field_last_state   i8
	type_recent_owners [256]u32
	type_recent_fields [256]string
	type_recent_values [256]types.Type
	type_recent_states [256]i8
}

fn (mut cache StructDeclPrefCache) select_module(module_name string) {
	if cache.module.len == module_name.len
		&& (unsafe { cache.module.str == module_name.str } || cache.module == module_name) {
		return
	}
	cache.module = module_name
	cache.entries.clear()
	cache.misses.clear()
	cache.field_entries.clear()
	cache.field_indices.clear()
	cache.field_misses.clear()
	cache.field_last_name = 0
	cache.field_last_value = []types.StructField{}
	cache.field_last_state = 0
	cache.type_recent_states = [256]i8{}
}

fn (g &FlatGen) find_struct_decl_preferred(type_name_id u32) ?StructDeclInfo {
	mut cache := g.struct_decl_pref_cache
	if isnil(cache) {
		return g.find_struct_decl_preferred_uncached(type_name_id)
	}
	cache.select_module(g.tc.cur_module)
	// The source spelling ID is the identity the text table would intern.
	type_id := type_name_id
	if cached := cache.entries[type_id] {
		return cached
	}
	if cache.misses[type_id] {
		return none
	}
	if info := g.find_struct_decl_preferred_uncached(type_name_id) {
		cache.entries[type_id] = info
		return info
	}
	cache.misses[type_id] = true
	return none
}

fn (g &FlatGen) find_struct_decl_preferred_uncached(type_name_id u32) ?StructDeclInfo {
	has_dot := flat.source_type_shape(type_name_id).has(.dotted)
	short_name_id := flat.source_type_syntax(type_name_id).unqualified()
	preferred_name_id := if !has_dot && g.tc.cur_module.len > 0 && g.tc.cur_module != 'main'
		&& g.tc.cur_module != 'builtin' {
		flat.source_type_existing_id('${g.tc.cur_module}.${flat.source_type_name(type_name_id)}') or { return none }
	} else {
		type_name_id
	}
	if info := g.struct_decl_infos[preferred_name_id] {
		if info.node.source_value_id() == short_name_id {
			return info
		}
	}
	if has_dot {
		if info := g.struct_decl_infos[type_name_id] {
			return info
		}
	}
	// A program (`main`) type is bare-keyed (`full_name == short`) in the decl
	// tables; resolve an explicit `main.X` reference to it, and only to a genuinely
	// main-module declaration, so it never binds a same-named imported struct. A struct of
	// `builtin` has a bare name too.
	if flat.source_type_query(type_name_id).has(.main_prefix) {
		if info := g.struct_decl_infos[short_name_id] {
			if info.node.source_value_id() == short_name_id && info.module in ['', 'main', 'builtin'] {
				return info
			}
		}
	}
	return none
}

fn (g &FlatGen) find_struct_decl_fallback(type_name_id u32) ?StructDeclInfo {
	if flat.source_type_shape(type_name_id).has(.dotted) {
		return none
	}
	if info := g.struct_decl_short_infos[type_name_id] {
		return info
	}
	return none
}

struct StructDeclAlignment {
	value string
}

fn struct_decl_alignment_from_typ(typ string) ?StructDeclAlignment {
	for part in typ.split(',') {
		clean := part.trim_space()
		if clean == 'aligned' {
			return StructDeclAlignment{}
		}
		if clean.starts_with('aligned=') {
			align := clean.all_after('aligned=').trim_space()
			if align.len > 0 {
				return StructDeclAlignment{
					value: align
				}
			}
		}
	}
	return none
}

fn (g &FlatGen) struct_decl_alignment_for_name(type_name_id u32) ?StructDeclAlignment {
	info := g.find_struct_decl(type_name_id) or { return none }
	return struct_decl_alignment_from_typ(info.node.typ_text())
}

fn (g &FlatGen) struct_decl_alignment_for_init_names(type_name_id u32, fallback_name_id u32) ?StructDeclAlignment {
	if align := g.struct_decl_alignment_for_name(type_name_id) {
		return align
	}
	if align := g.struct_decl_alignment_for_name(fallback_name_id) {
		return align
	}
	return none
}

fn (g &FlatGen) struct_decl_alignment_attr(align StructDeclAlignment) string {
	// glibc can define __attribute__(x) to nothing under TinyCC. Its alternate
	// spelling survives that macro even when headers precede the declaration.
	attr := if g.tcc_program_unit || g.ccompiler == 'tinyc' || g.ccompiler.to_lower().contains('tcc') {
		'__attribute'
	} else {
		'__attribute__'
	}
	if align.value.len == 0 {
		return '${attr}((aligned))'
	}
	return '${attr}((aligned(${align.value})))'
}

// struct_decl_alignment_declspec is MSVC's spelling of a struct alignment. A bare
// `@[aligned]` asks for the target's largest alignment, like GCC's `aligned`, which is
// 16 bytes on the x86-64 and arm64 targets MSVC compiles for.
fn struct_decl_alignment_declspec(align StructDeclAlignment) string {
	value := if align.value.len > 0 { align.value } else { '16' }
	return '__declspec(align (${value}))'
}

fn struct_decl_alignment_memdup_arg(align StructDeclAlignment, c_type string) string {
	if align.value.len > 0 {
		return align.value
	}
	return 'V_ALIGNOF(${c_type})'
}

fn (g &FlatGen) struct_decl_alignment_c_type(type_name_id u32, fallback string) string {
	resolved_name := g.struct_init_resolved_decl_name(type_name_id)
	if resolved_name == 0 {
		return fallback
	}
	ct := g.tc.c_type(g.tc.parse_type(resolved_name))
	if ct.len == 0 || ct == 'void' {
		return fallback
	}
	if fallback != ct && fallback.ends_with('__${ct}') {
		return fallback
	}
	if qualified_ct := g.unique_qualified_struct_c_type(ct) {
		return qualified_ct
	}
	// Main-module declarations are bare-keyed in the semantic tables, while C
	// emits their typedefs with the `main__` namespace.
	if !flat.source_type_shape(resolved_name).has(.dotted) && resolved_name in g.tc.structs {
		decl_module := g.tc.struct_modules[resolved_name] or { '' }
		if decl_module in ['', 'main'] {
			return 'main__${g.cname(flat.source_type_name(resolved_name))}'
		}
	}
	if info := g.find_struct_decl(resolved_name) {
		if !flat.source_type_shape(resolved_name).has(.dotted) && info.module in ['', 'main'] {
			return 'main__${g.cname(flat.source_type_name(resolved_name))}'
		}
	}
	return ct
}

fn (g &FlatGen) tinyc_stack_value_alignment(typ &types.Type, c_type string) ?string {
	if !g.tcc_program_unit && g.ccompiler != 'tinyc' && !g.ccompiler.to_lower().contains('tcc') {
		return none
	}
	if typ is types.Pointer {
		return none
	}
	clean := unalias_type(typ)
	if clean !is types.Struct {
		return none
	}
	for name_id in [typ.source_type_id(), clean.source_type_id()] {
		if name_id == 0 {
			continue
		}
		if align := g.struct_decl_alignment_for_name(name_id) {
			align_ct := g.struct_decl_alignment_c_type(clean.source_type_id(), c_type)
			return struct_decl_alignment_memdup_arg(align, align_ct)
		}
	}
	if c_type.len > 0 {
		if align := g.struct_decl_alignment_for_name(flat.source_type_id(c_type)) {
			align_ct := g.struct_decl_alignment_c_type(clean.source_type_id(), c_type)
			return struct_decl_alignment_memdup_arg(align, align_ct)
		}
	}
	return none
}

fn (g &FlatGen) struct_type_alias_target(type_name_id u32) ?u32 {
	// A generic specialization pins a caller-owned alias as `main.Alias`. Resolve
	// its base semantically before the active imported module can requalify the
	// alias target (`Context`) to its own same-named struct (`veb.Context`).
	if flat.source_type_query(type_name_id).has(.main_prefix) && !flat.source_type_shape(flat.source_type_syntax(type_name_id).first_dot_suffix()).has(.dotted) {
		parsed := g.tc.parse_resolution_type(type_name_id)
		base := types.Type(*unalias_type(types.unwrap_all_pointers(parsed)))
		if base is types.Struct {
			if !flat.source_type_shape(base.source_type_id()).has(.dotted) && g.tc.struct_modules[base.source_type_id()] or { '' } in ['',
				'main'] {
				return flat.source_type_composition_two(.qualified, flat.source_type_id('main'), base.source_type_id())
			}
			return base.source_type_id()
		}
	}
	// Both lookups below name an alias with the same last component.
	if !g.type_id_may_be_alias(type_name_id) {
		return none
	}
	qualified_qname_id := g.tc.qualify_type_name(type_name_id)
	if target_source_id := g.tc.type_aliases.type_id(qualified_qname_id) {
		return target_source_id
	}
	if target_source_id := g.tc.type_aliases.type_id(type_name_id) {
		return target_source_id
	}
	return none
}

// Preserve a main-module lock for owner-sensitive defaults such as shared fields.
// The resolved declaration name is suitable for metadata keys, but its bare main
// spelling could select a same-named struct in the imported generic's module.
fn (g &FlatGen) struct_init_default_owner(type_name_id u32) u32 {
	resolved_id := g.struct_init_resolved_decl_name(type_name_id)
	if flat.source_type_query(type_name_id).has(.main_prefix) && !flat.source_type_shape(resolved_id).has(.dotted) {
		return type_name_id
	}
	return resolved_id
}

fn (g &FlatGen) struct_init_resolved_decl_name(type_name_id u32) u32 {
	if info := g.find_struct_decl(type_name_id) {
		return info.full_name
	}
	qualified_qname_id := g.tc.qualify_type_name(type_name_id)
	if qualified_qname_id in g.tc.structs {
		return qualified_qname_id
	}
	return type_name_id
}

// struct_field_type supports struct field type handling for FlatGen.
fn (g &FlatGen) struct_field_type(type_name_id u32, field_name string) ?types.Type {
	typ := g.struct_field_type_cached(type_name_id, field_name)?
	if shared_alias_ptr := g.shared_alias_pointer_type(typ) {
		return shared_alias_ptr
	}
	return typ
}

@[direct_array_access]
fn (g &FlatGen) struct_field_type_cached(type_name_id u32, field_name string) ?types.Type {
	mut cache := g.struct_decl_pref_cache
	cache_enabled := g.cache_struct_fields && !isnil(cache)
	mut slot := 0
	mut type_id := u32(0)
	if cache_enabled {
		cache.select_module(g.tc.cur_module)
		type_id = type_name_id
		// The complete owner/field comparison keeps sampled-key collisions harmless.
		mut hash := (type_name_id * u32(0x9e3779b9)) ^ u32(field_name.len)
		hash ^= hash >> 16
		if field_name.len > 0 {
			hash = hash * 16777619 ^ u32(field_name[0])
			hash = hash * 16777619 ^ u32(field_name[field_name.len - 1])
		}
		slot = int(hash & 255)
		if cache.type_recent_states[slot] != 0
			&& cache.type_recent_owners[slot] == type_id
			&& cache.type_recent_fields[slot] == field_name {
			if cache.type_recent_states[slot] < 0 {
				return none
			}
			return cache.type_recent_values[slot]
		}
	}
	fields := g.struct_fields_for_type(type_name_id) or { return none }
	mut field_index := -1
	mut shared_index_hit := false
	if cache_enabled && fields.len >= 32 && !isnil(g.struct_field_index_base) {
		// Checked field lists are frozen during codegen: one shared index serves
		// every worker and module context.
		if indexed := g.struct_field_index_base.by_fields[struct_field_list_key(fields)] {
			field_index = indexed[field_name] or { -1 }
			shared_index_hit = true
		}
	}
	if shared_index_hit {
	} else if cache_enabled && fields.len >= 32 {
		// The fields and module context are already memoized. Index large
		// contexts once per worker instead of rescanning them on every miss.
		if type_id !in cache.field_indices {
			mut indexed := map[string]int{}
			for i, field in fields {
				if field.name !in indexed {
					indexed[field.name] = i
				}
			}
			cache.field_indices[type_id] = indexed
		}
		field_index = cache.field_indices[type_id][field_name] or { -1 }
	} else {
		for i, field in fields {
			if field.name == field_name {
				field_index = i
				break
			}
		}
	}
	if field_index >= 0 {
		typ := fields[field_index].typ
		if cache_enabled {
			cache.type_recent_owners[slot] = type_id
			cache.type_recent_fields[slot] = field_name
			cache.type_recent_values[slot] = typ
			cache.type_recent_states[slot] = 1
		}
		return typ
	}
	if cache_enabled {
		cache.type_recent_owners[slot] = type_id
		cache.type_recent_fields[slot] = field_name
		cache.type_recent_states[slot] = -1
	}
	return none
}

fn (g &FlatGen) struct_field_c_abi_fn_ptr_type(type_name_id u32, field_name string) ?string {
	// Every answer below comes from the checker's table of C ABI callback
	// fields, which most programs leave empty.
	if g.tc.struct_field_c_abi_fns.len == 0 {
		return none
	}
	type_name := flat.source_type_name(type_name_id)
	if info := g.find_struct_decl(type_name_id) {
		if typ := g.tc.struct_field_c_abi_fn_ptr_type(info.full_name, field_name) {
			return typ
		}
	}
	if typ := g.tc.struct_field_c_abi_fn_ptr_type(type_name_id, field_name) {
		return typ
	}
	if !flat.source_type_shape(type_name_id).has(.dotted) {
		qualified_qname_id := g.tc.qualify_type_name(type_name_id)
		qname := flat.source_type_name(qualified_qname_id)
		if qname != type_name {
			if typ := g.tc.struct_field_c_abi_fn_ptr_type(qualified_qname_id, field_name) {
				return typ
			}
		}
	}
	if field_name.starts_with('@') {
		owner := cgen_unalias_unwrap_all_pointers(g.tc.parse_type(type_name_id))
		if owner is types.Struct && flat.source_type_query(owner.source_type_id()).has(.c_prefix) {
			for candidate in [field_name, field_name[1..]] {
				if typ := g.tc.struct_field_c_abi_fn_ptr_type(owner.source_type_id(), candidate) {
					return typ
				}
			}
		}
	}
	return none
}

// precompute_embedded_fields records, per struct type, only its embedded fields (those
// whose field name is the embedded type name). Most structs have none. Done once so the
// per-selector embedded-field resolution doesn't rescan (and re-c_name) every field of
// the receiver struct on every field access — a major cgen cost after #27538.
fn (mut g FlatGen) precompute_embedded_fields() {
	if g.finish_embedded_fields_lane() {
		return
	}
	for registry_type_name_id, fields in g.tc.structs {
		g.embedded_fields_by_type[registry_type_name_id] = g.embedded_fields_of(fields)
	}
}

fn (g &FlatGen) embedded_fields_of(fields []types.StructField) []types.StructField {
	mut emb := []types.StructField{}
	for field in fields {
		if g.embedded_field_type_name(field) != 0 {
			emb << field
		}
	}
	return emb
}

// embedded_fields_without_context is precompute_embedded_fields for the structs
// whose answer does not depend on the checker's current file and module, which
// a helper thread does not have. A callback field may be an embedded callback
// alias that embedded_field_type_name resolves in that context: structs with
// one get an empty list here and are returned for the caller to redo.
fn (g &FlatGen) embedded_fields_without_context() (map[u32][]types.StructField, []u32) {
	mut by_type := map[u32][]types.StructField{}
	mut deferred := []u32{}
	for registry_type_name_id, fields in g.tc.structs {
		mut needs_context := false
		for field in fields {
			if types.unwrap_pointer(field.typ) is types.FnType {
				needs_context = true
				break
			}
		}
		if needs_context {
			deferred << registry_type_name_id
			by_type[registry_type_name_id] = []types.StructField{}
		} else {
			by_type[registry_type_name_id] = g.embedded_fields_of(fields)
		}
	}
	return by_type, deferred
}

// struct_embedded_fields returns the embedded fields of a type (mirrors
// struct_fields_for_type's key resolution against the precomputed map). Returns an empty
// slice for non-embedding structs, which is the common case.
fn (g &FlatGen) struct_embedded_fields(type_name_id u32) []types.StructField {
	if emb := g.embedded_fields_by_type[type_name_id] {
		return emb
	}
	qualified_qname_id := g.tc.qualify_type_name(type_name_id)
	if emb := g.embedded_fields_by_type[qualified_qname_id] {
		return emb
	}
	if info := g.find_struct_decl(type_name_id) {
		if emb := g.embedded_fields_by_type[info.full_name] {
			return emb
		}
	}
	if flat.source_type_shape(type_name_id).has(.dotted) {
		if emb := g.embedded_fields_by_type[flat.source_type_syntax(type_name_id).unqualified()] {
			return emb
		}
	}
	return []
}

fn (g &FlatGen) struct_fields_for_type(type_name_id u32) ?[]types.StructField {
	mut cache := g.struct_decl_pref_cache
	if g.cache_struct_fields && !isnil(cache) {
		cache.select_module(g.tc.cur_module)
		type_id := type_name_id
		if cache.field_last_state != 0 && cache.field_last_name == type_id {
			if cache.field_last_state > 0 {
				return cache.field_last_value
			}
			return none
		}
		if fields := cache.field_entries[type_id] {
			cache.field_last_name = type_id
			cache.field_last_value = fields
			cache.field_last_state = 1
			return fields
		}
		if cache.field_misses[type_id] {
			cache.field_last_name = type_id
			cache.field_last_value = []types.StructField{}
			cache.field_last_state = -1
			return none
		}
		if fields := g.struct_fields_for_type_uncached(type_name_id) {
			cache.field_entries[type_id] = fields
			cache.field_last_name = type_id
			cache.field_last_value = fields
			cache.field_last_state = 1
			return fields
		}
		cache.field_misses[type_id] = true
		cache.field_last_name = type_id
		cache.field_last_value = []types.StructField{}
		cache.field_last_state = -1
		return none
	}
	return g.struct_fields_for_type_uncached(type_name_id)
}

// struct_zero_fill chooses the initializer while checking whether a struct is
// empty. A nonempty aggregate starting with an empty member needs braces with
// no positional zero. An interface or an opaque C type has no V layout to inspect.
fn (mut g FlatGen) struct_zero_fill(type_name_id u32) string {
	fields := g.struct_fields_for_type(type_name_id) or { return '0' }
	if fields.len == 0 {
		return if flat.source_type_query(type_name_id).has(.c_prefix) { '0' } else { 'E_STRUCT' }
	}
	first := unalias_type(fields[0].typ)
	if first !is types.Struct && first !is types.ArrayFixed {
		return '0'
	}
	mut seen := map[u32]bool{}
	return g.struct_fields_zero_fill(type_name_id, fields, mut seen)
}

fn (mut g FlatGen) struct_fields_zero_fill(type_name_id u32, fields []types.StructField, mut seen map[u32]bool) string {
	if seen[type_name_id] || flat.source_type_query(type_name_id).has(.c_prefix) {
		return '0'
	}
	seen[type_name_id] = true
	defer {
		seen.delete(type_name_id)
	}
	for i, field in fields {
		fill := g.field_zero_fill(field.typ, mut seen)
		if fill != 'E_STRUCT' {
			return if i == 0 { fill } else { '' }
		}
	}
	return 'E_STRUCT'
}

fn (mut g FlatGen) field_zero_fill(typ &types.Type, mut seen map[u32]bool) string {
	clean := unalias_type(typ)
	if clean is types.Struct {
		id := clean.source_type_id()
		fields := g.struct_fields_for_type(id) or { return '0' }
		return g.struct_fields_zero_fill(id, fields, mut seen)
	}
	if clean is types.ArrayFixed {
		if g.fixed_array_len_is_zero(clean) { return '' }
		return g.field_zero_fill(clean.elem_type, mut seen)
	}
	return '0'
}

fn (g &FlatGen) struct_fields_for_type_uncached(type_name_id u32) ?[]types.StructField {
	type_name := flat.source_type_name(type_name_id)
	// An interface has its own runtime fields. A main-module struct with
	// the same short name must not filter `_typ` and `_object` out of its box.
	if type_name_id in g.tc.interface_names {
		return none
	}
	if info := g.find_struct_decl(type_name_id) {
		if fields := g.tc.structs[info.full_name] {
			return fields
		}
	}
	if flat.source_type_shape(type_name_id).has(.dotted) {
		if fields := g.tc.structs[type_name_id] {
			return fields
		}
	} else {
		qualified_qname_id := g.tc.qualify_type_name(type_name_id)
		qname := flat.source_type_name(qualified_qname_id)
		if qname != type_name {
			if fields := g.tc.structs[qualified_qname_id] {
				return fields
			}
		}
	}
	if fields := g.tc.structs[type_name_id] {
		return fields
	}
	if flat.source_type_shape(type_name_id).has(.dotted) {
		if unlocked_id := g.tc.unlocked_struct_specialization(type_name_id) {
			return g.tc.structs[unlocked_id]
		}
		if fields := g.tc.structs[flat.source_type_syntax(type_name_id).unqualified()] {
			return fields
		}
	}
	return none
}

fn (g &FlatGen) embedded_field_type_name(field types.StructField) u32 {
	clean_type := types.unwrap_pointer(field.typ)
	if field.is_embed {
		unaliased_type := types.unwrap_pointer(unalias_type(field.typ))
		if unaliased_type is types.Struct {
			return unaliased_type.source_type_id()
		}
	}
	// An embedded callback alias is stored semantically as its underlying FnType,
	// whose generated name no longer matches the source field name. Recover the
	// alias name so promoted methods on the alias receive the embedded callback,
	// rather than the outer struct.
	if clean_type is types.FnType {
		embedded_name_id := flat.source_type_id(field.name)
		for candidate_id in [embedded_name_id, g.tc.qualify_type_name(embedded_name_id)] {
			if !g.tc.type_aliases.contains(candidate_id) {
				continue
			}
			alias_type := g.tc.parse_type(candidate_id)
			if alias_type is types.Alias && alias_type.base_type is types.FnType {
				return candidate_id
			}
		}
	}
	field_type_id := clean_type.source_type_id()
	if field_type_id == 0 {
		return 0
	}
	mut names := [field_type_id]
	base_name := types.generic_base_type_id(field_type_id)
	if base_name != field_type_id {
		names << base_name
	}
	field_name_id := flat.source_type_id(field.name)
	short_field := flat.source_type_syntax(field_name_id).unqualified()
	short_field_base := types.generic_base_type_id(short_field)
	for name in names {
		short_type := flat.source_type_syntax(name).unqualified()
		if field_name_id == name || short_field == short_type || short_field_base == short_type
			|| embedded_field_c_names_match(field.name, flat.source_type_name(name)) {
			return field_type_id
		}
	}
	return 0
}

fn embedded_field_c_names_match(field_name string, type_name string) bool {
	field_plain := naming.is_plain_identifier(field_name)
	type_plain := naming.is_plain_identifier(type_name)
	if field_plain && type_plain && !naming.is_reserved_word(field_name)
		&& !naming.is_reserved_word(type_name) && !naming.is_libc_collision(field_name)
		&& !naming.is_libc_collision(type_name) {
		return false
	}
	return c_name(field_name) == c_name(type_name)
}

fn (g &FlatGen) direct_struct_field_exists(type_name_id u32, field_name string) bool {
	return g.struct_field_type_cached(type_name_id, field_name) != none
}

fn (g &FlatGen) embedded_field_for_promoted_field(type_name_id u32, field_name string) ?types.StructField {
	path := g.embedded_field_path_for_promoted_field(type_name_id, field_name) or { return none }
	if path.len == 0 {
		return none
	}
	return path[0]
}

// mark_embedded_promoted_fields_set records every (transitively) promoted field of
// the embedded struct named `embed_type_name` (a qualified name like `veb.Context`,
// which resolves unambiguously) as set, so the flattened-defaults pass does not
// re-emit them after the whole embed was initialized via `Embed: value`.
fn (g &FlatGen) mark_embedded_promoted_fields_set(embed_type_name_id u32, owner_type_id u32, mut set_fields map[string]bool) {
	mut seen := map[u32]bool{}
	g.mark_embedded_promoted_fields_set_inner(embed_type_name_id, owner_type_id, mut set_fields, mut seen)
}

fn (g &FlatGen) mark_embedded_promoted_fields_set_inner(embed_type_name_id u32, owner_type_id u32, mut set_fields map[string]bool, mut seen map[u32]bool) {
	embed_type_name := flat.source_type_name(embed_type_name_id)

	if embed_type_name_id == 0 {
		return
	}
	set_fields[embed_type_name] = true
	set_fields[c_field_name(embed_type_name)] = true
	info := g.find_struct_decl(embed_type_name_id) or { return }
	if seen[info.full_name] { return }
	seen[info.full_name] = true
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind != .field_decl || field.value.len == 0 {
			continue
		}
		// A direct field on the owner with the same name shadows this promoted field:
		// it is a distinct field the embed initializer does not set, so leave it to
		// default/zero initialization instead of marking it set.
		if field.source_value_id() != field.typ && owner_type_id != 0
			&& g.struct_has_direct_named_field(owner_type_id, field.value) {
			continue
		}
		set_fields[field.value] = true
		set_fields[c_field_name(field.value)] = true
		// A nested embedded field_decl has value == typ; recurse into it, keeping the
		// original owner so its direct fields still win over deeper promoted names.
		if field.source_value_id() == field.typ {
			// A raw embedded name is relative to this declaration, not the caller.
			embedded := g.canonical_import_alias_type_in_file(field.typ, info.file)
			g.mark_embedded_promoted_fields_set_inner(embedded.source_type_id(), owner_type_id,
				mut set_fields, mut seen)
		}
	}
}

// embedded_field_for_embed_key returns the embedded struct field of `type_name`
// whose embed key (the embedded type name, e.g. `veb.Context` or its short
// `Context`) equals `key`. This is how `Outer{ EmbedType: value }` names the
// embedded field. `struct_fields_for_type` promotes/flattens embeds away, so
// resolve against the struct declaration, where an embedded field_decl has
// value == typ == the embed type name.
fn (g &FlatGen) embedded_field_for_embed_key(type_name_id u32, key string) ?types.StructField {
	info := g.find_struct_decl(type_name_id) or { return none }
	key_id := flat.source_type_id(key)
	key_short_id := flat.source_type_syntax(key_id).unqualified()
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind != .field_decl || field.value.len == 0 || field.source_value_id() != field.typ {
			continue
		}
		field_id := field.source_value_id()
		if field_id == key_id || flat.source_type_syntax(field_id).unqualified() == key_short_id {
			return types.StructField{
				name: field.value
				typ:  g.tc.parse_type(field.typ)
			}
		}
	}
	return none
}

fn (g &FlatGen) promoted_struct_init_field(type_name_id u32, field_name string) ?PromotedStructInitField {
	path := g.embedded_field_path_for_promoted_field(type_name_id, field_name) or { return none }
	if path.len == 0 {
		return none
	}
	// Pointer embeds are lowered to nested `&Inner{...}` initializers by the transformer.
	// A C designator cannot traverse pointer storage (`.Inner.value`).
	for field in path {
		if unalias_type(field.typ) is types.Pointer {
			return none
		}
	}
	owner := g.embedded_field_type_name(path[path.len - 1])
	if owner == 0 {
		return none
	}
	field_type := g.struct_field_type(owner, field_name) or {
		if flat.source_type_query(owner).has(.c_prefix) && field_name.starts_with('@') {
			g.struct_field_type(owner, field_name[1..]) or { return none }
		} else {
			return none
		}
	}
	mut parts := []string{cap: path.len + 1}
	for field in path {
		parts << c_field_name(field.name)
	}
	parts << g.init_field_c_name(owner, field_name)
	return PromotedStructInitField{
		root:       path[0].name
		root_type:  g.embedded_field_type_name(path[0])
		owner:      owner
		designator: parts.join('.')
		typ:        field_type
	}
}

fn (g &FlatGen) direct_embedded_field_for_selector(base_type types.Type, field_name string) ?types.StructField {
	type_name := g.type_lookup_name(base_type)
	if type_name == 0 {
		return none
	}
	// A direct (non-embed) field with this exact name shadows the embedded
	// struct itself: in `struct Outer { aa.Inner; Inner int }`, `o.Inner` is
	// the int field - matching the checker's resolution.
	if fields := g.struct_fields_for_type(type_name) {
		for field in fields {
			if field.name == field_name && g.embedded_field_type_name(field) == 0 {
				return none
			}
		}
	}
	// Only the embedded fields (precomputed) can match — no need to scan every field.
	for field in g.struct_embedded_fields(type_name) {
		embedded_type_id := g.embedded_field_type_name(field)
		if embedded_type_id == 0 {
			continue
		}
		embedded_type_name := flat.source_type_name(embedded_type_id)
		short_type_id := flat.source_type_syntax(embedded_type_id).unqualified()
		short_type := flat.source_type_name(short_type_id)
		// A generic embed (`veb.Middleware[Context]`) is accessed by its base name
		// (`app.Middleware`), so compare against the generic base too.
		short_base := flat.source_type_name(types.generic_base_type_id(short_type_id))
		if field_name == embedded_type_name || field_name == short_type || field_name == short_base
			|| g.cname(field_name) == g.cname(embedded_type_name) {
			return field
		}
	}
	// `type_lookup_name` can collapse a program type (`main.Context`) to its bare
	// short name, which then resolves the embed lists of a same-named imported
	// struct. Resolve against the declaration using the qualified type name so
	// `ctx.Context` (accessing the embedded `veb.Context`) finds the right field.
	qualified := types.unwrap_pointer(base_type).source_type_id()
	if qualified != 0 && qualified != type_name {
		if emb := g.embedded_field_for_embed_key(qualified, field_name) {
			return emb
		}
	}
	return none
}

fn (g &FlatGen) embedded_field_path_for_promoted_field(type_name_id u32, field_name string) ?[]types.StructField {
	if path := g.embedded_field_path_for_promoted_field_inner(type_name_id, field_name, false) {
		return path
	}
	if field_name.starts_with('@') && field_name.len > 1 {
		return g.embedded_field_path_for_promoted_field_inner(type_name_id, field_name[1..], true)
	}
	return none
}

fn (g &FlatGen) embedded_field_path_for_promoted_field_inner(type_name_id u32, field_name string, c_owner_only bool) ?[]types.StructField {
	for field in g.struct_embedded_fields(type_name_id) {
		embedded_type_name := g.embedded_field_type_name(field)
		if embedded_type_name == 0 {
			continue
		}
		if (!c_owner_only || flat.source_type_query(embedded_type_name).has(.c_prefix))
			&& g.direct_struct_field_exists(embedded_type_name, field_name) {
			return [field]
		}
		if nested := g.embedded_field_path_for_promoted_field_inner(embedded_type_name, field_name, c_owner_only) {
			mut path := [field]
			path << nested
			return path
		}
	}
	return none
}

// promoted_embedded_struct_path_for_selector resolves an embedded struct
// accessed by its short name through any number of intermediate embeds
// (including embeds from another module, whose C field name is qualified).
fn (g &FlatGen) promoted_embedded_struct_path_for_selector(base_type types.Type, short_name string) ?[]types.StructField {
	type_name := g.type_lookup_name(base_type)
	if type_name == 0 {
		return none
	}
	if g.struct_embedded_fields(type_name).len == 0 {
		// Nothing to walk: most selector bases embed no struct.
		return none
	}
	mut seen := map[u32]bool{}
	return g.promoted_embedded_struct_path(type_name, short_name, mut seen)
}

fn (g &FlatGen) promoted_embedded_struct_path(type_name u32, short_name string, mut seen map[u32]bool) ?[]types.StructField {
	if seen[type_name] {
		return none
	}
	seen[type_name] = true
	for field in g.struct_embedded_fields(type_name) {
		embedded_type_name := g.embedded_field_type_name(field)
		if embedded_type_name == 0 {
			continue
		}
		short_id := flat.source_type_syntax(embedded_type_name).unqualified()
		short_base := types.generic_base_type_id(short_id)
		embedded_name := flat.source_type_name(embedded_type_name)
		if short_name == embedded_name || short_name == flat.source_type_name(short_id)
			|| short_name == flat.source_type_name(short_base)
			|| g.cname(short_name) == g.cname(embedded_name) {
			return [field]
		}
		if nested := g.promoted_embedded_struct_path(embedded_type_name, short_name, mut seen) {
			mut path := [field]
			path << nested
			return path
		}
	}
	return none
}

fn (g &FlatGen) embedded_field_path_for_promoted_selector(base_type types.Type, field_name string) ?[]types.StructField {
	clean := types.unwrap_pointer(base_type)
	if clean !is types.Struct {
		return g.embedded_field_path_for_promoted_selector_uncached(base_type, field_name)
	}
	// For a struct base the answer depends on its name, the field and the current
	// file's imports. Most selectors have no promoted path; remember those misses
	// for the rest of the body.
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.promoted_misses.len == 0 {
		return g.embedded_field_path_for_promoted_selector_uncached(base_type, field_name)
	}
	name_id := (clean as types.Struct).name_id
	mut hash := u64(name_id) * u64(0x9e3779b1) ^ u64(field_name.len) * u64(0x85ebca6b)
	if field_name.len > 0 {
		hash ^= u64(field_name[0]) << 3 ^ u64(field_name[field_name.len - 1]) << 11
	}
	slot := int((hash >> 7) & u64(body_promoted_miss_slots - 1))
	entry := unsafe { &memo.promoted_misses[slot] }
	if entry.generation == memo.name_generation && entry.name_id == name_id
		&& entry.field == field_name {
		return none
	}
	path := g.embedded_field_path_for_promoted_selector_uncached(base_type, field_name) or {
		memo.promoted_misses[slot] = BodyPromotedMissQuery{
			name_id:    name_id
			generation: memo.name_generation
			field:      field_name
		}
		return none
	}
	return path
}

fn (g &FlatGen) embedded_field_path_for_promoted_selector_uncached(base_type types.Type, field_name string) ?[]types.StructField {
	type_name := (g.concrete_bare_struct_selector_name(base_type) or {
		g.type_lookup_name(base_type)
	})
	if type_name == 0 {
		return none
	}
	// The struct's own field always shadows a same-named promoted field of an
	// embedded struct.
	if g.direct_struct_field_exists(type_name, field_name) {
		return none
	}
	if path := g.embedded_field_path_for_promoted_field(type_name, field_name) {
		return path
	}
	return none
}

// concrete_bare_struct_selector_name recovers the declaration identity of a bare
// struct type substituted into a generic body. In an imported `fn [T](mut value T)`
// specialization, a program type can remain `Context` while c_type correctly maps
// it to `main.Context`; resolving the bare spelling in the imported module would
// instead select that module's own same-named `Context`.
fn (g &FlatGen) concrete_bare_struct_selector_name(typ &types.Type) ?u32 {
	clean := types.unwrap_pointer(typ)
	if clean !is types.Struct {
		return none
	}
	struct_type := clean as types.Struct
	if struct_type.source_type_id() == 0 || flat.source_type_shape(struct_type.source_type_id()).has(.dotted) {
		return none
	}
	module_name := g.tc.struct_modules[struct_type.source_type_id()] or { return none }
	qualified := if module_name in ['', 'main'] {
		'main.${struct_type.name()}'
	} else {
		'${module_name}.${struct_type.name()}'
	}
	// Only override lexical lookup when the semantic type's emitted C identity
	// agrees with the declaration. This keeps ordinary module-local bare types local.
	if g.struct_cname(qualified) != g.tc.c_type(types.Type(struct_type)) {
		return none
	}
	return flat.source_type_id(qualified)
}

fn (g &FlatGen) embedded_field_for_promoted_selector(base_type types.Type, field_name string) ?types.StructField {
	type_name := g.type_lookup_name(base_type)
	if type_name == 0 {
		return none
	}
	return g.embedded_field_for_promoted_field(type_name, field_name)
}

fn (g &FlatGen) type_lookup_name(typ &types.Type) u32 {
	clean_type := types.unwrap_pointer(typ)
	if clean_type is types.Alias {
		return g.struct_init_import_alias_type_name(clean_type.base_type.source_type_id())
	}
	return g.struct_init_import_alias_type_name(clean_type.source_type_id())
}

fn (g &FlatGen) struct_field_named(type_name_id u32, field_name string) ?types.StructField {
	fields := g.struct_fields_for_type(type_name_id) or { return none }
	for field in fields {
		if field.name == field_name {
			return field
		}
	}
	return none
}

// struct_has_direct_named_field reports whether `type_name` declares a real (non-embed)
// field named `field_name`. It ignores embedded field_decls (whose `value == typ`, and
// which are otherwise reachable by their short type name), so a genuine field wins over
// an embed short-name collision — `Outer{ Context: 1 }` sets the real `Context` field,
// while `struct Context { veb.Context }` (no direct field) still routes `Context:` to
// the embed.
fn (g &FlatGen) struct_has_direct_named_field(type_name_id u32, field_name string) bool {
	info := g.find_struct_decl(type_name_id) or { return false }
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind != .field_decl || field.value.len == 0 || field.value != field_name {
			continue
		}
		// An embedded field_decl carries `value == typ`; only a real field can win here.
		if field.source_value_id() == field.typ {
			continue
		}
		return true
	}
	return false
}

// struct_field_at supports struct field at handling for FlatGen.
fn (g &FlatGen) struct_field_at(type_name_id u32, index int) ?types.StructField {
	if index < 0 {
		return none
	}
	fields := g.struct_fields_for_type(type_name_id) or { return none }
	if index < fields.len {
		return fields[index]
	}
	return none
}

// struct_field_type_at supports struct field type at handling for FlatGen.
fn (g &FlatGen) struct_field_type_at(type_name_id u32, index int) ?types.Type {
	if field := g.struct_field_at(type_name_id, index) {
		return field.typ
	}
	return none
}

// gen_return_assoc emits return assoc output for c.
fn (mut g FlatGen) gen_return_assoc(node flat.Node) {
	tmp := g.tmp_name()
	g.gen_assoc_return_tmp(node, tmp)
	g.writeln('return ${tmp};')
}

fn (mut g FlatGen) gen_assoc_return_tmp(node flat.Node, tmp string) {
	target_name := g.assoc_target_type_name(node)
	g.gen_assoc_tmp_decl(node, tmp)
	g.writeln('')
	for i in 1 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.children_count > 0 {
			g.write('${tmp}.${g.cname(field.value)} = ')
			if ftyp := g.struct_field_type(target_name, field.value) {
				g.gen_struct_field_expr_for_field(g.a.child(field, 0), target_name, field.value, ftyp)
			} else {
				g.gen_expr(g.a.child(field, 0))
			}
			g.writeln(';')
		}
	}
}

// gen_assoc_expr emits assoc expr output for c.
fn (mut g FlatGen) gen_assoc_expr(node flat.Node) {
	tmp := g.tmp_name()
	target_name := g.assoc_target_type_name(node)
	g.write('({')
	g.gen_assoc_tmp_decl(node, tmp)
	for i in 1 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.children_count > 0 {
			g.write(' ${tmp}.${g.cname(field.value)} = ')
			if ftyp := g.struct_field_type(target_name, field.value) {
				g.gen_struct_field_expr_for_field(g.a.child(field, 0), target_name, field.value, ftyp)
			} else {
				g.gen_expr(g.a.child(field, 0))
			}
			g.write(';')
		}
	}
	g.write(' ${tmp};})')
}

// gen_heap_assoc_expr emits heap assoc expr output for c.
fn (mut g FlatGen) gen_heap_assoc_expr(node flat.Node) {
	target_name := g.assoc_target_type_name(node)
	target_type := g.tc.parse_type(target_name)
	ct := g.tc.c_type(target_type)
	tmp := g.tmp_name()
	g.write('({')
	g.gen_assoc_tmp_decl(node, tmp)
	for i in 1 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.children_count > 0 {
			g.write(' ${tmp}.${g.cname(field.value)} = ')
			if ftyp := g.struct_field_type(target_name, field.value) {
				g.gen_struct_field_expr_for_field(g.a.child(field, 0), target_name, field.value, ftyp)
			} else {
				g.gen_expr(g.a.child(field, 0))
			}
			g.write(';')
		}
	}
	mut seen_aligned := map[u32]bool{}
	if align := g.heap_assoc_struct_alignment(node, target_type, target_name, ct) {
		align_ct := g.struct_decl_alignment_c_type(target_name, ct)
		align_arg := struct_decl_alignment_memdup_arg(align, align_ct)
		g.write(' (${ct}*)v_aligned_memdup(&${tmp}, sizeof(${ct}), ${align_arg});})')
	} else if g.tc.requires_aligned_allocation(types.unwrap_pointer(target_type)) || g.global_fixed_array_type_has_aligned_struct(types.unwrap_pointer(target_type), mut seen_aligned) {
		g.write(' (${ct}*)v_aligned_memdup(&${tmp}, sizeof(${ct}), V_ALIGNOF(${ct}));})')
	} else {
		g.write(' (${ct}*)memdup(&${tmp}, sizeof(${ct}));})')
	}
}

fn (g &FlatGen) heap_assoc_struct_alignment(node flat.Node, target_type types.Type, target_name_id u32, ct string) ?StructDeclAlignment {
	mut names := []u32{}
	for name in [node.source_value_id(), node.typ, target_name_id,
		types.unwrap_pointer(target_type).source_type_id(),
		default_init_unalias_type(types.unwrap_pointer(target_type)).source_type_id(),
		flat.source_type_id(ct)] {
		if name != 0 && name !in names { names << name }
	}
	if node.children_count > 0 {
		source_type := default_init_unalias_type(types.unwrap_pointer(g.usable_expr_type(g.a.child(&node, 0))))
		source_name := source_type.source_type_id()
		if source_name != 0 && source_name !in names { names << source_name }
	}
	for name in names {
		if align := g.struct_decl_alignment_for_name(name) { return align }
	}
	return none
}

fn (mut g FlatGen) gen_assoc_tmp_decl(node flat.Node, tmp string) {
	target_name := g.assoc_target_type_name(node)
	ct := g.tc.c_type(g.tc.parse_type(target_name))
	if g.gen_assoc_tmp_decl_by_fields(node, tmp, ct) {
		return
	}
	g.write('${ct} ${tmp} = ')
	g.gen_expr(g.a.child(&node, 0))
	g.write(';')
}

fn (mut g FlatGen) gen_assoc_tmp_decl_by_fields(node flat.Node, tmp string, ct string) bool {
	if node.children_count == 0 {
		return false
	}
	target_name := g.assoc_target_type_name(node)
	target_type := unalias_type(g.tc.parse_type(target_name))
	source_type :=
		unalias_type(types.unwrap_pointer(g.usable_expr_type(g.a.child(&node, 0))))
	if target_type !is types.Struct || source_type !is types.Struct {
		return false
	}
	target_struct := target_type as types.Struct
	source_struct := source_type as types.Struct
	if target_struct.source_type_id() == source_struct.source_type_id() {
		return false
	}
	target_fields := g.struct_fields_for_type(target_struct.source_type_id()) or { return false }
	source_fields := g.struct_fields_for_type(source_struct.source_type_id()) or { return false }
	mut source_by_name := map[string]types.StructField{}
	for field in source_fields {
		source_by_name[field.name] = field
	}
	mut copied := []types.StructField{}
	for field in target_fields {
		source_field := source_by_name[field.name] or { continue }
		if g.type_names_match(field.typ, source_field.typ)
			|| g.tc.c_type(field.typ) == g.tc.c_type(source_field.typ) {
			copied << field
		}
	}
	if copied.len == 0 {
		g.write('(void)(')
		g.gen_expr(g.a.child(&node, 0))
		g.write('); ${ct} ${tmp} = (${ct}){0};')
		return true
	}
	source_ct := g.tc.c_type(source_type)
	source_tmp := g.tmp_name()
	g.write('${source_ct} ${source_tmp} = ')
	g.gen_expr(g.a.child(&node, 0))
	g.write('; ${ct} ${tmp} = (${ct}){')
	for i, field in copied {
		if i > 0 {
			g.write(', ')
		}
		cfield := c_field_name(field.name)
		g.write('.${cfield} = ${source_tmp}.${cfield}')
	}
	g.write('};')
	return true
}

fn (g &FlatGen) assoc_target_type_name(node flat.Node) u32 {
	candidates := [node.typ, node.source_value_id()]
	for contextual_type in [g.expected_expr_type, g.cur_fn_ret] {
		contextual_owner := types.unwrap_pointer(contextual_type)
		contextual_name_id := contextual_owner.source_type_id()
		if flat.source_type_shape(contextual_name_id).has(.dotted) && g.assoc_type_is_usable(contextual_type) {
			contextual_short_id := flat.source_type_syntax(contextual_name_id).unqualified()
			for candidate_id in candidates {
				if candidate_id != 0 && flat.source_type_syntax(candidate_id).unqualified() == contextual_short_id {
					return contextual_name_id
				}
			}
		}
	}
	if node.children_count > 0 {
		base_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(&node, 0)))
		base_name_id := base_type.source_type_id()
		for candidate_id in candidates {
			if flat.source_type_shape(base_name_id).has(.dotted) && candidate_id != 0
				&& flat.source_type_syntax(candidate_id).unqualified() == flat.source_type_syntax(base_name_id).unqualified()
				&& g.assoc_type_is_usable(base_type) {
				return base_name_id
			}
		}
	}
	for candidate_id in candidates {
		if g.assoc_type_name_is_usable(candidate_id) { return candidate_id }
	}
	if node.children_count > 0 {
		base_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(&node, 0)))
		if g.assoc_type_is_usable(base_type) { return base_type.source_type_id() }
	}
	if g.assoc_type_is_usable(g.expected_expr_type) { return g.expected_expr_type.source_type_id() }
	if g.assoc_type_is_usable(g.cur_fn_ret) { return g.cur_fn_ret.source_type_id() }
	return if node.typ != 0 { node.typ } else { node.source_value_id() }
}

fn (g &FlatGen) assoc_type_name_is_usable(name_id u32) bool {
	if name_id == 0 {
		return false
	}
	return g.assoc_type_is_usable(g.tc.parse_type(name_id))
}

fn (g &FlatGen) assoc_type_is_usable(typ &types.Type) bool {
	if typ is types.Void || typ is types.Unknown {
		return false
	}
	if _ := fn_type_from(typ) {
		return false
	}
	clean_type := unalias_type(types.unwrap_pointer(typ))
	if clean_type is types.Struct {
		if _ := g.struct_fields_for_type(clean_type.source_type_id()) {
			return true
		}
	}
	return false
}

// gen_map_init emits map init output for c.
fn (mut g FlatGen) gen_map_init(id flat.NodeId, node flat.Node) {
	if g.expected_expr_type is types.Map {
		g.gen_map_init_for_type(node, g.refined_map_init_type(node, g.expected_expr_type))
		return
	}
	if node.source_value_id() != 0 {
		map_type := g.tc.parse_type(node.source_value_id())
		if map_type is types.Map {
			g.gen_map_init_for_type(node, g.refined_map_init_type(node, map_type))
			return
		}
	}
	if node.typ != 0 {
		map_type := g.parse_node_type(&node)
		if map_type is types.Map {
			g.gen_map_init_for_type(node, g.refined_map_init_type(node, map_type))
			return
		}
	}
	resolved_type := g.tc.resolve_type(id)
	if resolved_type is types.Map {
		g.gen_map_init_for_type(node, g.refined_map_init_type(node, resolved_type))
		return
	}
	g.write('new_map(sizeof(int), sizeof(int), 0, 0, 0, 0)')
}

fn (mut g FlatGen) refined_map_init_type(node flat.Node, map_type types.Map) types.Map {
	if node.children_count < 2 {
		return map_type
	}
	value_id := g.a.child(&node, 1)
	if map_fixed := array_fixed_type(map_type.value_type) {
		if _ := g.fixed_array_map_init_value_type(value_id) {
			return map_type
		}
		value_type := g.usable_expr_type(value_id)
		if g.tc.c_type(value_type) == g.tc.c_type(map_fixed.elem_type) {
			return types.Map{
				key_type:   map_type.key_type
				value_type: map_fixed.elem_type
			}
		}
		return map_type
	}
	value_type := if fixed_value := g.fixed_array_map_init_value_type(value_id) {
		types.Type(fixed_value)
	} else {
		*g.usable_expr_type(value_id)
	}
	if fixed := array_fixed_type(value_type) {
		value_elem_ct := g.tc.c_type(map_type.value_type)
		fixed_elem_ct := g.tc.c_type(fixed.elem_type)
		if value_elem_ct == fixed_elem_ct || value_elem_ct in ['map', 'Map']
			|| map_type.value_type is types.Unknown {
			return types.Map{
				key_type:   map_type.key_type
				value_type: types.new_type_reference(types.Type(value_type))
			}
		}
	}
	return map_type
}

fn (mut g FlatGen) fixed_array_map_init_value_type(id flat.NodeId) ?types.ArrayFixed {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .postfix && node.op == .not && node.children_count > 0 {
		child_id := g.a.child(&node, 0)
		child := g.a.nodes[int(child_id)]
		if child.kind == .array_literal {
			elem_type := if child.children_count > 0 {
				g.usable_expr_type(g.a.child(&child, 0))
			} else {
				g.tc.parse_type(flat.source_type_id('int'))
			}
			return types.ArrayFixed{
				elem_type: elem_type
				len:       child.children_count
			}
		}
	}
	if node.kind == .array_literal {
		elem_type := if node.children_count > 0 {
			g.usable_expr_type(g.a.child(&node, 0))
		} else {
			g.tc.parse_type(flat.source_type_id('int'))
		}
		return types.ArrayFixed{
			elem_type: elem_type
			len:       node.children_count
		}
	}
	if fixed := array_fixed_type(g.usable_expr_type(id)) {
		return fixed
	}
	return none
}

fn (mut g FlatGen) gen_map_init_for_type(node flat.Node, map_type types.Map) {
	if node.children_count < 2 {
		g.write_new_map(map_type.key_type, map_type.value_type)
		return
	}
	tmp := g.tmp_name()
	c_key := g.map_key_temp_c_type(map_type.key_type)
	c_val := g.value_c_type(map_type.value_type)
	g.write('({ map ${tmp} = ')
	g.write_new_map(map_type.key_type, map_type.value_type)
	g.write(';')
	for i := 0; i + 1 < node.children_count; i += 2 {
		g.write(' map__set(&${tmp}, &(${c_key}[]){')
		g.gen_expr_with_expected_type(g.a.child(&node, i), map_type.key_type)
		g.write('}, &(${c_val}[]){')
		g.gen_expr_with_expected_type(g.a.child(&node, i + 1), map_type.value_type)
		g.write('});')
	}
	g.write(' ${tmp}; })')
}

// write_new_map writes new map output for c.
fn (mut g FlatGen) write_new_map(key_type types.Type, value_type types.Type) {
	c_key := g.map_key_sizeof_target(key_type)
	c_val := g.value_sizeof_target(value_type)
	callbacks := g.map_callback_args(key_type)
	args := 'sizeof(${c_key}), sizeof(${c_val}), ${callbacks}'
	if g.tc.requires_aligned_allocation(key_type) || g.tc.requires_aligned_allocation(value_type) {
		g.write('new_map_aligned(${args}, V_ALIGNOF(${c_key}), V_ALIGNOF(${c_val}))')
		return
	}
	g.write('new_map(${args})')
}

fn (mut g FlatGen) map_key_sizeof_target(key_type types.Type) string {
	if key_type is types.Enum {
		return g.enum_storage_c_type(key_type)
	}
	return g.value_sizeof_target(key_type)
}

fn (mut g FlatGen) map_key_temp_c_type(key_type types.Type) string {
	if key_type is types.Enum {
		return g.enum_storage_c_type(key_type)
	}
	return g.value_c_type(key_type)
}

// map_callback_args emits the hash, equality, clone and free arguments in runtime order.
fn (g &FlatGen) map_callback_args(key_type types.Type) string {
	// Aliases have the same key representation and callbacks as their base type.
	clean_key := unalias_type(key_type)
	if clean_key is types.Primitive && types.is_custom_integer(clean_key) {
		base := 'vbi_key_${clean_key.size}'
		return '${base}_hash, ${base}_eq, ${base}_clone, map_free_nop'
	}
	if clean_key is types.String {
		return '__internal_symbol_ms()'
	}
	if clean_key is types.ArrayFixed {
		base := '${g.tc.c_type(clean_key)}_map_key'
		return '${base}_hash, ${base}_eq, ${base}_clone, ${base}_free'
	}
	c_key := if clean_key is types.Enum {
		g.enum_storage_c_type(clean_key)
	} else {
		g.tc.c_type(clean_key)
	}
	size_suffix := if g.portable_int() && map_key_has_pointer_width(clean_key, c_key) {
		// Portable C picks the callbacks of the C compiler's pointer width.
		pointer_width_suffix
	} else {
		map_integer_callback_size_suffix(clean_key, c_key, g.target.pointer_bits)
	}

	return '__internal_symbol_mi(${size_suffix})'
}

// pointer_width_suffix names the runtime helpers for values as wide as a pointer in
// portable C: the map callbacks for such keys (`map_hash_int_w`, ...) and the atomic
// helpers for `int` (`atomic_fetch_add_w`, ...). The generated C defines them as the
// 4 or 8 byte helpers of the C compiler's target.
const pointer_width_suffix = 'w'

// map_key_has_pointer_width reports whether map keys of this type are as wide as a
// pointer: V's `int`, `isize`, `uint` and pointers.
fn map_key_has_pointer_width(key_type &types.Type, c_key string) bool {
	return c_key == types.portable_int_c_type || key_type is types.Pointer
		|| key_type is types.ISize || key_type is types.USize
}

fn map_integer_callback_size_suffix(key_type &types.Type, c_key string, pointer_bits int) string {
	if c_key in ['u8', 'i8', 'bool', 'char'] {
		return '1'
	}
	if c_key in ['u16', 'i16'] {
		return '2'
	}
	if key_type is types.Pointer || key_type is types.ISize || key_type is types.USize {
		return if pointer_bits == 32 { '4' } else { '8' }
	}
	if c_key in ['i64', 'u64', 'f64', 'double'] || c_key.starts_with('arc__Arc_') {
		return '8'
	}
	if c_key in ['i128', 'u128'] {
		// A 128-bit key needs callbacks that use all sixteen bytes.
		return '16'
	}
	return '4'
}

fn (mut g FlatGen) precompute_fixed_array_map_key_types() {
	metadata_nodes := g.type_metadata_nodes()
	for metadata_pos in 0 .. metadata_nodes.len {
		// `metadata_pos` is in range; read the id without a bounds check.
		node_idx := unsafe { metadata_nodes[metadata_pos] }
		// Metadata ids index the AST; borrow the node instead of copying it.
		node := g.a.node(flat.NodeId(node_idx))
		if node.kind != .call || node.children_count < 3 {
			continue
		}
		callee := g.a.child_node(node, 0)
		key_size := g.a.child_node(node, 1)
		if callee.kind != .ident || callee.value != 'new_map' || key_size.kind != .sizeof_expr
			|| key_size.source_value_id() == 0 {
			continue
		}
		g.register_fixed_array_map_key_type(g.tc.parse_type(key_size.source_value_id()))
	}
	// Omitted struct fields synthesize new_map during lowering, without a
	// corresponding new_map AST node. Discover concrete map fields here so
	// the parallel declaration worker has their callbacks before it emits C.
	for _, fields in g.tc.structs {
		for field in fields {
			if field.typ !is types.Map && field.typ !is types.Alias {
				continue
			}
			clean := unalias_type(field.typ)
			if clean is types.Map {
				key := unalias_type(clean.key_type)
				if key is types.ArrayFixed && !g.type_contains_generic_placeholder(key) {
					g.register_fixed_array_map_key_type(key)
				}
			}
		}
	}
}

fn (mut g FlatGen) register_fixed_array_map_key_type(typ types.Type) {
	clean := unalias_type(typ)
	if clean !is types.ArrayFixed {
		return
	}
	fixed := clean as types.ArrayFixed
	name := g.tc.c_type(types.Type(fixed))
	if name in g.fixed_array_map_key_types {
		return
	}
	g.fixed_array_map_key_types[name] = fixed
	g.register_fixed_array_map_key_type(fixed.elem_type)
}

fn (mut g FlatGen) fixed_array_map_key_forward_decls() {
	for name, _ in g.fixed_array_map_key_types {
		base := '${name}_map_key'
		if g.cached_support_identifiers['${base}_hash'] {
			continue
		}
		g.writeln('static u64 ${base}_hash(void* pkey);')
		g.writeln('static bool ${base}_eq(void* a, void* b);')
		g.writeln('static void ${base}_clone(void* dest, void* pkey);')
		g.writeln('static void ${base}_free(void* pkey);')
	}
	if g.fixed_array_map_key_types.len > 0 {
		g.writeln('')
	}
}

fn (mut g FlatGen) fixed_array_map_key_definitions() {
	for name, info in g.fixed_array_map_key_types {
		length := g.tc.fixed_array_len_value(info) or { info.len }
		base := '${name}_map_key'
		if g.cached_support_identifiers['${base}_hash'] {
			continue
		}
		g.writeln('static u64 ${base}_hash(void* pkey) {')
		g.writeln('\t${name}* key = (${name}*)pkey;')
		g.writeln('\tu64 hash = 0;')
		g.writeln('\tfor (int i = 0; i < ${length}; ++i) {')
		g.writeln('\t\thash = wyhash64(hash, ${g.fixed_array_map_key_hash_expr(info.elem_type, '(*key)[i]')});')
		g.writeln('\t}')
		g.writeln('\treturn hash;')
		g.writeln('}')
		g.writeln('static bool ${base}_eq(void* a, void* b) {')
		g.writeln('\t${name}* left = (${name}*)a;')
		g.writeln('\t${name}* right = (${name}*)b;')
		g.writeln('\tfor (int i = 0; i < ${length}; ++i) {')
		g.writeln('\t\tif (!(${g.fixed_array_map_key_eq_expr(info.elem_type, '(*left)[i]', '(*right)[i]')})) return false;')
		g.writeln('\t}')
		g.writeln('\treturn true;')
		g.writeln('}')
		g.writeln('static void ${base}_clone(void* dest, void* pkey) {')
		g.writeln('\t${name}* out = (${name}*)dest;')
		g.writeln('\t${name}* source = (${name}*)pkey;')
		g.writeln('\tfor (int i = 0; i < ${length}; ++i) {')
		g.writeln('\t\t${g.fixed_array_map_key_clone_stmt(info.elem_type, '(*out)[i]', '(*source)[i]')}')
		g.writeln('\t}')
		g.writeln('}')
		g.writeln('static void ${base}_free(void* pkey) {')
		g.writeln('\t${name}* key = (${name}*)pkey;')
		g.writeln('\tfor (int i = 0; i < ${length}; ++i) {')
		if stmt := g.fixed_array_map_key_free_stmt(info.elem_type, '(*key)[i]') {
			g.writeln('\t\t${stmt}')
		}
		g.writeln('\t}')
		g.writeln('}')
		g.writeln('')
	}
}

fn (g &FlatGen) fixed_array_map_key_hash_expr(typ &types.Type, expr string) string {
	clean := unalias_type(typ)
	if clean is types.String {
		return 'map_hash_string(&${expr})'
	}
	if clean is types.ArrayFixed {
		return '${g.tc.c_type(clean)}_map_key_hash(&${expr})'
	}
	return 'wyhash((const void*)(&${expr}), sizeof(${g.tc.c_type(clean)}), 0, _wyp)'
}

fn (g &FlatGen) fixed_array_map_key_eq_expr(typ &types.Type, left string, right string) string {
	clean := unalias_type(typ)
	if clean is types.String {
		return 'fast_string_eq(${left}, ${right})'
	}
	if clean is types.ArrayFixed {
		return '${g.tc.c_type(clean)}_map_key_eq(&${left}, &${right})'
	}
	return 'memcmp(&${left}, &${right}, sizeof(${g.tc.c_type(clean)})) == 0'
}

fn (g &FlatGen) fixed_array_map_key_clone_stmt(typ &types.Type, dest string, source string) string {
	clean := unalias_type(typ)
	if clean is types.String {
		return 'map_clone_string(&${dest}, &${source});'
	}
	if clean is types.ArrayFixed {
		return '${g.tc.c_type(clean)}_map_key_clone(&${dest}, &${source});'
	}
	return 'memcpy(&${dest}, &${source}, sizeof(${g.tc.c_type(clean)}));'
}

fn (g &FlatGen) fixed_array_map_key_free_stmt(typ &types.Type, expr string) ?string {
	clean := unalias_type(typ)
	if clean is types.String {
		return 'map_free_string(&${expr});'
	}
	if clean is types.ArrayFixed {
		return '${g.tc.c_type(clean)}_map_key_free(&${expr});'
	}
	return none
}

// skip_builtin_struct supports skip builtin struct handling for FlatGen.
fn (g &FlatGen) skip_builtin_struct(name string) bool {
	if g.inlined_c_structs[name] {
		return true
	}
	if name.starts_with('C.builtin__closure__') {
		// This C view resolves to a V runtime type, whose complete layout owns it.
		if closure_id := flat.source_type_existing_id(g.tc.closure_runtime_name('closure.${name['C.builtin__closure__'.len..]}')) {
			if closure_id in g.tc.structs { return true }
		}
	}
	if name.starts_with('C.') {
		// Match V1: `@[typedef]` C structs name types supplied by native code and
		// must never get a synthesized V-owned declaration or body.
		if name_id := flat.source_type_existing_id(name) {
			if name_id in g.tc.c_typedef_structs { return true }
		}
		if g.cache_native_c_symbols[name[2..]] {
			return true
		}
		if g.inlined_c_typedef_names[name[2..]] {
			return true
		}
		if name_id := flat.source_type_existing_id(name) {
			if info := g.struct_decl_infos[name_id] {
				source_file := info.c_source_file()
				// Headerless vlib bindings supply their own complete C layouts.
				// Keep externally supplied types opaque when headers own their definitions.
				// A c_struct_header_guards type is V's to lay out: the generated C includes its
				// header only where the program does, and the guard defers to the header then --
				// unless the program's C can follow the type block, where the guard cannot see a
				// header it includes; such a program keeps this rule (can_emit_c_after_types).
				if !(name in c_struct_header_guards && !g.can_emit_c_after_types())
					&& (source_file.ends_with('.c.v') || c_source_looks_header_backed(source_file))
					&& (g.c_directives_use_system_libc() || !g.c_source_file_is_in_vlib(source_file)) {
					return true
				}
			}
		}
	}
	resolved_name := g.struct_cname(name).trim_string_left('struct ').trim_string_left('union ')
	if resolved_name == 'mach_timebase_info_data_t' {
		return true
	}
	if g.inlined_c_structs[resolved_name] {
		return true
	}
	if name.starts_with('C.') && g.inlined_c_structs[name[2..]] {
		return true
	}
	if name.starts_with('C.') {
		for iface_name_id in g.interfaces.keys() {
			if g.cname(flat.source_type_name(iface_name_id)) == resolved_name {
				return true
			}
		}
		// Native poll headers already define pollfd when a C include selects the SDK.
		// Keep application-owned layouts in truly headerless generated C.
		if name == 'C.pollfd' && g.c_directives_use_system_libc()
			&& g.target.os in ['linux', 'android', 'termux', 'macos', 'ios', 'freebsd', 'openbsd',
				'dragonfly'] {
			return true
		}
		if name == 'C.itimerspec' && g.target.os in ['linux', 'android', 'termux']
			&& (g.target_libc_headers || g.c_directives_use_system_libc()) {
			return true
		}
		if name[2..] in c_system_header_struct_names && g.c_directives_use_system_libc() {
			return true
		}
	}
	if g.cache_split {
		system_name := if name.starts_with('C.') { name[2..] } else { name }
		if system_name in c_cache_system_header_struct_names {
			return true
		}
		// Non-Windows bindings declare this checker-only compatibility stub.
		// Cached SDK prefixes already own stat storage and its field macros.
		// Windows and custom-libc units still need their binding's real layout.
		if name == 'C.__stat64' && g.target.os != 'windows' && !g.target_libc_headers {
			return true
		}
	}
	return name in c_preamble_defined_structs || g.cocoa_nsfont_class(name)
}

const c_system_header_struct_names = {
	'__stat64':  true
	'sigaction': true
}

// c_struct_header_guards names C structs that V lays out itself although a header the program
// may include also defines them: skip_builtin_struct does not leave them opaque as header-backed
// `.c.v` bindings, and the body is emitted inside `#ifndef <guard>`, so the preprocessor keeps
// V's layout exactly when nothing earlier in the translation unit included that header --
// whichever directive, condition or nested header did it.
const c_struct_header_guards = {
	// gc.h: the generated C never includes it, but a program or module may (vlib/fontstash), and
	// so do the runtime helpers embedded in object-file output.
	'C.GC_stack_base': 'GC_H'
}

const c_preamble_defined_structs = {
	'C.DIR':                        true
	'C.FILE':                       true
	'C.CONDITION_VARIABLE':         true
	'C.IError':                     true
	'C.SRWLOCK':                    true
	'C.addrinfo':                   true
	'C.atomic_uintptr_t':           true
	'C.dirent':                     true
	'C.utimbuf':                    true
	'C.epoll_data':                 true
	'C.epoll_data_t':               true
	'C.epoll_event':                true
	'C.Event':                      true
	'C.fd_set':                     true
	'C.CHAR_INFO':                  true
	'C.CONSOLE_SCREEN_BUFFER_INFO': true
	'C.COORD':                      true
	'C.FOCUS_EVENT_RECORD':         true
	'C.INPUT_RECORD':               true
	'C.KEY_EVENT_RECORD':           true
	'C.kevent':                     true
	'C.MENU_EVENT_RECORD':          true
	'C.MOUSE_EVENT_RECORD':         true
	'C.host_t':                     true
	'C.pthread_t':                  true
	'C.pthread_cond_t':             true
	'C.pthread_condattr_t':         true
	'C.pthread_attr_t':             true
	'C.pthread_mutex_t':            true
	'C.pthread_rwlock_t':           true
	'C.pthread_rwlockattr_t':       true
	'C.rusage':                     true
	'C.sem_t':                      true
	'C.SECURITY_ATTRIBUTES':        true
	'C.sigaction':                  true
	'C.sigset_t':                   true
	'C.SMALL_RECT':                 true
	'C.OVERLAPPED':                 true
	'C.sockaddr':                   true
	'C.sockaddr_in':                true
	'C.sockaddr_in6':               true
	'C.sockaddr_un':                true
	'C.stat':                       true
	'C.statvfs':                    true
	'C.task_basic_info':            true
	'C.task_t':                     true
	'C.termios':                    true
	'C.timeval':                    true
	'C.timespec':                   true
	'C.tm':                         true
	'C.uChar':                      true
	'C.utsname':                    true
	'C.va_list':                    true
	'C.vm_size_t':                  true
	'C.vm_statistics64_data_t':     true
	'C.wchar_t':                    true
	'C.WINDOW_BUFFER_SIZE_RECORD':  true
	'C.winsize':                    true
}

fn c_struct_needs_typedef(name string) bool {
	if !name.starts_with('C.') {
		return true
	}
	raw := name[2..]
	if raw.starts_with('_')
		|| (raw.len > 0 && raw[0] >= `a` && raw[0] <= `z` && !raw.ends_with('_t')) {
		return false
	}
	return true
}

fn (g &FlatGen) struct_cname(name string) string {
	name_id := flat.source_type_id(name)
	if !isnil(g.struct_cname_cache) {
		mut cache := g.struct_cname_cache
		if cached := cache.get_id(name_id) {
			return flat.source_type_name(cached)
		}
	}
	result := g.tc.c_type(types.Type(types.Struct{
		name_id: name_id
	}))
	if !isnil(g.struct_cname_cache) {
		mut cache := g.struct_cname_cache
		cache.put_id(name_id, flat.source_type_id(result))
	}
	return result
}

fn (g &FlatGen) cached_support_has_c_type(c_name string) bool {
	if g.cached_support_identifiers[c_name] {
		return true
	}
	for prefix in ['struct ', 'union '] {
		if c_name.starts_with(prefix) {
			return g.cached_support_identifiers[c_name[prefix.len..]]
		}
	}
	return false
}

fn c_source_looks_header_backed(path string) bool {
	source := os.read_file(path) or { return false }
	for line in source.split_into_lines() {
		trimmed := line.trim_space()
		if trimmed.len == 0 || trimmed.starts_with('//') {
			continue
		}
		if trimmed.starts_with('#include') {
			return true
		}
		if trimmed.starts_with('#insert') {
			lower_trimmed := trimmed.to_lower()
			if lower_trimmed.contains('.h"') || lower_trimmed.contains(".h'")
				|| lower_trimmed.contains('.h ') || lower_trimmed.contains('.hpp')
				|| lower_trimmed.ends_with('.h') {
				return true
			}
		}
	}
	return false
}

fn (info &StructDeclInfo) c_source_file() string {
	return if info.original_file.len > 0 { info.original_file } else { info.file }
}

fn (g &FlatGen) struct_decl_head(name string) string {
	cn := g.struct_cname(name)
	if cn.starts_with('struct ') || cn.starts_with('union ') {
		return cn
	}
	tag := if flat.source_type_id(name) in g.tc.unions { 'union' } else { 'struct' }
	return '${tag} ${cn}'
}

fn (g &FlatGen) struct_decl_value_dependency_c_type(typ &types.Type) string {
	match typ {
		types.Pointer {
			return ''
		}
		types.ArrayFixed {
			return g.struct_decl_value_dependency_c_type(typ.elem_type)
		}
		types.OptionType {
			return g.struct_decl_value_dependency_c_type(typ.base_type)
		}
		types.ResultType {
			return g.struct_decl_value_dependency_c_type(typ.base_type)
		}
		types.Alias {
			return g.struct_decl_value_dependency_c_type(typ.base_type)
		}
		else {
			return g.tc.c_type(typ)
		}
	}
}

// emit_interface_struct emits emit interface struct output for c.
fn (mut g FlatGen) emit_interface_struct(name_id u32) {
	name := flat.source_type_name(name_id)
	iface_fields := g.interface_cached_fields(name_id)
	g.emit_struct_option_typedefs(iface_fields)
	cn := g.cname(name)
	g.writeln('struct ${cn} {')
	// Keep the common interface payload in the first word. `_object` either owns
	// a boxed concrete value or borrows a concrete pointer.
	g.writeln('\tvoid* _object;')
	// The tag and ownership flag share the second pointer-sized word. The
	// pointer member fixes the union's size and alignment on every target.
	g.writeln('\tunion {')
	g.writeln('\t\tvoid* _interface_meta;')
	g.writeln('\t\tstruct {')
	g.writeln('\t\t\tu32 _typ : 31;')
	g.writeln('\t\t\tu32 _object_is_boxed : 1;')
	g.writeln('\t\t};')
	g.writeln('\t};')
	for field in iface_fields {
		mut ct := if field.typ is types.OptionType || field.typ is types.ResultType {
			g.optional_type_name(field.typ)
		} else if slot_type := g.sum_slot_aware_field_type(field.typ) {
			slot_type
		} else {
			g.tc.c_type(field.typ)
		}
		if ct.starts_with('fn_ptr:') {
			ct = g.resolve_fn_ptr_type(ct)
		}
		g.writeln('\t${ct} ${g.cname(field.name)};')
	}
	g.writeln('};')
	g.writeln('')
}

fn (g &FlatGen) interface_cached_fields(name_id u32) []types.StructField {
	mut fields := []types.StructField{}
	for field in g.tc.interface_field_list(name_id) {
		if !interface_field_type_contains_self_by_value(field.typ, name_id) {
			fields << field
		}
	}
	return fields
}

fn interface_field_type_contains_self_by_value(typ &types.Type, name_id u32) bool {
	match typ {
		types.Interface {
			return typ.source_type_id() == name_id
		}
		types.OptionType {
			return interface_field_type_contains_self_by_value(typ.base_type, name_id)
		}
		types.ResultType {
			return interface_field_type_contains_self_by_value(typ.base_type, name_id)
		}
		types.Alias {
			return interface_field_type_contains_self_by_value(typ.base_type, name_id)
		}
		types.ArrayFixed {
			return interface_field_type_contains_self_by_value(typ.elem_type, name_id)
		}
		else {
			return false
		}
	}
}

// struct_decls supports struct decls handling for FlatGen.
fn (mut g FlatGen) struct_decls() {
	// Fixed-array typedefs whose element is a struct are emitted interleaved with the
	// structs below (right after the element struct is defined), so struct fields that
	// reference them resolve. Primitive-element ones were already emitted earlier.
	fixed_array_needed := g.collect_fixed_array_typedefs_needed()
	mut fixed_array_pending := g.pending_fixed_array_typedefs(fixed_array_needed)
	incremental_support_only := g.program_body_only && g.cached_support_identifiers.len > 0
	struct_names := g.c_struct_decl_names().filter(!incremental_support_only
		|| !g.cached_support_has_c_type(g.struct_cname(it)))
	mut sum_names := g.c_sum_decl_names().filter(!incremental_support_only
		|| !g.cached_support_has_c_type(g.cname(it)))
	mut interface_names := g.interfaces.keys().filter(!g.interface_name_is_specialized(it)
		&& (!incremental_support_only || !g.cached_support_has_c_type(g.cname(flat.source_type_name(it)))))
	interface_names.sort_with_compare(compare_interface_source_type_ids)
	if !g.c_anon_members_ready {
		// Only the program-body-only path gets here without type_forward_decls().
		g.collect_c_anon_members(g.c_struct_decl_names())
	}
	for name in struct_names {
		if g.skip_builtin_struct(name) {
			continue
		}
		if g.c_anon_members.len > 0 && flat.source_type_id(name) in g.c_anon_members {
			continue
		}
		if !c_struct_needs_typedef(name) && flat.source_type_id(name) !in g.tc.c_typedef_structs {
			continue
		}
		tag := if flat.source_type_id(name) in g.tc.unions { 'union' } else { 'struct' }
		cn := g.struct_cname(name)
		if cn == 'mach_timebase_info_data_t' || cn.starts_with('struct ')
			|| cn.starts_with('union ') {
			continue
		}
		// Some C tags deliberately have no typedef (`struct Foo`). The C type
		// renderer already includes their tag, so wrapping that spelling in a
		// typedef would produce `typedef struct struct Foo struct Foo`.
		if cn.starts_with('struct ') || cn.starts_with('union ') {
			continue
		}
		// The normal declaration block already emitted these forward typedefs in
		// type_forward_decls(); repeating them is a C89 pedantic error. Only the
		// program-body-only path calls struct_decls() without that earlier pass.
		if g.program_body_only {
			g.writeln('typedef ${tag} ${cn} ${cn};')
		}
	}
	if g.program_body_only {
		g.emit_c_anon_member_forward_decls()
	}
	for name in sum_names {
		cn := g.cname(name)
		if cn == 'mach_timebase_info_data_t' {
			continue
		}
		if g.program_body_only {
			g.writeln('typedef struct ${cn} ${cn};')
		}
	}
	for name_id in interface_names {
		cn := g.cname(flat.source_type_name(name_id))
		if cn == 'mach_timebase_info_data_t' {
			continue
		}
		if g.program_body_only {
			g.writeln('typedef struct ${cn} ${cn};')
		}
	}
	if g.program_body_only && !incremental_support_only {
		g.shared_type_forward_decls()
	}
	if g.has_builtins && !incremental_support_only {
		if g.program_body_only {
			g.writeln('typedef array Array;')
		}
		g.flattened_map_type_alias_decls()
	}
	mut emitted := map[string]bool{}
	mut remaining := map[string]bool{}
	mut remaining_cnames := map[string]bool{}
	mut iface_remaining := map[u32]bool{}
	for name_id in interface_names {
		iface_remaining[name_id] = true
		remaining_cnames[g.cname(flat.source_type_name(name_id))] = true
	}
	for name in struct_names {
		if g.skip_builtin_struct(name) {
			continue
		}
		remaining[name] = true
		remaining_cnames[g.struct_cname(name)] = true
	}
	mut sum_remaining := map[string]bool{}
	for name in sum_names {
		sum_remaining[name] = true
		remaining_cnames[g.cname(name)] = true
	}
	if 'string' in remaining {
		g.emit_struct('string')
		emitted['string'] = true
		remaining.delete('string')
		remaining_cnames.delete('string')
	}
	for name_id in interface_names {
		if name_id !in iface_remaining {
			continue
		}
		if g.is_ierror_type_name(name_id) {
			g.emit_interface_struct(name_id)
			emitted['IError'] = true
			iface_remaining.delete(name_id)
			remaining_cnames.delete('IError')
			break
		}
	}
	if !incremental_support_only {
		g.write_optional_typedef('__v_option', 'int')
		g.write_optional_typedef('__v_result', 'int')
		g.writeln('')
	}
	if g.has_builtins && 'array' in remaining {
		g.emit_struct('array')
		emitted['array'] = true
		emitted['Array'] = true
		remaining.delete('array')
		remaining_cnames.delete('array')
	}
	if g.has_builtins && 'map' in remaining {
		g.emit_struct('map')
		emitted['map'] = true
		remaining.delete('map')
		remaining_cnames.delete('map')
	}
	for _ in 0 .. 30 {
		if remaining.len == 0 && iface_remaining.len == 0 && sum_remaining.len == 0 {
			break
		}
		mut progress := false
		mut emitted_ifaces := []u32{}
		mut remaining_iface_names := iface_remaining.keys()
		remaining_iface_names.sort_with_compare(compare_interface_source_type_ids)
		for name_id in remaining_iface_names {
			cn := g.cname(flat.source_type_name(name_id))
			mut can_emit := true
			if g.is_ierror_type_name(name_id) {
				if 'string' !in emitted && 'string' in remaining_cnames {
					can_emit = false
				}
			}
			// An interface struct embeds its declared data fields by value, so the
			// field types must be fully defined first (same constraint as structs).
			// Option/result fields embed their payload by value in the __Vo_T
			// typedef, so the dependency is the payload type, not the wrapper.
			for field in g.tc.interface_field_list(name_id) {
				if interface_field_type_contains_self_by_value(field.typ, name_id) {
					continue
				}
				if !g.fn_ptr_field_typedef_ready(field.typ) {
					can_emit = false
					break
				}
				fct := g.by_value_field_dependency_c_type(field.typ)
				if fct in remaining_cnames && fct != cn && fct !in emitted {
					can_emit = false
					break
				}
			}
			if can_emit {
				g.emit_interface_struct(name_id)
				emitted[cn] = true
				remaining_cnames.delete(cn)
				emitted_ifaces << name_id
				progress = true
			}
		}
		for name in emitted_ifaces {
			iface_remaining.delete(name)
		}
		mut emitted_structs := []string{}
		mut remaining_struct_names := remaining.keys()
		remaining_struct_names.sort()
		for name in remaining_struct_names {
			cn := g.struct_cname(name)
			if cn in emitted {
				remaining_cnames.delete(cn)
				emitted_structs << name
				progress = true
				continue
			}
			mut can_emit := true
			if flat.source_type_id(name) in g.tc.structs {
				for f in g.tc.structs[flat.source_type_id(name)] {
					if !g.fn_ptr_field_typedef_ready(f.typ) {
						can_emit = false
						break
					}
					ct := g.by_value_field_dependency_c_type(f.typ)
					if ct in remaining_cnames && ct != cn && ct !in emitted {
						can_emit = false
						break
					}
				}
			}
			if can_emit {
				if fields := g.tc.structs[flat.source_type_id(name)] {
					g.emit_struct_option_typedefs(fields)
				}
				g.emit_struct(name)
				emitted[cn] = true
				g.emit_ready_fixed_array_typedefs(fixed_array_needed, emitted, mut
					fixed_array_pending)
				remaining_cnames.delete(cn)
				emitted_structs << name
				progress = true
			}
		}
		for name in emitted_structs {
			remaining.delete(name)
		}
		mut emitted_sums := []string{}
		mut remaining_sum_names := sum_remaining.keys()
		remaining_sum_names.sort()
		for name in remaining_sum_names {
			cn := g.cname(name)
			mut can_emit_sum := true
			if g.tc.sum_types.contains(flat.source_type_id(name)) {
				for variant_id in g.tc.sum_types.type_ids(flat.source_type_id(name)) or { []u32{} } {
					vt := g.tc.parse_canonical_type(variant_id)
					// These variants use void* storage and can precede their pointee.
					if sum_pointer_needs_erased_storage(vt) {
						continue
					}
					vct := g.by_value_field_dependency_c_type(vt)
					if vct !in emitted && vct in remaining_cnames {
						can_emit_sum = false
						break
					}
				}
			}
			if can_emit_sum {
				g.emit_sum_option_typedefs((g.tc.sum_types.type_ids(flat.source_type_id(name)) or { []u32{} }).clone())
				g.emit_sum_type(flat.source_type_id(name))
				emitted[cn] = true
				g.emit_ready_fixed_array_typedefs(fixed_array_needed, emitted, mut
					fixed_array_pending)
				remaining_cnames.delete(cn)
				emitted_sums << name
				progress = true
			}
		}
		for name in emitted_sums {
			sum_remaining.delete(name)
		}
		if !progress {
			break
		}
	}
	mut final_iface_names := iface_remaining.keys()
	final_iface_names.sort_with_compare(compare_interface_source_type_ids)
	for name_id in final_iface_names {
		cn := g.cname(flat.source_type_name(name_id))
		g.emit_interface_struct(name_id)
		emitted[cn] = true
	}
	mut final_sum_names := sum_remaining.keys()
	final_sum_names.sort()
	for name in final_sum_names {
		g.emit_sum_type(flat.source_type_id(name))
	}
	mut final_struct_names := remaining.keys()
	final_struct_names.sort()
	for name in final_struct_names {
		if fields := g.tc.structs[flat.source_type_id(name)] {
			g.emit_struct_option_typedefs(fields)
		}
		g.emit_struct(name)
	}
	if !incremental_support_only {
		g.soa_companion_decls()
		g.shared_struct_decls()
	}
}

fn (mut g FlatGen) by_value_field_dependency_c_type(typ types.Type) string {
	match typ {
		types.ArrayFixed {
			return g.by_value_field_dependency_c_type(typ.elem_type)
		}
		types.Pointer {
			// A pointer to a fixed array names its typedef, which requires a
			// complete element type. Other pointers only need forward declarations.
			if arr := array_fixed_type(types.unwrap_all_pointers(typ.base_type)) {
				return g.by_value_field_dependency_c_type(arr.elem_type)
			}
			return ''
		}
		types.OptionType {
			return g.by_value_field_dependency_c_type(typ.base_type)
		}
		types.ResultType {
			return g.by_value_field_dependency_c_type(typ.base_type)
		}
		types.Alias {
			return g.by_value_field_dependency_c_type(typ.base_type)
		}
		else {
			return g.tc.c_type(typ)
		}
	}
}

fn (mut g FlatGen) flattened_map_type_alias_decls() {
	mut names := map[string]bool{}
	metadata_nodes := g.type_metadata_nodes()
	for metadata_pos in 0 .. metadata_nodes.len {
		// `metadata_pos` is in range; read the id without a bounds check.
		node_idx := unsafe { metadata_nodes[metadata_pos] }
		node := g.a.node(flat.NodeId(node_idx))
		if node.kind in [.fn_decl, .c_fn_decl, .fn_literal, .param] {
			g.collect_flattened_map_type_alias(node.typ, mut names)
		}
	}
	for _, ret in g.tc.fn_ret_types {
		if ret is types.Struct {
			g.collect_flattened_map_type_alias(ret.source_type_id(), mut names)
		}
	}
	for _, params in g.tc.fn_param_types {
		for param in params {
			if param is types.Struct {
				g.collect_flattened_map_type_alias(param.source_type_id(), mut names)
			}
		}
	}
	mut sorted_names := names.keys()
	sorted_names.sort()
	for name in sorted_names {
		g.writeln('typedef map ${name};')
	}
	if sorted_names.len > 0 {
		g.writeln('')
	}
}

fn (g &FlatGen) collect_flattened_map_type_alias(typ_id u32, mut names map[string]bool) {
	trimmed := flat.source_type_syntax(typ_id).trimmed()
	clean := flat.source_type_syntax(trimmed).pointer_raw_base()
	if !flat.source_type_query(clean).has(.c_map_prefix)
		&& !flat.source_type_syntax(clean).c_lower_map_prefix() {
		return
	}
	name := flat.source_type_name(clean)
	if clean !in g.tc.structs && !g.tc.type_aliases.contains(clean) {
		names[g.cname(name)] = true
	}
}

// type_forward_decls returns type forward decls data for FlatGen.
fn (mut g FlatGen) type_forward_decls() {
	struct_names := g.c_struct_decl_names()
	g.collect_c_anon_members(struct_names)
	for name in struct_names {
		if g.c_anon_members.len > 0 && flat.source_type_id(name) in g.c_anon_members {
			continue
		}
		if g.skip_builtin_struct(name) {
			// Header-backed C tags need their compatibility alias before optional wrappers
			// and other generated declarations can refer to the bare C name.
			if g.header_c_struct_needs_compat_typedef(name) {
				tag := if flat.source_type_id(name) in g.tc.unions { 'union' } else { 'struct' }
				cn := g.struct_cname(name)
				if cn != 'mach_timebase_info_data_t' && !cn.starts_with('struct ')
					&& !cn.starts_with('union ') {
					g.writeln('typedef ${tag} ${cn} ${cn};')
				}
			}
			continue
		}
		if !c_struct_needs_typedef(name) && flat.source_type_id(name) !in g.tc.c_typedef_structs {
			continue
		}
		tag := if flat.source_type_id(name) in g.tc.unions { 'union' } else { 'struct' }
		cn := g.struct_cname(name)
		if cn == 'mach_timebase_info_data_t' || cn.starts_with('struct ')
			|| cn.starts_with('union ') {
			continue
		}
		if cn.starts_with('struct ') || cn.starts_with('union ') {
			continue
		}
		g.writeln('typedef ${tag} ${cn} ${cn};')
	}
	// After the loop, which also names the C structs that contain the members.
	g.emit_c_anon_member_forward_decls()
	sum_names := g.c_sum_decl_names()
	for name in sum_names {
		cn := g.cname(name)
		if cn == 'mach_timebase_info_data_t' {
			continue
		}
		g.writeln('typedef struct ${cn} ${cn};')
	}
	mut interface_names := g.interfaces.keys().filter(!g.interface_name_is_specialized(it))
	interface_names.sort_with_compare(compare_interface_source_type_ids)
	for name_id in interface_names {
		cn := g.cname(flat.source_type_name(name_id))
		if cn == 'mach_timebase_info_data_t' {
			continue
		}
		g.writeln('typedef struct ${cn} ${cn};')
	}
	g.shared_type_forward_decls()
	if g.has_builtins {
		g.writeln('typedef array Array;')
	}
	g.writeln('')
}

fn (mut g FlatGen) c_struct_decl_names() []string {
	mut name_ids := g.tc.structs.keys()
	if name_ids.any(flat.source_type_query(it).has(.c_prefix)) {
		g.ensure_referenced_c_struct_ids()
		name_ids = name_ids.filter(!flat.source_type_query(it).has(.c_prefix) || g.referenced_c_struct_ids[it])
	}
	mut names := name_ids.map(flat.source_type_name(it))
	if g.cache_decl_demand {
		names = names.filter(g.cache_struct_declaration_needed(it))
	}
	if g.skip_generics {
		names = names.filter(!g.is_generic_struct(it))
	}
	names.sort()
	return names
}

fn (mut g FlatGen) ensure_referenced_c_struct_ids() {
	if !g.referenced_c_struct_ids_ready {
		g.referenced_c_struct_ids = g.referenced_c_structs()
		g.referenced_c_struct_ids_ready = true
	}
}

// referenced_c_structs keeps native layouts that occur in emitted declarations or
// checked expressions. A C binding's own declaration does not make it used.
fn (mut g FlatGen) referenced_c_structs() map[u32]bool {
	mut seen := map[u32]bool{}
	old_file := g.tc.cur_file
	old_module := g.tc.cur_module
	defer {
		g.tc.cur_file = old_file
		g.tc.cur_module = old_module
	}
	// These operators have integer result types, so their type operands do not
	// appear in the checked expression-type tables below. collect_gen_info indexes
	// them; standalone generators without that index scan every node.
	if g.sizeof_offsetof_nodes_ready {
		for idx in g.sizeof_offsetof_node_ids {
			// The AST stays immutable while collecting references.
			node := unsafe { &g.a.nodes[idx] }
			g.tc.cur_file = g.node_source_file(node)
			g.tc.cur_module = g.tc.file_modules[g.tc.cur_file] or { old_module }
			g.collect_c_struct_type_refs(g.tc.parse_type(node.source_value_id()), mut seen)
		}
	} else {
		for idx in 0 .. g.a.nodes.len {
			node := unsafe { &g.a.nodes[idx] }
			if node.kind == .offsetof_expr || (node.kind == .sizeof_expr && node.children_count == 0) {
				g.tc.cur_file = g.node_source_file(node)
				g.tc.cur_module = g.tc.file_modules[g.tc.cur_file] or { old_module }
				g.collect_c_struct_type_refs(g.tc.parse_type(node.source_value_id()), mut seen)
			}
		}
	}
	// Alias preseeding can emit wrappers, array typedefs, and callback signatures
	// even when the alias is unused. Keep their payload layouts available.
	for registry_name_id, target_id in g.tc.type_aliases.ids {
		g.tc.cur_module = module_from_source_type_name(registry_name_id)
		g.collect_c_struct_auxiliary_type_refs(g.tc.parse_type(target_id), mut seen)
	}
	for registry_name_id, fields in g.tc.structs {
		name := flat.source_type_name(registry_name_id)
		if !name.starts_with('C.') {
			for field in fields {
				g.collect_c_struct_type_refs(&field.typ, mut seen)
			}
		}
	}
	for _, typ in g.global_types {
		g.collect_c_struct_type_refs(&typ, mut seen)
	}
	for _, typ in g.tc.c_globals {
		g.collect_c_struct_type_refs(&typ, mut seen)
	}
	for _, typ in g.tc.fn_ret_types {
		g.collect_c_struct_type_refs(&typ, mut seen)
	}
	for _, params in g.tc.fn_param_types {
		for i in 0 .. params.len {
			// The walk only reads the stored type.
			g.collect_c_struct_type_refs(unsafe { &params[i] }, mut seen)
		}
	}
	for registry_name_id in g.tc.sum_types.keys() {
		for variant in g.tc.sum_types.type_ids(registry_name_id) or { []u32{} } {
			g.collect_c_struct_type_refs(g.tc.parse_type(variant), mut seen)
		}
	}
	for _, fields in g.tc.interface_fields {
		for field in fields {
			g.collect_c_struct_type_refs(&field.typ, mut seen)
		}
	}
	if g.expr_c_struct_refs_ready {
		// The set is closed under the walk below, so it can simply be added.
		for id, _ in g.expr_c_struct_refs {
			seen[id] = true
		}
	} else {
		g.collect_expr_c_struct_type_refs(mut seen)
	}
	for _, typ in g.tc.sparse_expr_type_values {
		g.collect_c_struct_type_refs(&typ, mut seen)
	}
	return seen
}

// collect_expr_c_struct_type_refs walks every checked expression type. These are
// mostly shared canonical references; walking the same type again adds nothing,
// so a reference that was just walked is skipped.
fn (g &FlatGen) collect_expr_c_struct_type_refs(mut seen map[u32]bool) {
	g.collect_expr_c_struct_type_refs_in(0, g.tc.expr_type_values.len, mut seen)
}

// collect_expr_c_struct_type_refs_in is collect_expr_c_struct_type_refs for the
// nodes in [start, end). The result of a walk does not depend on what `seen`
// already holds, so the sets of disjoint ranges add up to the set of all nodes.
@[direct_array_access]
fn (g &FlatGen) collect_expr_c_struct_type_refs_in(start int, end int, mut seen map[u32]bool) {
	mut count := if g.tc.expr_type_set.len < g.tc.expr_type_values.len {
		g.tc.expr_type_set.len
	} else {
		g.tc.expr_type_values.len
	}
	if end < count {
		count = end
	}
	// The slots only hold the addresses of walked types; nothing reads them as values.
	mut walked := unsafe { [4096]voidptr{} }
	for i in start .. count {
		if !g.tc.expr_type_set[i] {
			continue
		}
		typ := g.tc.expr_type_values[i]
		typ_ref := voidptr(typ)
		slot := int((u64(typ_ref) >> 4) & 4095)
		if walked[slot] == typ_ref {
			continue
		}
		walked[slot] = typ_ref
		g.collect_c_struct_type_refs(typ, mut seen)
	}
}

fn (g &FlatGen) collect_c_struct_auxiliary_type_refs(typ &types.Type, mut seen map[u32]bool) {
	match typ {
		types.OptionType, types.ResultType, types.ArrayFixed, types.FnType {
			g.collect_c_struct_type_refs(typ, mut seen)
		}
		types.Alias, types.Pointer {
			g.collect_c_struct_auxiliary_type_refs(typ.base_type, mut seen)
		}
		types.Array, types.Channel {
			g.collect_c_struct_auxiliary_type_refs(typ.elem_type, mut seen)
		}
		types.Map {
			g.collect_c_struct_auxiliary_type_refs(typ.key_type, mut seen)
			g.collect_c_struct_auxiliary_type_refs(typ.value_type, mut seen)
		}
		types.MultiReturn {
			for i in 0 .. typ.types.len {
				g.collect_c_struct_auxiliary_type_refs(unsafe { &typ.types[i] }, mut seen)
			}
		}
		else {}
	}
}

// The type is taken by reference: the walk visits every declared and checked
// type of the program, and passing a type by value copies it.
fn (g &FlatGen) collect_c_struct_type_refs(typ &types.Type, mut seen map[u32]bool) {
	// Builtin leaves never name a C struct and reference nothing else.
	match typ {
		types.Void, types.Unknown, types.Nil, types.None, types.String, types.Char, types.Rune,
		types.ISize, types.USize, types.Primitive {
			return
		}
		// Only nominal spellings are recorded: callers query C struct names, and a
		// composite spelling is never one. Composite types are walked without
		// interning their spelling; recursion still stops at a seen nominal type.
		types.Struct, types.Interface, types.Enum, types.SumType, types.Alias {
			key := typ.source_type_id()
			if seen[key] {
				return
			}
			seen[key] = true
		}
		else {}
	}
	match typ {
		types.Struct {
			for field in g.tc.structs[typ.source_type_id()] or { []types.StructField{} } {
				g.collect_c_struct_type_refs(&field.typ, mut seen)
			}
		}
		types.Pointer, types.OptionType, types.ResultType, types.Alias {
			g.collect_c_struct_type_refs(typ.base_type, mut seen)
		}
		types.Array, types.ArrayFixed, types.Channel {
			g.collect_c_struct_type_refs(typ.elem_type, mut seen)
		}
		types.Map {
			g.collect_c_struct_type_refs(typ.key_type, mut seen)
			g.collect_c_struct_type_refs(typ.value_type, mut seen)
		}
		types.FnType {
			g.collect_c_struct_type_refs(typ.return_type, mut seen)
			for param in typ.params {
				g.collect_c_struct_type_refs(param.typ, mut seen)
			}
		}
		types.MultiReturn {
			for i in 0 .. typ.types.len {
				g.collect_c_struct_type_refs(unsafe { &typ.types[i] }, mut seen)
			}
		}
		else {}
	}
}

fn (g &FlatGen) c_sum_decl_names() []string {
	mut name_ids := g.tc.sum_types.keys()
	if g.cache_decl_demand {
		name_ids = name_ids.filter(g.cache_decl_refs[g.cname(flat.source_type_name(it))])
	}
	if g.skip_generics {
		name_ids = name_ids.filter((g.tc.sum_generic_params[it] or { []u32{} }).len == 0)
	}
	mut names := name_ids.map(flat.source_type_name(it))
	names.sort()
	return names
}

// emit_struct emits emit struct output for c.
fn (mut g FlatGen) emit_struct(name string) {
	name_id := flat.source_type_id(name)
	// A member type that the generated C uses is the C member's own type, see
	// emit_c_anon_member_forward_decls; the others keep this body.
	c_anon_guard := if g.c_anon_members.len > 0 && name_id in g.c_anon_members {
		c_anon_typeof_macro(g.struct_cname(name))
	} else {
		''
	}
	if c_anon_guard.len > 0 {
		g.writeln('#ifndef ${c_anon_guard}')
	}
	defer {
		if c_anon_guard.len > 0 {
			g.writeln('#endif')
		}
	}
	old_module := g.tc.cur_module
	g.tc.cur_module = g.fixed_array_typedef_type_module(name_id, old_module)
	if fields := g.tc.structs[name_id] {
		pack := g.struct_decl_pack_for_name(name_id)
		if pack.len > 0 {
			g.writeln('#pragma pack(push, ${pack})')
		}
		// `struct C.X {}` says the struct is defined in C. V normally still emits a
		// definition, with the compiler-specific empty-struct fallback -- fine when
		// nothing else declares it. On a target that supplies its own headers those
		// headers are included and do define it, so the synthesized one is a
		// redefinition; a forward declaration is enough for the pointer use such an
		// opaque type gets, and the header completes it.
		if g.target_libc_headers && fields.len == 0 && name.starts_with('C.') {
			g.writeln('${g.struct_decl_head(name)};')
			if pack.len > 0 {
				g.writeln('#pragma pack(pop)')
			}
			g.writeln('')
			g.tc.cur_module = old_module
			return
		}
		// Emit the same callback typedef that write_struct_field will use in this module.
		for field in fields {
			field_type := cgen_unalias_type(field.typ)
			if field_type is types.FnType {
				encoded := g.struct_field_c_abi_fn_ptr_type(name_id, field.name) or {
					g.sum_slot_aware_field_type(field_type) or { g.tc.c_type(field_type) }
				}
				g.ensure_fn_ptr_typedef_by_name(g.resolve_fn_ptr_type(encoded))
			}
		}
		mut align := StructDeclAlignment{}
		mut has_align := false
		if decl_align := g.struct_decl_alignment_for_name(name_id) {
			align = decl_align
			has_align = true
		}
		header_guard := c_struct_header_guards[name] or { '' }
		if header_guard.len > 0 {
			g.writeln('#ifndef ${header_guard}')
		}
		head := g.struct_decl_head(name)
		if has_align && g.ccompiler == 'msvc' {
			// MSVC takes the alignment between the tag and the name, and has no GNU
			// attributes (the preamble defines `__attribute__` away).
			g.writeln('${head.all_before(' ')} ${struct_decl_alignment_declspec(align)} ${head.all_after(' ')} {')
		} else {
			g.writeln('${head} {')
		}
		if fields.len == 0 {
			g.writeln('\tE_STRUCT_DECL;')
		}
		if layout := g.tc.struct_layouts[name_id] {
			for i, gap in layout.padding {
				if gap > 0 {
					g.writeln('\tunsigned char __v_padding_${i}[${gap}];')
				}
				if i < fields.len {
					g.write_struct_field(name, fields[i])
				}
			}
		} else {
			for f in fields {
				g.write_struct_field(name, f)
			}
		}
		if has_align && g.ccompiler != 'msvc' {
			g.writeln('} ${g.struct_decl_alignment_attr(align)};')
		} else {
			g.writeln('};')
		}
		if pack.len > 0 {
			g.writeln('#pragma pack(pop)')
		}
		if header_guard.len > 0 {
			g.writeln('#endif')
		}
		g.writeln('')
	}
	g.tc.cur_module = old_module
}

fn (g &FlatGen) struct_decl_pack_for_name(type_name_id u32) string {
	info := g.find_struct_decl(type_name_id) or { return '' }
	attrs := g.decl_attrs[info.node_id] or { return '' }
	for raw_attr in attrs {
		attr := raw_attr.trim_space()
		attr_name := attr.all_before(':').trim_space()
		if attr_name in ['packed', '_packed'] {
			return '1'
		}
		if attr_name == '_pack' && attr.contains(':') {
			value := attr.all_after(':').trim_space().trim('\'"')
			if value.len > 0 {
				return value
			}
		}
	}
	return ''
}

// is_generic_struct reports whether is generic struct applies in c.
fn (g &FlatGen) is_generic_struct(name string) bool {
	name_id := flat.source_type_id(name)
	if info := g.struct_decl_infos[name_id] {
		return struct_decl_is_generic(info.node)
	}
	short_name_id := flat.source_type_syntax(name_id).unqualified()
	if info := g.struct_decl_short_infos[short_name_id] {
		return info.full_name == name_id && struct_decl_is_generic(info.node)
	}
	return false
}

// struct_decl_is_generic reads the flag that the parser sets. The word can also be a part of
// another flag, as in `implements=generics.Counter`.
fn struct_decl_is_generic(node flat.Node) bool {
	return flat.source_type_generic in flat.source_type_syntax(node.typ).plain_comma_parts()
}

fn (mut g FlatGen) soa_companion_decls() {
	mut names := g.tc.soa_structs.keys()
	names.sort_with_compare(compare_reflection_source_type_ids)
	for name_id in names {
		name := flat.source_type_name(name_id)
		if name_id !in g.tc.structs || name_id in g.tc.unions || g.is_generic_struct(name) {
			continue
		}
		g.emit_soa_companion(name)
	}
}

fn (g &FlatGen) header_c_struct_needs_compat_typedef(name string) bool {
	if !name.starts_with('C.') || name in c_preamble_defined_structs || g.cocoa_nsfont_class(name)
		|| name[2..] in c_system_header_struct_names || !c_struct_needs_typedef(name)
		|| flat.source_type_id(name) in g.tc.c_typedef_structs || name[2..] in g.inlined_c_typedef_names
		|| (g.cache_split && name[2..] in c_cache_system_header_struct_names) {
		return false
	}
	if g.inlined_c_structs[name[2..]] {
		return true
	}
	if info := g.struct_decl_infos[flat.source_type_id(name)] {
		source_file := info.c_source_file()
		return source_file.ends_with('.c.v') || c_source_looks_header_backed(source_file)
	}
	return false
}

// cocoa_nsfont_class reports the `C.NSFont` binding of a macOS program that includes AppKit.
// NSFont is an Objective-C class there, which a C struct or typedef of the same name would
// conflict with. Only the program's own directives decide this: V does not read C headers.
fn (g &FlatGen) cocoa_nsfont_class(name string) bool {
	if name != 'C.NSFont' || (g.target.os != 'macos' && !g.output_cross_c)
		|| flat.source_type_id(name) !in g.struct_decl_infos {
		return false
	}
	mut directives := g.preinclude_directives.clone()
	directives << g.ordered_c_directives(false)
	// Portable output keeps the macOS branch even when generated on another host.
	target := if g.output_cross_c {
		pref.target_from('macos', g.target.arch) or { g.target }
	} else {
		g.target
	}
	mut context := []string{}
	mut in_block_comment := false
	for directive in directives {
		for line in c_join_continued_lines(directive) {
			clean, next_in_block_comment := c_preprocessor_directive_scan_line(line, in_block_comment)
			in_block_comment = next_in_block_comment
			if cocoa_nsfont_framework_include_line(clean)
				&& !c_native_source_context_definitely_inactive(context, g.c_flags, g.c99_mode, target, false) {
				return true
			}
			context << clean
		}
	}
	return false
}

fn cocoa_nsfont_framework_include_line(line string) bool {
	clean := line.trim_space()
	if !clean.starts_with('#') {
		return false
	}
	directive := clean[1..].trim_space()
	arg := if directive.starts_with('include') {
		directive['include'.len..]
	} else if directive.starts_with('import') {
		directive['import'.len..]
	} else {
		return false
	}
	return arg.trim_space() in ['<Cocoa/Cocoa.h>', '<AppKit/AppKit.h>', '<AppKit/NSFont.h>']
}

fn (g &FlatGen) soa_companion_name(struct_name string) string {
	mut source_name := struct_name
	if mod_name := g.tc.struct_modules[flat.source_type_id(struct_name)] {
		if mod_name == 'main' || mod_name == 'builtin' {
			source_name = struct_name.all_after_last('.')
		}
	}
	return '${g.cname(source_name)}_SOA'
}

fn (g &FlatGen) soa_companion_has_c_typedef(soa_name string) bool {
	if soa_name in g.inlined_c_typedef_names || g.cache_native_c_symbols[soa_name] {
		return true
	}
	c_decl_name := 'C.${soa_name}'
	c_decl_id := flat.source_type_existing_id(c_decl_name) or { return false }
	if c_decl_id in g.tc.structs && c_decl_id !in g.tc.c_typedef_structs {
		return true
	}
	if info := g.struct_decl_infos[c_decl_id] {
		source_file := info.c_source_file()
		return source_file.ends_with('.c.v') || c_source_looks_header_backed(source_file)
	}
	return false
}

fn (g &FlatGen) soa_companion_collision(struct_name string, soa_name string, fields []SoaFieldInfo) ?string {
	c_decl_name := 'C.${soa_name}'
	has_c_decl := if c_decl_id := flat.source_type_existing_id(c_decl_name) {
		c_decl_id in g.tc.structs
	} else {
		false
	}
	has_matching_c_decl := has_c_decl
		&& g.soa_companion_c_decl_matches(c_decl_name, fields)
	if has_c_decl && !has_matching_c_decl {
		return c_decl_name
	}
	for registry_name_id in g.tc.structs.keys() {
		name := flat.source_type_name(registry_name_id)
		if name == struct_name || name == c_decl_name {
			continue
		}
		if g.cname(name) == soa_name {
			return name
		}
	}
	for registry_name_id in g.tc.type_aliases.keys() {
		name := flat.source_type_name(registry_name_id)
		if g.cname(name) == soa_name {
			return name
		}
	}
	for registry_name_id in g.tc.enum_names.keys() {
		name := flat.source_type_name(registry_name_id)
		if g.cname(name) == soa_name {
			return name
		}
	}
	for registry_name_id in g.tc.sum_types.keys() {
		name := flat.source_type_name(registry_name_id)
		if g.cname(name) == soa_name {
			return name
		}
	}
	for registry_name_id in g.tc.interface_names.keys() {
		name := flat.source_type_name(registry_name_id)
		if g.cname(name) == soa_name {
			return name
		}
	}
	if !has_matching_c_decl
		&& (soa_name in g.inlined_c_typedef_names || soa_name in g.inlined_c_structs) {
		return c_decl_name
	}
	return none
}

fn (g &FlatGen) soa_companion_c_decl_matches(c_name string, fields []SoaFieldInfo) bool {
	c_name_id := flat.source_type_existing_id(c_name) or { return false }
	decl_fields := g.tc.structs[c_name_id] or { return false }
	if decl_fields.len != fields.len + 2 {
		return false
	}
	if !g.soa_companion_c_decl_field_matches(decl_fields[0], 'len', 'int') {
		return false
	}
	if !g.soa_companion_c_decl_field_matches(decl_fields[1], 'cap', 'int') {
		return false
	}
	for i, field in fields {
		if !g.soa_companion_c_decl_field_matches(decl_fields[i + 2], field.soa_name, '${field.c_type_text()}*') {
			return false
		}
	}
	return true
}

fn (g &FlatGen) soa_companion_c_decl_field_matches(field types.StructField, name string, c_type string) bool {
	if g.cname(field.name) != name {
		return false
	}
	field_c_type := g.tc.c_type(field.typ)
	// C interop declarations spell an ABI `int` as V `int`, whose normal V3
	// representation is i64. The generated SoA len/cap fields are C `int`s.
	return field_c_type == c_type || (c_type == 'int' && field.typ.source_type_id() == flat.source_type_int)
}

fn (mut g FlatGen) soa_field_c_type(struct_name_id u32, f types.StructField) string {
	if f.typ is types.Void {
		return 'int'
	}
	if info := g.shared_field_info(struct_name_id, f.name) {
		return '${info.wrapper}*'
	}
	if shared_alias_ptr := g.shared_alias_pointer_type(f.typ) {
		return g.tc.c_type(shared_alias_ptr)
	}
	mut field_type := f.typ
	if f.typ is types.Alias {
		field_type = f.typ.base_type
	}
	if field_type is types.Pointer {
		if fn_type := fn_type_from(field_type.base_type) {
			c_abi_fn := g.struct_field_c_abi_fn_ptr_type(struct_name_id, f.name) or {
				g.fn_ptr_type_key(fn_type)
			}
			return '${g.resolve_fn_ptr_type(c_abi_fn)}*'
		}
	}
	if field_type is types.FnType {
		c_abi_fn := g.struct_field_c_abi_fn_ptr_type(struct_name_id, f.name) or {
			g.sum_slot_aware_field_type(field_type) or { g.fn_ptr_type_key(field_type) }
		}
		return g.resolve_fn_ptr_type(c_abi_fn)
	}
	if field_type is types.ArrayFixed {
		return g.fixed_array_c_type(field_type)
	}
	mut ct := if field_type is types.OptionType || field_type is types.ResultType {
		g.optional_type_name(field_type)
	} else if field_type is types.Enum {
		g.enum_value_c_type(field_type)
	} else if slot_type := g.sum_slot_aware_field_type(field_type) {
		slot_type
	} else {
		g.tc.c_type(field_type)
	}
	if ct.starts_with('fn_ptr:') {
		ct = g.resolve_fn_ptr_type(ct)
	}
	if ct == 'void' {
		return 'int'
	}
	return ct
}

fn (mut g FlatGen) write_soa_struct_return(base_name string, fields []SoaFieldInfo, prefix string, index string) {
	if fields.len == 0 {
		g.writeln('\treturn (${base_name}){0};')
		return
	}
	mut has_fixed_array := false
	for field in fields {
		if field.is_fixed_array {
			has_fixed_array = true
			break
		}
	}
	if has_fixed_array {
		g.writeln('\t${base_name} val = (${base_name}){0};')
		for field in fields {
			if field.is_fixed_array {
				g.writeln('\tmemmove(val.${field.name}, ${prefix}${field.soa_name}[${index}], sizeof(val.${field.name}));')
			} else {
				g.writeln('\tval.${field.name} = ${prefix}${field.soa_name}[${index}];')
			}
		}
		g.writeln('\treturn val;')
		return
	}
	g.writeln('\treturn (${base_name}){')
	for field in fields {
		g.writeln('\t\t.${field.name} = ${prefix}${field.soa_name}[${index}],')
	}
	g.writeln('\t};')
}

fn (mut g FlatGen) write_soa_field_value_copy(field SoaFieldInfo, prefix string, index string) {
	if field.is_fixed_array {
		g.writeln('\tmemmove(${prefix}${field.soa_name}[${index}], val.${field.name}, sizeof(${prefix}${field.soa_name}[${index}]));')
		return
	}
	g.writeln('\t${prefix}${field.soa_name}[${index}] = val.${field.name};')
}

fn soa_companion_field_name(name string, mut used map[string]bool) string {
	mut candidate := name
	if candidate in used {
		base := '__soa_field_${name}'
		candidate = base
		mut suffix := 2
		for (candidate in used) {
			candidate = '${base}_${suffix}'
			suffix++
		}
	}
	used[candidate] = true
	return candidate
}

fn (mut g FlatGen) emit_soa_companion(struct_name string) {
	fields := g.tc.structs[flat.source_type_id(struct_name)] or { return }
	base_name := g.tc.c_type(types.Type(types.Struct{
		name_id: flat.source_type_id(struct_name)
	}))
	soa_name := g.soa_companion_name(struct_name)
	mut soa_fields := []SoaFieldInfo{cap: fields.len}
	mut used_soa_names := {
		'len': true
		'cap': true
	}
	for f in fields {
		field_name := g.cname(f.name)
		is_fixed_array := if _ := array_fixed_type(f.typ) { true } else { false }
		soa_fields << SoaFieldInfo{
			name:           field_name
			soa_name:       soa_companion_field_name(field_name, mut used_soa_names)
			c_type:         flat.source_type_id(g.soa_field_c_type(flat.source_type_id(struct_name), f))
			is_fixed_array: is_fixed_array
		}
	}
	g.writeln('/* SoA companion for ${base_name}. */')
	if conflict := g.soa_companion_collision(struct_name, soa_name, soa_fields) {
		g.writeln('#error SoA companion ${soa_name} for ${base_name} collides with existing type ${conflict}')
		return
	}
	if !g.soa_companion_has_c_typedef(soa_name) {
		g.writeln('typedef struct ${soa_name} {')
		g.writeln('\tint len;')
		g.writeln('\tint cap;')
		for field in soa_fields {
			g.writeln('\t${field.c_type_text()}* ${field.soa_name};')
		}
		g.writeln('} ${soa_name};')
		g.writeln('')
	}
	g.writeln('${soa_name} ${soa_name}_new(int len, int cap) {')
	g.writeln('\tif (len < 0) { len = 0; }')
	g.writeln('\tif (cap < len) { cap = len; }')
	g.writeln('\tif (cap < 0) { cap = 0; }')
	g.writeln('\t${soa_name} soa;')
	g.writeln('\tsoa.len = len;')
	g.writeln('\tsoa.cap = cap;')
	for field in soa_fields {
		g.writeln('\tsoa.${field.soa_name} = (${field.c_type_text()}*)calloc((size_t)cap, sizeof(${field.c_type_text()}));')
	}
	g.writeln('\treturn soa;')
	g.writeln('}')
	g.writeln('')
	g.writeln('${base_name} ${soa_name}_get(${soa_name} soa, int i) {')
	g.write_soa_struct_return(base_name, soa_fields, 'soa.', 'i')
	g.writeln('}')
	g.writeln('')
	g.writeln('void ${soa_name}_set(${soa_name}* soa, int i, ${base_name} val) {')
	for field in soa_fields {
		g.write_soa_field_value_copy(field, 'soa->', 'i')
	}
	g.writeln('}')
	g.writeln('')
	g.writeln('void ${soa_name}_push(${soa_name}* soa, ${base_name} val) {')
	g.writeln('\tif (soa->len >= soa->cap) {')
	g.writeln('\t\tint new_cap = soa->cap < 8 ? 8 : soa->cap * 2;')
	for field in soa_fields {
		g.writeln('\t\tsoa->${field.soa_name} = (${field.c_type_text()}*)realloc(soa->${field.soa_name}, (size_t)new_cap * sizeof(${field.c_type_text()}));')
	}
	g.writeln('\t\tsoa->cap = new_cap;')
	g.writeln('\t}')
	g.writeln('\tint i = soa->len;')
	for field in soa_fields {
		g.write_soa_field_value_copy(field, 'soa->', 'i')
	}
	g.writeln('\tsoa->len++;')
	g.writeln('}')
	g.writeln('')
	g.writeln('${base_name} ${soa_name}_pop(${soa_name}* soa) {')
	g.writeln('\tif (soa->len <= 0) {')
	g.writeln('\t\treturn (${base_name}){0};')
	g.writeln('\t}')
	g.writeln('\tsoa->len--;')
	g.write_soa_struct_return(base_name, soa_fields, 'soa->', 'soa->len')
	g.writeln('}')
	g.writeln('')
	g.writeln('void ${soa_name}_free(${soa_name}* soa) {')
	for field in soa_fields {
		g.writeln('\tfree(soa->${field.soa_name});')
		g.writeln('\tsoa->${field.soa_name} = NULL;')
	}
	g.writeln('\tsoa->len = 0;')
	g.writeln('\tsoa->cap = 0;')
	g.writeln('}')
	g.writeln('')
}

// struct_decl_field_c_name spells field `name` of the struct `struct_name` in its C body,
// like field_c_name spells it in an access.
fn (g &FlatGen) struct_decl_field_c_name(struct_name string, name string) string {
	// C aggregate members keep their external spelling, even when it is a name
	// that system headers define as a macro (`s_addr`).
	if struct_name.starts_with('C.') || (g.c_anon_struct_ids.len > 0
		&& flat.source_type_id(struct_name) in g.c_anon_struct_ids) {
		return if name.starts_with('@') { name[1..] } else { name }
	}
	return g.cname(name)
}

// write_struct_field writes struct field output for c.
fn (mut g FlatGen) write_struct_field(_struct_name string, f types.StructField) {
	field_cn := g.struct_decl_field_c_name(_struct_name, f.name)
	qualifier := if f.is_volatile { 'volatile ' } else { '' }
	if f.typ is types.Void {
		g.writeln('\t${qualifier}int ${field_cn};')
		return
	}
	if info := g.shared_field_info(flat.source_type_id(_struct_name), f.name) {
		g.writeln('\t${qualifier}${info.wrapper}* ${field_cn};')
		return
	}
	if shared_alias_ptr := g.shared_alias_pointer_type(f.typ) {
		g.writeln('\t${qualifier}${g.tc.c_type(shared_alias_ptr)} ${field_cn};')
		return
	}
	mut field_type := f.typ
	if f.typ is types.Alias {
		field_type = f.typ.base_type
	}
	raw_field_type := field_type
	if field_type is types.Pointer {
		if fn_type := fn_type_from(field_type.base_type) {
			c_abi_fn := g.struct_field_c_abi_fn_ptr_type(flat.source_type_id(_struct_name), f.name) or {
				g.fn_ptr_type_key(fn_type)
			}
			ct := g.resolve_fn_ptr_type(c_abi_fn)
			g.writeln('\t${qualifier}${ct}* ${field_cn};')
			return
		}
		if _ := array_fixed_type(types.unwrap_all_pointers(field_type.base_type)) {
			// Cached C spellings can retain a length evaluated in another module.
			g.writeln('\t${qualifier}${g.value_c_type(field_type)} ${field_cn};')
			return
		}
	}
	if field_type is types.FnType {
		encoded := g.struct_field_c_abi_fn_ptr_type(flat.source_type_id(_struct_name), f.name) or {
			g.fn_ptr_signature_type(f.typ) or {
				g.sum_slot_aware_field_type(raw_field_type) or { g.fn_ptr_type_key(field_type) }
			}
		}
		callconv := g.tc.type_alias_attribute_value(f.typ.source_type_id(), 'callconv') or { '' }
		c_abi_fn := naming.fn_ptr_with_callconv(encoded, callconv)
		ct := g.resolve_fn_ptr_type(c_abi_fn)
		g.writeln('\t${qualifier}${ct} ${field_cn};')
	} else if field_type is types.ArrayFixed {
		c_elem, dims := g.fixed_array_decl_parts(field_type)
		g.writeln('\t${qualifier}${c_elem} ${field_cn}${dims};')
	} else {
		mut ct := if field_type is types.OptionType || field_type is types.ResultType {
			g.optional_type_name(field_type)
		} else if field_type is types.Enum {
			g.enum_value_c_type(field_type)
		} else if slot_type := g.sum_slot_aware_field_type(field_type) {
			slot_type
		} else {
			g.tc.c_type(field_type)
		}
		if ct.starts_with('fn_ptr:') {
			ct = g.resolve_fn_ptr_type(ct)
		}
		if ct == 'void' {
			ct = 'int'
		}
		g.writeln('\t${qualifier}${ct} ${field_cn};')
	}
}

// preseed_struct_fn_ptr_types supports preseed struct fn ptr types handling for FlatGen.
fn (mut g FlatGen) preseed_struct_fn_ptr_types() {
	g.ensure_referenced_c_struct_ids()
	for registry_struct_name_id, fields in g.tc.structs {
		if flat.source_type_query(registry_struct_name_id).has(.c_prefix) && !g.referenced_c_struct_ids[registry_struct_name_id] {
			continue
		}
		for f in fields {
			if c_abi_fn := g.struct_field_c_abi_fn_ptr_type(registry_struct_name_id, f.name) {
				g.resolve_fn_ptr_type(c_abi_fn)
				continue
			}
			g.preseed_fn_ptr_type(f.typ)
		}
	}
}

fn (mut g FlatGen) preseed_global_fn_ptr_types() {
	for _, typ in g.global_types {
		g.preseed_fn_ptr_type(typ)
	}
}

fn (mut g FlatGen) preseed_type_alias_fn_ptr_types() {
	for _, target_id in g.tc.type_aliases.ids {
		g.preseed_fn_ptr_type(g.tc.parse_type(target_id))
	}
}

fn (mut g FlatGen) preseed_fn_signature_fn_ptr_types() {
	// Nearly every signature type registers nothing. Test that on the stored
	// value: passing a type to preseed_fn_ptr_type copies it.
	// The aliases of a signature follow one another and share its parameter
	// list and return type: the same storage again registers nothing new.
	mut last_params := unsafe { nil }
	mut last_params_len := 0
	for _, params in g.fn_decl_param_types {
		if params.len == last_params_len && voidptr(params.data) == last_params {
			continue
		}
		last_params = voidptr(params.data)
		last_params_len = params.len
		for i in 0 .. params.len {
			// The parameter lists are not modified while they are scanned.
			if preseed_fn_ptr_type_is_noop(unsafe { &params[i] }) {
				continue
			}
			g.preseed_fn_ptr_type(params[i])
		}
	}
	mut last_ret := unsafe { nil }
	for _, typ in g.fn_decl_ret_types {
		if voidptr(typ) == last_ret {
			continue
		}
		last_ret = voidptr(typ)
		if preseed_fn_ptr_type_is_noop(typ) {
			continue
		}
		g.preseed_fn_ptr_type(typ)
	}
}

fn (mut g FlatGen) preseed_sum_fn_ptr_types() {
	for _, variants_id in g.tc.sum_types.ids {
		variants := variants_id.map(flat.source_type_name(it))
		for variant in variants {
			g.preseed_fn_ptr_type(g.tc.parse_type(flat.source_type_id(variant)))
		}
	}
}

fn (mut g FlatGen) preseed_fn_ptr_type(typ types.Type) {
	// Most declaration types hold no function, option or result type: check that
	// before paying for the semantic hash of the dedup table.
	if preseed_fn_ptr_type_is_noop(&typ) {
		return
	}
	if !isnil(g.preseed_sig_type_seen) && !g.preseed_sig_type_seen.insert(typ) {
		return
	}
	if typ is types.Alias {
		if encoded := g.fn_ptr_signature_type(typ) {
			if encoded.starts_with('fn_ptr:') { g.resolve_fn_ptr_type(encoded) }
		}
		g.preseed_fn_ptr_type(typ.base_type)
		return
	}
	if typ is types.FnType {
		ct := g.fn_ptr_type_key(typ)
		g.resolve_fn_ptr_type(ct)
		for parameter in typ.params {
			param := parameter.typ
			g.preseed_fn_ptr_type(param)
		}
		g.preseed_fn_ptr_type(typ.return_type)
		return
	}
	if typ is types.Array {
		g.preseed_fn_ptr_type(typ.elem_type)
		return
	}
	if typ is types.ArrayFixed {
		g.preseed_fn_ptr_type(typ.elem_type)
		return
	}
	if typ is types.Map {
		g.preseed_fn_ptr_type(typ.key_type)
		g.preseed_fn_ptr_type(typ.value_type)
		return
	}
	if typ is types.Pointer {
		g.preseed_fn_ptr_type(typ.base_type)
		return
	}
	if typ is types.OptionType {
		g.optional_type_name(typ)
		g.preseed_fn_ptr_type(typ.base_type)
		return
	}
	if typ is types.ResultType {
		g.optional_type_name(typ)
		g.preseed_fn_ptr_type(typ.base_type)
		return
	}
	if typ is types.MultiReturn {
		for item in typ.types {
			g.preseed_fn_ptr_type(item)
		}
	}
}

// preseed_fn_ptr_type_is_noop reports whether preseed_fn_ptr_type registers
// nothing for `typ`: it descends exactly like that walk and finds no function,
// option or result type.
fn preseed_fn_ptr_type_is_noop(typ &types.Type) bool {
	match typ {
		types.FnType, types.OptionType, types.ResultType {
			return false
		}
		types.Alias, types.Pointer {
			return preseed_fn_ptr_type_is_noop(typ.base_type)
		}
		types.Array, types.ArrayFixed {
			return preseed_fn_ptr_type_is_noop(typ.elem_type)
		}
		types.Map {
			return preseed_fn_ptr_type_is_noop(typ.key_type)
				&& preseed_fn_ptr_type_is_noop(typ.value_type)
		}
		types.MultiReturn {
			for i in 0 .. typ.types.len {
				// The walk only reads the type.
				if !preseed_fn_ptr_type_is_noop(unsafe { &typ.types[i] }) {
					return false
				}
			}
			return true
		}
		else {
			return true
		}
	}
}

// emit_struct_option_typedefs emits emit struct option typedefs output for c.
fn (mut g FlatGen) emit_struct_option_typedefs(fields []types.StructField) {
	mut wrote := false
	for f in fields {
		wrote = g.emit_option_typedefs_for_type(f.typ) || wrote
	}
	if wrote {
		g.writeln('')
	}
}

fn (mut g FlatGen) emit_sum_option_typedefs(variants_ids []u32) {
	mut wrote := false
	for variant_source_id in variants_ids {
		variant_source_id_3 := variant_source_id

		wrote = g.emit_option_typedefs_for_type(g.tc.parse_type(variant_source_id_3)) || wrote
	}
	if wrote {
		g.writeln('')
	}
}

fn (mut g FlatGen) emit_option_typedefs_for_type(typ types.Type) bool {
	if typ is types.OptionType || typ is types.ResultType {
		opt_name := g.optional_type_name(typ)
		if opt_name in ['__v_option', '__v_result'] {
			return false
		}
		if val_type_source_id := g.needed_optional_types.type_id(opt_name) {
			val_type := flat.source_type_name(val_type_source_id)

			return g.emit_optional_typedef(opt_name, val_type)
		}
		return false
	}
	if typ is types.ArrayFixed {
		return g.emit_option_typedefs_for_type(typ.elem_type)
	}
	if typ is types.Alias {
		return g.emit_option_typedefs_for_type(typ.base_type)
	}
	return false
}

// args_text resolves concrete type arguments at a text integration boundary.
fn (value &StructDefaultDeclSource) args_text() []string {
	return value.args.names()
}

// c_type_text resolves the indexed source type spelling.
@[inline]
fn (value &SoaFieldInfo) c_type_text() string {
	return flat.source_type_name(value.c_type)
}

// full_name_text resolves the indexed source type spelling.
@[inline]
fn (value &StructDeclInfo) full_name_text() string {
	return flat.source_type_name(value.full_name)
}

// owner_text resolves the declaring struct source spelling.
@[inline]
fn (value &PromotedStructInitField) owner_text() string {
	return flat.source_type_name(value.owner)
}
