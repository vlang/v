module verify

import v.flat

// Reads through unmodeled values. A value outside the verification model,
// such as a pointer, a map or a generic struct, is never translated. A few
// reads of it still have a modeled result: its length, whether it is `nil`,
// map or array membership, and scalar fields of its struct type. Each such
// read is a fresh value of the declared type, which is sound because nothing
// relates it to the unmodeled memory it comes from.

// OpaqueField is the declared type of a field read from an unmodeled value.
struct OpaqueField {
	typ       Scalar
	type_name string
}

// opaque_operand returns the unmodeled value that `id` names: a local, a
// field of a local struct, or a field of another unmodeled value. It
// evaluates nothing, so callers can decide what to do with the value.
fn (g &Generator) opaque_operand(id flat.NodeId, state State) ?Value {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return none }
	node := g.a.node(id)
	if node.is_mut { return none }
	match node.kind {
		.paren {
			if node.children_count == 1 && node.value == '' {
				return g.opaque_operand(g.a.child(node, 0), state)
			}
		}
		.ident {
			if node.children_count != 0 { return none }
			binding := state.bindings[node.value] or { return none }
			if binding.value.typ == .opaque { return binding.value }
		}
		.selector {
			if node.children_count != 1 { return none }
			return g.forwarded_opaque(id, state)
		}
		else {}
	}
	return none
}

// opaque_field returns the declared type of field `name` of the struct type
// of the unmodeled value `owner`. Integer, Boolean and float fields are
// modeled; enums and every other type stay opaque.
fn (g &Generator) opaque_field(owner Value, name string) ?OpaqueField {
	// Generic arguments do not change where a field is declared.
	key := owner.type_name.all_before('[')
	if key == '' || key in g.interfaces { return none }
	if fields := g.structs[key] {
		field := fields[name] or { return none }
		if field.enum_name == '' && (field.typ.is_integer() || field.typ == .boolean
			|| field.typ.is_float()) {
			return OpaqueField{
				typ: field.typ
			}
		}
		if field.typ == .opaque && field.type_text != '' {
			return OpaqueField{
				typ:       .opaque
				type_name: type_key(field.module_name, field.type_text)
			}
		}
		return none
	}
	id := g.struct_nodes[key] or { return none }
	file, _ := g.node_source(g.a.node(id))
	module_name := g.modules[file]
	for field_id in g.a.children_of(g.a.node(id)) {
		field := g.a.node(field_id)
		if field.kind != .field_decl || field.value != name { continue }
		flags := field.generic_params()[0] or { '' }
		// An embedded struct is named by its type, not a field name.
		if flags.contains('e') { return none }
		text := field.typ_text()
		if text == '' { return none }
		opaque := OpaqueField{
			typ:       .opaque
			type_name: type_key(module_name, text)
		}
		if g.enum_key(field, text) != '' { return opaque }
		// A generic parameter such as `T` stays unmodeled, even when a type of
		// the same name exists.
		generics := g.a.node(id).generic_params()
		if generics.len > 0 && type_names(text).any(it in generics) { return opaque }
		typ := g.scalar(field, text) or { return opaque }
		if typ.is_integer() || typ == .boolean || typ.is_float() {
			return OpaqueField{
				typ: typ
			}
		}
		return opaque
	}
	return none
}

// container_kind reports whether an unmodeled type is an array, a map or a
// string, which all have a `len`. `type_key` may have prefixed a module.
fn container_kind(type_name string) string {
	text := container_text(type_name)
	if text.starts_with('[') { return 'array' }
	if text.starts_with('map[') { return 'map' }
	if text == 'string' { return 'string' }
	return ''
}

// container_text drops the module prefix `type_key` added to an array, map or
// string type, as in `mod.[]u8`.
fn container_text(type_name string) string {
	mut text := type_name
	for text != '' {
		if text.starts_with('[') || text.starts_with('map[') || text == 'string' { return text }
		dot := text.index('.') or { return '' }
		prefix := text[..dot]
		if prefix == '' || !prefix.bytes().all(it.is_letter() || it.is_digit() || it == `_`) {
			return ''
		}
		text = text[dot + 1..]
	}
	return ''
}

// opaque_selector reads `.len` or a scalar field of an unmodeled value.
fn (mut g Generator) opaque_selector(node &flat.Node, owner Value, mut state State) !Value {
	if node.value == 'len' && container_kind(owner.type_name) != '' {
		if snapshot := g.snapshot(g.a.child(node, 0), state) {
			return Value{
				typ:  .integer
				term: snapshot.length
			}
		}
		// One length per path and memory epoch, like a snapshot.
		key := '${g.memory_epoch}|${owner.type_name}|${g.source_text(node)}'
		if cached := g.snapshots[key] { return cached }
		half := g.fresh_scalar(g.source_text(node), .integer)
		length := g.define('(bvlshr ${half.term} (_ bv1 ${g.word_bits}))', .integer)
		if root := g.cache_root(g.a.child(node, 0)) {
			g.snapshot_root(root, state)
			g.snapshots[key] = length
		}
		return length
	}
	field := g.opaque_field(owner, node.value) or {
		return g.failure(node, 'field `${node.value}` of an unmodeled value has a type outside the verification model')
	}
	if field.typ == .opaque {
		return g.failure(node, 'field `${node.value}` has a type outside the verification model')
	}
	key := '${g.memory_epoch}|${owner.type_name}|${g.source_text(node)}'
	if cached := g.snapshots[key] { return cached }
	value := g.fresh_scalar(g.source_text(node), field.typ)
	if root := g.cache_root(g.a.child(node, 0)) {
		g.snapshot_root(root, state)
		g.snapshots[key] = value
	}
	return value
}

// is_nil reports whether `id` is `nil` or `unsafe { nil }`.
fn (g &Generator) is_nil(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .nil_literal { return true }
	if node.kind == .block && node.value == 'unsafe' && node.children_count == 1 {
		inner := g.a.child_node(node, 0)
		if inner.kind == .expr_stmt && inner.children_count == 1 {
			return g.is_nil(g.a.child(inner, 0))
		}
		return inner.kind == .nil_literal
	}
	return false
}

// opaque_nil_comparison translates `x == nil` and `x != nil` for an unmodeled
// `x` as a fresh Boolean.
fn (mut g Generator) opaque_nil_comparison(node &flat.Node, state State) ?Value {
	if node.op !in [.eq, .ne] || node.children_count != 2 { return none }
	left := g.a.child(node, 0)
	right := g.a.child(node, 1)
	operand := if g.is_nil(right) {
		left
	} else if g.is_nil(left) {
		right
	} else {
		return none
	}
	g.opaque_operand(operand, state) or { return none }
	return g.fresh_scalar(g.source_text(node), .boolean)
}

// forget_value checks an expression whose value becomes unmodeled, as when it
// is stored in an unmodeled field or cast to a pointer. Unmodeled code can
// later write memory the value points to, so a local array or a local whose
// address is taken escapes.
fn (mut g Generator) forget_value(id flat.NodeId, mut state State) ! {
	if g.is_nil(id) { return }
	if _ := g.opaque_operand(id, state) { return }
	node := g.a.node(id)
	if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
		operand_id := g.a.child(node, 0)
		root := g.address_root(operand_id) or {
			return g.failure(node, 'an address must point into a local variable')
		}
		binding := state.bindings[root] or {
			return g.failure(node, 'an address must point into a local variable')
		}
		if binding.value.typ in [.channel, .worker, .dictionary] {
			return g.failure(node, 'unsupported address of a map or handle')
		}
		if binding.value.typ == .reference {
			g.escaped[binding.value.target] = true
			return
		}
		if binding.value.typ == .opaque { return }
		operand := g.a.node(operand_id)
		if operand.kind != .ident { g.expression(operand_id, mut state)! }
		g.escaped[root] = true
		if operand.kind != .index { g.escaped_headers[root] = true }
		return
	}
	if node.kind == .cast_expr && node.children_count == 1 {
		// A cast between unmodeled types, such as `&u8(voidptr(p))`.
		if g.unmodeled_cast(node) {
			g.forget_value(g.a.child(node, 0), mut state)!
			return
		}
	}
	value := g.expression(id, mut state)!
	if value.typ in [.dictionary, .channel, .worker] {
		// Local maps and handles cannot be refreshed after unseen writes.
		return g.failure(node, 'a map or handle cannot become an unmodeled value')
	}
	if value.typ == .reference {
		g.escaped[value.target] = true
	}
	if value.typ == .array && value.fixed_length < 0 {
		for name, binding in state.bindings {
			if binding.value.typ == .array && binding.value.term == value.term {
				g.escaped[name] = true
			}
		}
	}
}

// unmodeled_cast reports whether a cast targets a type outside the model,
// such as a pointer, a sum type or an alias of a struct, rather than a scalar
// or an interface.
fn (g &Generator) unmodeled_cast(node &flat.Node) bool {
	text := node.value_text()
	if text.starts_with('&') || text in ['voidptr', 'byteptr', 'charptr'] { return true }
	if g.record_type(node, text) != '' { return false }
	if _ := g.scalar(node, text) { return false }
	// Aliases of strings and arrays keep their own rules.
	if _, _ := g.alias_resolution(node, text) { return false }
	return !text.starts_with('[') && text != 'string'
}

// unmodeled_cast_value translates a cast to an unmodeled type.
fn (mut g Generator) unmodeled_cast_value(node &flat.Node, mut state State) !Value {
	g.forget_value(g.a.child(node, 0), mut state)!
	file, _ := g.node_source(node)
	return Value{
		typ:       .opaque
		type_name: type_key(g.modules[file], node.value_text())
	}
}

// raw_pointer translates `s.str` of a string or `a.data` of an array: an
// unmodeled pointer to its bytes. Unmodeled code can write through it, so the
// local that holds the bytes escapes, and so does every array sharing them.
fn (mut g Generator) raw_pointer(node &flat.Node, value Value, state State) Value {
	if root := g.address_root(g.a.child(node, 0)) {
		g.escaped[root] = true
	}
	if value.typ == .array && value.fixed_length < 0 {
		for name, binding in state.bindings {
			if binding.value.typ == .array && binding.value.term == value.term {
				g.escaped[name] = true
			}
		}
	}
	return Value{
		typ:       .opaque
		type_name: if value.typ == .text { 'u8' } else { 'voidptr' }
	}
}

// type_names splits a type such as `map[K]&Node[V]` into its names.
fn type_names(text string) []string {
	mut names := []string{}
	mut start := -1
	for i, c in text {
		if c.is_letter() || c.is_digit() || c == `_` || c == `.` {
			if start < 0 { start = i }
		} else if start >= 0 {
			names << text[start..i]
			start = -1
		}
	}
	if start >= 0 { names << text[start..] }
	return names
}

// snapshot returns the contents of an unmodeled dynamic array of builtin
// scalars, such as a field `b.buf []u8`, as an array value. All reads of the
// same path in one memory epoch share it, so a bound checked against
// `b.buf.len` holds for `b.buf[i]`. A local that copies it can share the
// buffer, so unseen calls refresh it like an escaped local.
fn (mut g Generator) snapshot_root(root string, state State) {
	g.snapshot_roots[root] = true
	// A write to the target of a reference changes paths read through it.
	if binding := state.bindings[root] {
		if binding.value.typ == .reference { g.snapshot_roots[binding.value.target] = true }
	}
}

fn (mut g Generator) snapshot(id flat.NodeId, state State) ?Value {
	node := g.a.node(id)
	if node.kind != .selector { return none }
	owner := g.opaque_operand(id, state) or { return none }
	text := container_text(owner.type_name)
	if !text.starts_with('[]') { return none }
	element_name := text[2..]
	// Elements of other types, such as structs or `T`, are opaque values that
	// keep their type for field reads.
	element := if element_name in snapshot_element_names {
		g.scalar(node, element_name) or { return none }
	} else {
		Scalar.opaque
	}
	key := '${g.memory_epoch}|${owner.type_name}|${g.source_text(node)}'
	if cached := g.snapshots[key] { return cached }
	root := g.cache_root(id) or { return none }
	g.snapshot_root(root, state)
	g.uses_arrays = true
	term := g.fresh_array(element)
	// A fresh length below 2^(w-1) is a nonnegative `int` on every path.
	half := g.fresh_scalar('${g.source_text(node)}.len', Scalar.integer)
	length := g.define('(bvlshr ${half.term} (_ bv1 ${g.word_bits}))', .integer).term
	value := Value{
		typ:          .array
		element_type: element
		term:         term
		length:       length
		fixed_length: -1
		type_name:    owner.type_name
	}
	g.escaped_terms[term] = true
	g.snapshots[key] = value
	return value
}

const snapshot_element_names = ['u8', 'byte', 'u16', 'u32', 'u64', 'i8', 'i16', 'i32', 'i64', 'int',
	'rune', 'bool', 'f32', 'f64']

// may_write reports whether a statement can change memory that a snapshot
// reads: a call, an element or field write, an append, or an assignment to a
// local that roots a snapshot path, such as `b` of `b.buf`.
fn (g &Generator) may_write(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	match node.kind {
		.call, .spawn_expr, .index_assign, .selector_assign, .lock_expr, .asm_stmt, .sql_expr,
		.string_interp {
			return true
		}
		.infix {
			if node.op in [.left_shift, .arrow] { return true }
		}
		.assign, .decl_assign, .postfix {
			// Assignments list their targets and values in pairs; any target can
			// name a snapshot root, and a write through `*p` can reach any memory.
			for index, child in g.a.children_of(node) {
				if node.kind != .postfix && index % 2 == 1 { continue }
				target := g.a.node(child)
				if target.kind == .prefix && target.op == .mul { return true }
				if target.kind in [.ident, .selector, .index, .paren] {
					root := g.address_root(child) or { return true }
					if g.snapshot_roots[root] || g.escaped[root] { return true }
				}
			}
		}
		else {}
	}
	for child in g.a.children_of(node) {
		if g.may_write(child) { return true }
	}
	return false
}

// element_type_name names the element type of an array type such as
// `mod.[]Foo`, keeping the module prefix that `type_key` added.
fn element_type_name(type_name string) string {
	index := type_name.index('[]') or { return '' }
	prefix := type_name[..index]
	element := type_name[index + 2..]
	if element == '' || element.starts_with('[') { return '' }
	if prefix == '' || element.contains('.') || element in builtin_type_names
		|| element == 'string' {
		return element
	}
	return '${prefix}${element}'
}

// fresh_text returns a string of unknown bytes and nonnegative length.
fn (mut g Generator) fresh_text(name string) Value {
	g.uses_arrays = true
	term := g.fresh_array(.unsigned8)
	half := g.fresh_scalar('${name}.len', .integer)
	length := g.define('(bvlshr ${half.term} (_ bv1 ${g.word_bits}))', .integer).term
	return Value{
		typ:          .text
		element_type: .unsigned8
		term:         term
		length:       length
		fixed_length: -1
	}
}

// cache_root names the local that roots a path of plain field selections,
// such as `b` of `b.buf`. Paths with an index, such as `t.nodes[i]`, are not
// cached: the index can change without a write to memory.
fn (g &Generator) cache_root(id flat.NodeId) ?string {
	node := g.a.node(id)
	return match node.kind {
		.ident {
			if node.children_count == 0 { node.value } else { none }
		}
		.paren, .selector {
			if node.children_count == 1 { g.cache_root(g.a.child(node, 0)) } else { none }
		}
		else {
			none
		}
	}
}

// opaque_map_read reads `m[key]` of an unmodeled map: the key is checked, and
// the presence and the value are fresh. A missing key gives the zero value,
// which a fresh value covers.
fn (mut g Generator) opaque_map_read(node &flat.Node, owner Value, mut state State) !Value {
	key := g.a.child(node, 1)
	g.forget_value(key, mut state)!
	present := g.fresh_scalar('${g.source_text(node)} exists', .boolean).term
	value_name := map_value_type_name(owner.type_name)
	value := if value_name == 'string' {
		g.fresh_text(g.source_text(node))
	} else if value_name in snapshot_element_names {
		typ := g.scalar(node, value_name)!
		g.fresh_scalar(g.source_text(node), typ)
	} else {
		Value{
			typ:       .opaque
			type_name: value_name
		}
	}
	return Value{
		...value
		present: present
	}
}

// map_value_type_name names the value type of a map type such as
// `mod.map[string]Foo`, keeping the module prefix that `type_key` added.
fn map_value_type_name(type_name string) string {
	start := type_name.index('map[') or { return '' }
	prefix := type_name[..start]
	mut depth := 0
	for i := start + 3; i < type_name.len; i++ {
		if type_name[i] == `[` {
			depth++
		} else if type_name[i] == `]` {
			depth--
			if depth == 0 {
				value := type_name[i + 1..]
				if value == '' { return '' }
				if prefix == '' || value.contains('.') || value in builtin_type_names
					|| value == 'string' {
					return value
				}
				return '${prefix}${value}'
			}
		}
	}
	return ''
}

// unmodeled_struct_literal translates a literal of a struct the proof does not
// model, such as `Box[int]{ v: x }`, as an opaque value of its type. Field
// values are checked and forgotten. Defaults run at construction, so a
// struct whose defaults can call code or write memory is rejected.
fn (mut g Generator) unmodeled_struct_literal(node &flat.Node, mut state State) !Value {
	file, _ := g.node_source(node)
	type_name := type_key(g.modules[file], node.value_text())
	decl_id := g.struct_nodes[type_name.all_before('[')] or {
		return g.failure(node, 'unsupported struct literal')
	}
	decl := g.a.node(decl_id)
	for field_id in g.a.children_of(decl) {
		field := g.a.node(field_id)
		if field.kind != .field_decl { continue }
		for child in g.a.children_of(field) {
			if g.may_write(child) || g.contains_call_or_init(child) {
				return g.failure(node, 'a struct literal with computed defaults is unsupported')
			}
		}
	}
	for id in g.a.children_of(node) {
		init := g.a.node(id)
		if init.kind != .field_init || init.children_count != 1 {
			return g.failure(init, 'unsupported struct literal field')
		}
		g.forget_value(g.a.child(init, 0), mut state)!
	}
	return Value{
		typ:       .opaque
		type_name: type_name
	}
}

// contains_call_or_init reports whether an expression can run code or allocate,
// such as a call or a struct or array literal with its own defaults.
fn (g &Generator) contains_call_or_init(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.call, .struct_init, .array_init, .map_init, .spawn_expr, .lock_expr, .sql_expr,
		.fn_literal, .lambda_expr] {
		return true
	}
	for child in g.a.children_of(node) {
		if g.contains_call_or_init(child) { return true }
	}
	return false
}
