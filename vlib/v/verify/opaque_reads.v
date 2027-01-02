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
	typ        Scalar
	alias_name string
	type_name  string
	enum_name  string
	pointer    bool
	pointee    string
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

// field_alias names the type alias that a scalar field was declared with, such
// as `time.Duration`, whose methods it has.
fn (g &Generator) field_alias(record string, name string) string {
	id := g.struct_nodes[record] or { return '' }
	for field_id in g.a.children_of(g.a.node(id)) {
		field := g.a.node(field_id)
		if field.kind == .field_decl && field.value == name {
			return g.alias_key(field, field.typ_text())
		}
	}
	return ''
}

// opaque_field returns the declared type of field `name` of the struct type
// of the unmodeled value `owner`. Integer, Boolean and float fields are
// modeled; enums and every other type stay opaque.
fn (g &Generator) opaque_field(owner Value, name string) ?OpaqueField {
	// Generic arguments do not change where a field is declared.
	// A reference such as `&Node[T]` reads the fields of its target.
	key := owner.type_name.trim_left('&').all_before('[')
	if key == '' || key in g.interfaces { return none }
	if key in metadata_types.values() && key !in g.structs { return metadata_field(name) }
	if fields := g.structs[key] {
		if field := fields[name] {
			if field.typ.is_integer() || field.typ == .boolean || field.typ.is_float() {
				// An enum value read from memory can be any value of its backing
				// type; matches over it already allow values outside the members.
				return OpaqueField{
					typ:        field.typ
					alias_name: g.field_alias(key, name)
					enum_name:  field.enum_name
				}
			}
			if field.typ == .text {
				return OpaqueField{
					typ: .text
				}
			}
			if field.typ == .opaque && field.type_text != '' {
				return OpaqueField{
					typ:       .opaque
					type_name: g.type_name_in(field.module_name, field.type_text)
					pointer:   is_pointer_type(field.type_text)
					pointee:   scalar_pointee(field.type_text)
				}
			}
		}
		// A field that the layout does not model is found in the declaration.
	}
	id := g.struct_nodes[key] or { return none }
	file, _ := g.node_source(g.a.node(id))
	module_name := g.modules[file]
	mut embedded := []string{}
	for field_id in g.a.children_of(g.a.node(id)) {
		field := g.a.node(field_id)
		if field.kind != .field_decl { continue }
		if field.value != name {
			flags := field.generic_params()[0] or { '' }
			if flags.contains('e') && field.typ_text() != '' { embedded << field.typ_text() }
			continue
		}
		flags := field.generic_params()[0] or { '' }
		// An embedded struct is named by its type, as `x.Log`; its value is
		// unmodeled.
		if flags.contains('e') {
			text := field.typ_text()
			if text == '' { return none }
			return OpaqueField{
				typ:       .opaque
				type_name: g.type_name_in(module_name, text)
			}
		}
		text := field.typ_text()
		if text == '' { return none }
		// A generic parameter such as `T` never names a type, even when a type
		// of the same name exists; `[]T` still has a length.
		generics := g.a.node(id).generic_params()
		generic := generics.len > 0 && type_names(text).any(it in generics)
		opaque := OpaqueField{
			typ:       .opaque
			pointer:   is_pointer_type(text)
			pointee:   scalar_pointee(text)
			type_name: g.type_name_in(module_name, if generic {
				instance_type(text, generics, owner.type_name)
			} else {
				text
			})
		}
		if generic { return opaque }
		enum_name := g.enum_key(field, text)
		if enum_name != '' {
			typ := g.scalar(field, text) or { return opaque }
			if !typ.is_integer() { return opaque }
			return OpaqueField{
				typ:       typ
				enum_name: enum_name
			}
		}
		typ := g.scalar(field, text) or { return opaque }
		if typ.is_integer() || typ == .boolean || typ.is_float() || typ == .text {
			return OpaqueField{
				typ:        typ
				alias_name: g.alias_key(field, text)
			}
		}
		return opaque
	}
	// V promotes the fields of an embedded struct, as `c.sock.handle` from
	// `Socket` in `TcpSocket`; V rejects ambiguous promotions.
	for text in embedded {
		inner := Value{
			typ:       .opaque
			type_name: g.type_name_in(module_name, text)
		}
		if found := g.opaque_field(inner, name) { return found }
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

// opaque_index reads an element of an unmodeled array, map or string that is not a
// local or a field of one, such as `rows[0]` of `rows := grid[n]`, or of a pointer.
fn (mut g Generator) opaque_index(node &flat.Node, owner Value, mut state State) !Value {
	kind := container_kind(owner.type_name)
	if owner.pointer {
		// `p[i]` of `p &Foo` reads unmodeled memory in `unsafe` code, without a
		// check of the index.
		target := owner.type_name.trim_string_left('&')
		if target in ['', 'voidptr', 'byteptr', 'charptr'] || (kind != '' && target != 'string') {
			if g.in_contract || g.constant_stack.len > 0 {
				return g.failure(node, 'the target type of this pointer is unknown')
			}
			// Raw memory, or an array or a map behind the pointer.
			return g.unknown_index(node, mut state)
		}
		index := g.position(g.a.child(node, 1), mut state)!
		if !index.typ.is_integer() {
			return g.failure(node, 'an element index must be an integer')
		}
		return g.unknown_value(node, target)
	}
	if kind == 'map' {
		found := g.opaque_map_read(node, owner, mut state)!
		return Value{
			...found
			present: ''
		}
	}
	if kind != 'array' {
		if g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'indexing requires an array or string')
		}
		// A map or an array of a type that is not known here. A missing key of a map
		// runs the defaults of a struct value; an array has bounds.
		return g.unknown_index(node, mut state)
	}
	count := container_text(owner.type_name)[1..].all_before(']')
	length := g.unmodeled_length(node, owner, state)!
	g.checked_index(node, Value{ ...owner, length: length }, mut state)!
	return g.unknown_value(node, element_type_name(owner.type_name.replace_once('[${count}]', '[]')))
}

fn (mut g Generator) unknown_index(node &flat.Node, mut state State) !Value {
	index := g.forgotten_value(g.a.child(node, 1), mut state)!
	if index.typ.is_integer() || index.typ == .opaque {
		fits := g.open_goal(node, 'element index is in bounds', '${g.source_text(node)} exists', mut
			state)
		state.path = g.path_and(state.path, fits)
	}
	g.unseen_effect(node, false, mut state)!
	return Value{ typ: .opaque }
}

// unmodeled_length gives the length of the unmodeled array that `node` indexes.
fn (mut g Generator) unmodeled_length(node &flat.Node, owner Value, state State) !string {
	count := container_text(owner.type_name)[1..].all_before(']')
	if count == '' { return g.unknown_length(node, owner, state) }
	if !count.bytes().all(it.is_digit()) || count.len > 9 {
		if g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'fixed array lengths must be nonnegative decimal constants')
		}
		return g.unknown_length(node, owner, state)
	}
	return '(_ bv${count} ${g.word_bits})'
}

// unknown_length gives the length of an unmodeled array: one value for every read
// of the same expression while no code can change it.
fn (mut g Generator) unknown_length(node &flat.Node, owner Value, state State) string {
	array := g.a.child(node, 0)
	if length := g.constant_array_length(array, owner, state) { return length }
	key := '${g.read_key(owner, g.a.node(array))}.len'
	if cached := g.snapshots[key] { return cached.term }
	half := g.fresh_scalar('${g.source_text(g.a.node(array))}.len', .integer)
	length := g.define('(bvlshr ${half.term} (_ bv1 ${g.word_bits}))', .integer)
	if root := g.cache_root(array) {
		g.snapshot_root(root, state)
		g.snapshots[key] = length
	}
	return length.term
}

// constant_array_length gives the length of an unmodeled array constant, such as `os.args`.
// V code cannot append to a constant or replace it, so all reads in a function give the same
// length, as `current_constant` does for the other arrays.
fn (mut g Generator) constant_array_length(array_id flat.NodeId, owner Value, state State) ?string {
	if owner.pointer || container_kind(owner.type_name) != 'array' { return none }
	array := g.a.node(array_id)
	file, _ := g.node_source(array)
	mut scope := g.modules[file]
	if array.kind == .selector && array.children_count == 1 {
		name := g.a.child_node(array, 0)
		if name.kind != .ident || name.children_count != 0 || name.value in state.bindings {
			return none
		}
		scope = g.file_imports[file][name.value] or { return none }
	} else if array.kind != .ident || array.children_count != 0 || array.value in state.bindings {
		return none
	}
	id := g.module_constants[scope][array.value] or { return none }
	if int(id) < 0 || int(id) >= g.a.nodes.len { return none }
	key := 'length of ${int(id)}'
	if known := g.constant_values[key] { return known.term }
	length := g.fresh_length('${g.source_text(array)}.len')
	g.constant_values[key] = Value{
		typ:  .integer
		term: length
	}
	return length
}

// read_key names a read of unmodeled memory. The same spelling reads the same
// value until the next write, within one function and one element `it`.
fn (g &Generator) read_key(owner Value, node &flat.Node) string {
	return g.path_read_key(node, owner.type_name, g.source_text(node))
}

fn (g &Generator) path_read_key(node &flat.Node, type_name string, path string) string {
	it_scope := if g.it_scope != '' && g.names_element(node) { g.it_scope } else { '' }
	return '${g.memory_epoch}|${g.read_scope}|${it_scope}|${type_name}|${path}'
}

fn (g &Generator) names_element(node &flat.Node) bool {
	if node.kind == .ident && node.value in g.it_names { return true }
	return g.a.children_of(node).any(int(it) >= 0 && int(it) < g.a.nodes.len
		&& g.names_element(g.a.node(it)))
}

// unknown_value gives any value of a named type.
fn (mut g Generator) unknown_value(node &flat.Node, type_name string) !Value {
	if type_name == 'string' { return g.fresh_text(g.source_text(node)) }
	if type_name in snapshot_element_names {
		return g.fresh_scalar(g.source_text(node), g.scalar(node, type_name)!)
	}
	return Value{
		typ:       .opaque
		type_name: type_name.trim_string_left('&')
		pointer:   is_pointer_type(type_name)
		pointee:   scalar_pointee(type_name)
	}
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
		if length := g.constant_array_length(g.a.child(node, 0), owner, state) {
			return Value{
				typ:  .integer
				term: length
			}
		}
		// One length per path and memory epoch, like a snapshot.
		key := g.read_key(owner, node)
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
		if !g.in_contract && g.constant_stack.len == 0 {
			// A field of a type that is not known here, as below `x is T`.
			return Value{ typ: .opaque }
		}
		return g.failure(node, 'field `${node.value}` of an unmodeled value has a type outside the verification model')
	}
	if field.typ == .text {
		// A string field, as `attr.name`, is a string of unknown bytes.
		return g.fresh_text(g.source_text(node))
	}
	if field.typ == .opaque {
		// A field of another unmodeled type, such as `state.tx`, is itself an
		// unmodeled value.
		return Value{
			typ:       .opaque
			type_name: field.type_name
			pointer:   field.pointer
			pointee:   field.pointee
		}
	}
	key := g.read_key(owner, node)
	if cached := g.snapshots[key] { return cached }
	value := Value{
		...g.fresh_scalar(g.source_text(node), field.typ)
		enum_name:  field.enum_name
		alias_name: field.alias_name
	}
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

// is_pointer_type reports whether an unmodeled value of this type is a
// pointer, whose arithmetic and comparisons run no code.
fn is_pointer_type(type_name string) bool {
	return type_name.starts_with('&') || type_name in ['voidptr', 'byteptr', 'charptr']
}

// is_plain_pointer reports whether an unmodeled value is a pointer to a
// builtin scalar, such as `&u8` or `voidptr`, whose comparison runs no
// operator overload.
fn is_plain_pointer(value Value) bool {
	return value.typ == .opaque && value.pointer && (value.type_name in ['voidptr', 'byteptr',
		'charptr']
		|| (value.type_name in builtin_type_names && value.type_name != 'string'))
}

// type_check translates `x is T` of an unmodeled value as a fresh Boolean.
// V smart-casts `x` where the check holds, which changes which method a call
// on it names, so later method calls on that local are rejected.
fn (mut g Generator) type_check(node &flat.Node, mut state State) !Value {
	if node.children_count != 1 { return g.failure(node, 'unsupported type check') }
	operand := g.a.child(node, 0)
	mut plain := operand
	if g.a.node(operand).is_mut && g.a.node(operand).kind == .prefix {
		plain = g.a.child(g.a.node(operand), 0)
	}
	if g.opaque_operand(operand, state) == none {
		if g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'type checks require an unmodeled local or field')
		}
		// Only a local or a field is smart-cast, not a call such as `ctx.err()`.
		saved := g.mut_place_id
		mut place := plain
		for g.a.node(place).kind == .selector && g.a.node(place).children_count == 1
			&& !g.a.node(place).is_mut {
			place = g.a.child(g.a.node(place), 0)
		}
		if g.a.node(place).is_mut { g.mut_place_id = int(place) }
		defer(fn) { g.mut_place_id = saved }
		value := g.forgotten_value(plain, mut state)!
		if value.typ !in [.opaque, .record] {
			return g.failure(node, 'type checks require an unmodeled local or field')
		}
	}
	if root := g.address_root(plain) { g.smart_cast_roots[root] = true }
	return g.fresh_scalar(g.source_text(node), .boolean)
}

// type_assertion translates `x as T`. V panics where `x` holds another type,
// and nothing here shows which one it holds.
fn (mut g Generator) type_assertion(node &flat.Node, mut state State) !Value {
	target := node.value_text()
	if node.children_count != 1 || target == '' || g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'unsupported type assertion')
	}
	value := g.forgotten_value(g.a.child(node, 0), mut state)!
	if value.typ == .void || value.interface_name != '' {
		return g.failure(node, 'type assertions require an unmodeled value')
	}
	file, _ := g.node_source(node)
	if g.checked_type(g.modules[file], target, true) {
		return g.failure(node, 'assertions of a checked type are unsupported')
	}
	label := '${g.source_text(g.a.child_node(node, 0))} as ${target}'
	holds := g.fresh_scalar('${label} holds', .boolean)
	g.safety(g.a.child_node(node, 0), '`${label}` holds', holds.term, mut state)
	return g.fresh_of_type(node, g.type_name_in(g.modules[file], target), label)
}

// scalar_pointee returns `T` for a pointer type `&T` to a builtin scalar,
// whose elements `p[i]` read as values of `T`.
fn scalar_pointee(type_text string) string {
	if !type_text.starts_with('&') { return '' }
	pointee := type_text[1..]
	return if pointee.trim_left('&') in builtin_type_names && pointee.trim_left('&') != 'string' {
		pointee
	} else {
		''
	}
}

fn (g &Generator) is_zero_literal(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return node.kind == .int_literal && node.value == '0' && node.children_count == 0
}

// opaque_nil_comparison translates `x == nil` and `x != nil` for an unmodeled
// `x` as a fresh Boolean.
fn (mut g Generator) opaque_nil_comparison(node &flat.Node, state State) ?Value {
	if node.op !in [.eq, .ne] || node.children_count != 2 { return none }
	left := g.a.child(node, 0)
	right := g.a.child(node, 1)
	// V also compares pointers with the literal `0`, as in `node == 0`.
	operand := if g.is_nil(right) || g.is_zero_literal(right) {
		left
	} else if g.is_nil(left) || g.is_zero_literal(left) {
		right
	} else {
		return none
	}
	// A reference can be nil too; the proof assumes its target exists only
	// where it is dereferenced.
	operand_node := g.a.node(operand)
	is_reference := operand_node.kind == .ident && operand_node.children_count == 0
		&& (state.bindings[operand_node.value] or { Binding{} }).value.typ == .reference
	// A global pointer compared with nil is unknown too.
	is_global := operand_node.kind == .ident && operand_node.children_count == 0
		&& operand_node.value !in state.bindings
		&& g.global_kind(operand_node, operand_node.value) == 'opaque'
	if !is_reference {
		value := g.opaque_operand(operand, state) or { Value{ typ: .void } }
		if value.typ == .void && !is_global { return none }
		// A number of an alias type can overload the comparison with `0`.
		if !g.is_nil(left) && !g.is_nil(right) && !value.pointer
			&& !is_pointer_type(value.type_name) {
			return none
		}
	}
	return g.fresh_scalar(g.source_text(node), .boolean)
}

// forget_value checks an expression whose value becomes unmodeled, as when it
// is stored in an unmodeled field or cast to a pointer. Unmodeled code can
// later write memory the value points to, so a local array or a local whose
// address is taken escapes.
fn (mut g Generator) forget_value(id flat.NodeId, mut state State) ! {
	g.forgotten_value(id, mut state)!
}

// forgotten_value is `forget_value`, and returns the value with what is known
// about its type.
fn (mut g Generator) forgotten_value(id flat.NodeId, mut state State) !Value {
	address := Value{
		typ:     .opaque
		pointer: true
	}
	if g.is_nil(id) { return address }
	// An enum member, as `.implicit`, is a constant with no effects.
	if g.a.node(id).kind == .enum_val { return Value{ typ: .integer } }
	if value := g.opaque_operand(id, state) { return value }
	inner := g.unwrap_value(id)
	if inner != id {
		return g.forgotten_value(inner, mut state)!
	}
	node := g.a.node(id)
	if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
		operand_id := g.a.child(node, 0)
		if g.a.node(operand_id).kind == .struct_init { return g.expression(id, mut state)! }
		if g.a.node(operand_id).kind == .assoc && !g.in_contract && g.constant_stack.len == 0 {
			return g.forgotten_value(operand_id, mut state)!.address()
		}
		if g.a.node(g.unwrap_value(operand_id)).kind == .as_expr && !g.in_contract
			&& g.constant_stack.len == 0 {
			return g.variant_address(node, operand_id, mut state)!
		}
		if g.is_global_address(operand_id, state) { return address }
		if g.is_outside_address(operand_id, state) {
			g.outside_address(node, operand_id, mut state)!
			return address
		}
		root := g.address_root(operand_id) or {
			if g.is_unmodeled_target(operand_id, state) {
				// `&(*p).next` points into the memory behind an unmodeled pointer.
				g.expression(operand_id, mut state)!
				return address
			}
			return g.failure(node, 'an address must point into a local variable')
		}
		binding := state.bindings[root] or {
			return g.failure(node, 'an address must point into a local variable')
		}
		if binding.value.typ in [.channel, .worker, .dictionary] {
			if binding.value.typ == .dictionary { g.map_overflow = true }
			return g.failure(node, 'unsupported address of a map or handle')
		}
		if binding.value.typ in [.reference, .opaque] && g.has_index(operand_id) {
			// V checks the indexes of `&s.items[i]`, and evaluates them.
			g.expression(operand_id, mut state)!
		}
		if binding.value.typ == .reference {
			if g.a.node(g.unwrap_value(operand_id)).kind == .ident {
				// A write through `&r` could point `r` to another object.
				return g.failure(node, 'the address of a reference is unsupported')
			}
			g.escaped[binding.value.target] = true
			return address
		}
		if binding.value.typ == .opaque { return address }
		operand := g.a.node(operand_id)
		if operand.kind != .ident { g.expression(operand_id, mut state)! }
		g.escaped[root] = true
		if operand.kind != .index { g.escaped_headers[root] = true }
		return address
	}
	if node.kind == .cast_expr && node.children_count == 1 {
		// A cast between unmodeled types, such as `&u8(voidptr(p))`.
		if g.unmodeled_cast(node) {
			return g.unmodeled_cast_value(node, mut state)!
		}
	}
	g.forward_arrays(id, state)!
	value := g.expression(id, mut state)!
	// Code that later receives the struct assumes its invariant.
	if value.typ == .record { g.record_invariant(node, value, mut state, false)! }
	if value.typ == .dictionary && node.kind == .map_init {
		// A new map, which no local names.
		return Value{ typ: .opaque, type_name: value.type_name }
	}
	if value.typ in [.dictionary, .channel, .worker] {
		if value.typ == .dictionary { g.map_overflow = true }
		// Local maps and handles cannot be refreshed after unseen writes.
		return g.failure(node, 'a map or handle cannot become an unmodeled value')
	}
	g.escape_value(value, state)
	return value
}

// is_unmodeled_target reports whether a place is a field of `*p` for an unmodeled pointer `p`.
fn (g &Generator) is_unmodeled_target(id flat.NodeId, state State) bool {
	if g.in_contract || g.constant_stack.len > 0 { return false }
	mut node := g.a.node(g.unwrap_value(id))
	if node.kind != .selector { return false }
	for node.kind in [.selector, .paren] && node.children_count == 1 {
		node = g.a.node(g.unwrap_value(g.a.child(node, 0)))
	}
	if node.kind != .prefix || node.op != .mul || node.children_count != 1 { return false }
	pointer := g.opaque_operand(g.a.child(node, 0), state) or { return false }
	return pointer.pointer
}

// is_outside_address reports whether `&x` of the operand `x` points to memory that no
// local names: into a constant or a global, or into what a pointer cast or a call gives.
fn (g &Generator) is_outside_address(id flat.NodeId, state State) bool {
	if g.in_contract || g.constant_stack.len > 0 { return false }
	mut node := g.a.node(g.unwrap_value(id))
	for node.kind in [.index, .selector] && node.children_count > 0 {
		if node.kind == .index && (node.children_count != 2 || node.value != '') { return false }
		node = g.a.node(g.unwrap_value(g.a.child(node, 0)))
	}
	if node.kind == .ident {
		return node.children_count == 0 && node.value !in state.bindings && node.value != 'C'
	}
	return node.kind in [.call, .cast_expr]
}

// outside_address evaluates the operand of such an address for its goals. `&T(p)`
// casts the pointer `p`.
fn (mut g Generator) outside_address(node &flat.Node, id flat.NodeId, mut state State) ! {
	operand := g.a.node(id)
	if operand.kind == .cast_expr && operand.children_count == 1 {
		g.forget_value(g.a.child(operand, 0), mut state)!
		return
	}
	if operand.kind == .call {
		callee := g.a.child_node(operand, 0)
		if operand.children_count != 2 || callee.kind == .selector
			|| g.is_function_name(callee) {
			return g.failure(node, 'an address must point into a local variable')
		}
		// `&Slot[T](p)`: a cast to a type.
		g.forget_value(g.a.child(operand, 1), mut state)!
		return
	}
	g.expression(id, mut state)!
	// Code that gets the address of a constant can write it, and only the elements
	// of a constant array are unknown then.
	mut root := g.unwrap_value(id)
	for g.a.node(root).kind in [.index, .selector] {
		owner := g.unwrap_value(g.a.child(g.a.node(root), 0))
		inner := g.a.node(owner)
		if inner.kind == .ident && inner.value in g.file_imports[g.node_source_file(inner)] {
			break
		}
		root = owner
	}
	if g.a.node(root).kind !in [.ident, .selector] || g.is_global_address(root, state) { return }
	if g.expression(root, mut state)!.typ !in [.opaque, .array] {
		return g.failure(node, 'the address of a constant is unsupported')
	}
}

fn (g &Generator) is_function_name(callee &flat.Node) bool {
	mut name := callee.value
	if callee.kind == .index && callee.children_count > 0 { name = g.a.child_node(callee, 0).value }
	name = name.all_before('[')
	module_name := g.modules[g.node_source_file(callee)]
	return name == '' || name in g.signatures || name in g.functions
		|| qualified_function(module_name, name) in g.signatures
		|| qualified_function(module_name, name) in g.functions
}

// has_index reports whether an operand of `&` contains an index.
fn (g &Generator) has_index(id flat.NodeId) bool {
	node := g.a.node(id)
	return node.kind == .index || g.a.children_of(node).any(g.has_index(it))
}

// escape_value marks the locals that an evaluated value can point to as
// escaped, once the value is stored in unmodeled memory.
fn (mut g Generator) escape_value(value Value, state State) {
	if value.typ == .reference {
		g.escaped[value.target] = true
	}
	// An array or a string shares its bytes; code can write them later.
	if (value.typ == .array && value.fixed_length < 0) || value.typ == .text {
		for name, binding in state.bindings {
			if binding.value.typ == value.typ && binding.value.term == value.term {
				g.escaped[name] = true
			}
		}
	}
}

// The first element has already been checked. An array alias can be a
// modeled parameter or an opaque value such as a cast or a local.
fn (mut g Generator) unmodeled_array_literal(node &flat.Node, fixed bool, first Value, mut state State) !Value {
	array := g.unmodeled_array_literal_from(node, fixed, g.a.children_of(node)[1..],
		first.typ == .text, mut state)!
	// A cast such as Item(false) fixes the element type even after slicing.
	if node.typ == 0 && first.typ == .opaque && !first.pointer
		&& first.type_name in g.boxed_types && g.a.child_node(node, 0).kind == .cast_expr {
		size := if fixed { array.fixed_length.str() } else { '' }
		return Value{ ...array, type_name: '[${size}]${first.type_name}' }
	}
	// A slice of a fixed array is dynamic. Remember that its elements are rows
	// without assuming the element type needed to check writes inside a row.
	rows := if node.typ != 0 {
		g.is_row_type(g.record_literal_element(node))
	} else {
		first.typ == .array || (first.typ == .opaque && !first.pointer && g.is_row_type(first.type_name))
	}
	return Value{ ...array, inferred_rows: rows }
}

fn (mut g Generator) unmodeled_array_literal_from(node &flat.Node, fixed bool, rest []flat.NodeId, strings bool, mut state State) !Value {
	for child in rest {
		g.forget_value(child, mut state)!
	}
	count := g.a.children_of(node).len
	// A string payload can also initialize an interface element.
	string_elements := strings && (node.typ == 0 || fixed_literal_element(node) == 'string')
	g.uses_arrays = true
	return Value{
		typ:          .array
		element_type: .opaque
		term:         g.fresh_array(.opaque)
		length:       '(_ bv${count} ${g.word_bits})'
		fixed_length: if fixed { count } else { -1 }
		type_name:    if string_elements { '[]string' } else { '' }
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
		type_name: g.type_name_at(file, node.value_text())
		pointer:   is_pointer_type(node.value_text())
		pointee:   scalar_pointee(node.value_text())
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
		pointer:   true
		pointee:   if value.typ == .text { 'u8' } else { '' }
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

// Calls can change shared elements, but the copied array header belongs
// to the local record until its address is exposed.
fn (g &Generator) has_current_array_lengths(root string, binding Binding) bool {
	return binding.array_lengths.len > 0 && (binding.array_epoch == g.memory_epoch
		|| (!binding.is_mut && !g.escaped[root] && !g.escaped_headers[root]))
}

fn (mut g Generator) snapshot(id flat.NodeId, state State) ?Value {
	node := g.a.node(id)
	if node.kind != .selector { return none }
	owner := g.opaque_operand(id, state) or { return none }
	text := container_text(owner.type_name)
	if !text.starts_with('[]') { return none }
	root := g.cache_root(id) or { return none }
	key := g.read_key(owner, node)
	if cached := g.snapshots[key] { return cached }
	mut length := ''
	binding := state.bindings[root]
	if g.has_current_array_lengths(root, binding) {
		path := g.field_key(id) or { '' }
		for field in binding.array_lengths {
			if field.name == path {
				length = field.length
				break
			}
		}
	}
	value := g.array_field_snapshot(node, owner.type_name, length)?
	g.snapshot_root(root, state)
	g.snapshots[key] = value
	return value
}

// Only local paths can reuse a snapshot. Each evaluation of a temporary
// record gets fresh elements, even if the literal fixes its field length.
fn (mut g Generator) array_field_snapshot(node &flat.Node, type_name string, known_length string) ?Value {
	text := container_text(type_name)
	element_name := text[2..]
	// Elements of other types, such as structs or `T`, are opaque values that
	// keep their type for field reads.
	element := if element_name in snapshot_element_names {
		g.scalar(node, element_name) or { return none }
	} else {
		Scalar.opaque
	}
	mut length := known_length
	g.uses_arrays = true
	term := g.fresh_array(element)
	if length == '' { length = g.fresh_length('${g.source_text(node)}.len') }
	value := Value{
		typ:          .array
		element_type: element
		term:         term
		length:       length
		fixed_length: -1
		type_name:    type_name
	}
	g.escaped_terms[term] = true
	return value
}

// Inspect the syntax of a temporary after evaluating it. Never run a
// receiver, an argument or an initializer again to learn its length.
fn (mut g Generator) temporary_array_field_length(id flat.NodeId, state State) ?string {
	mut path := []string{}
	mut current := id
	for g.a.node(current).kind == .selector {
		field := g.a.node(current)
		if field.children_count != 1 { return none }
		path << field.value
		current = g.unwrap_value(g.a.child(field, 0))
	}
	owner := g.a.node(current)
	if owner.kind == .call && owner.children_count > 0 {
		callee_id := g.a.child(owner, 0)
		callee := g.a.node(callee_id)
		target := if callee.kind == .ident && callee.children_count == 0
			&& callee.value !in state.bindings {
			callee.value
		} else {
			g.method_targets[int(callee_id)] or { return none }
		}
		function := g.functions[target] or { return none }
		if function.result_type != .record || function.body.len != 1 || function.return_mode != ''
			|| target in g.override_groups || g.conditional_functions[target] {
			return none
		}
		ret := g.a.node(function.body[0])
		if ret.kind != .return_stmt || ret.children_count != 1 { return none }
		current = g.unwrap_value(g.a.child(ret, 0))
	}
	for path.len > 0 {
		literal := g.a.node(current)
		if literal.kind != .struct_init || literal.op != .none { return none }
		record := g.record_type(literal, literal.value_text())
		if record == '' { return none }
		children := g.a.children_of(literal)
		names := g.initialized_fields(record, children)
		index := names.index(path.last())
		if index < 0 {
			mut defaults := []ArrayFieldLength{}
			g.collect_field_defaults(record, map[string]bool{}, '', 0, mut defaults)
			key := path.reverse().join('.')
			for field in defaults {
				if field.name == key { return field.length }
			}
			return none
		}
		init := g.a.node(children[index])
		if init.kind != .field_init || init.children_count != 1 { return none }
		current = g.unwrap_value(g.a.child(init, 0))
		path.pop()
	}
	// A local or parameter can shadow a module constant in a spread or len.
	return g.literal_array_length_term(g.a.node(current), '', [])
}

const snapshot_element_names = ['u8', 'byte', 'u16', 'u32', 'u64', 'i8', 'i16', 'i32', 'i64', 'int',
	'rune', 'bool', 'f32', 'f64']

// may_write reports whether a statement can change memory that a snapshot
// reads: a call, an element or field write, an append, or an assignment to a
// local that roots a snapshot path, such as `b` of `b.buf`.
fn (g &Generator) may_write(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if runs_type_defaults(node) { return true }
	if node.kind == .index && node.value == '' && g.overloads['[]'] { return true }
	match node.kind {
		.call, .spawn_expr, .index_assign, .selector_assign, .lock_expr, .asm_stmt, .sql_expr,
		.string_interp, .select_stmt {
			return true
		}
		.infix {
			if node.op in [.left_shift, .arrow] { return true }
		}
		.prefix {
			// Other threads run while the program waits for a value.
			if node.op == .arrow { return true }
		}
		.assign, .decl_assign, .postfix {
			// Assignments list their targets and values in pairs; any target can
			// name a snapshot root, and a write through `*p` can reach any memory.
			for index, child in g.a.children_of(node) {
				if node.kind != .postfix && index % 2 == 1 { continue }
				target := g.a.node(child)
				if target.kind == .prefix && target.op == .mul { return true }
				if target.kind in [.selector, .index, .paren] && node.kind != .decl_assign {
					// The object can be reached by another pointer too.
					return true
				}
				if target.kind == .ident {
					if g.snapshot_roots[target.value] || g.escaped[target.value] { return true }
					// The caller of a function can hold a pointer to what it passes as
					// `mut`. An expanded body has its own names for such parameters.
					if node.kind != .decl_assign && (g.inline_exit.active
						|| g.entry_bindings[target.value].is_mut) {
						return true
					}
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

// element_brackets finds the `[]` of an array type, or the `[3]` that starts a fixed one,
// also after a module name.
fn element_brackets(type_name string) ?(int, int) {
	open := type_name.index('[') or { return none }
	if open == 0 || type_name[open - 1] == `.` {
		length := type_name[open + 1..].all_before(']')
		if length != '' && length.bytes().all(it.is_digit()) { return open, open + length.len + 2 }
	}
	index := type_name.index('[]') or { return none }
	return index, index + 2
}

// element_type_name names the element type of an array type such as
// `mod.[]Foo`, keeping the module prefix that `type_key` added.
fn element_type_name(type_name string) string {
	index, end := element_brackets(type_name) or { return '' }
	prefix := type_name[..index]
	element := type_name[end..]
	if element == '' { return '' }
	// A nested array keeps the prefix, as `mod.[]Foo`, so that its own
	// elements name `mod.Foo`.
	if element.starts_with('[') { return '${prefix}${element}' }
	if prefix == '' || element.starts_with(unresolved_type)
		|| element.all_before('[').contains('.') || element in builtin_type_names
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
// such as `b` of `b.buf` or `b.rows[0]`. Paths with another index, such as
// `t.nodes[i]`, are not cached: the index can change without a write to memory.
fn (g &Generator) cache_root(id flat.NodeId) ?string {
	node := g.a.node(id)
	return match node.kind {
		.ident {
			// A global can change between any two reads, by another thread too.
			if node.children_count == 0 && g.global_kind(node, node.value) == '' {
				node.value
			} else {
				none
			}
		}
		.paren, .selector {
			if node.children_count == 1 { g.cache_root(g.a.child(node, 0)) } else { none }
		}
		.index {
			if node.children_count == 2 && node.value == '' && node.op == .none
				&& g.a.child_node(node, 1).kind == .int_literal {
				g.cache_root(g.a.child(node, 0))
			} else {
				none
			}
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
	// A missing key gives the zero value; a struct value runs its defaults.
	if value_name !in snapshot_element_names && value_name != 'string'
		&& container_kind(value_name) == '' {
		g.unseen_effect(node, false, mut state)!
	}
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

// map_key_type_name names the key type of a map type such as
// `mod.map[Key]int`, keeping the module prefix that `type_key` added.
fn map_key_type_name(type_name string) string {
	start := type_name.index('map[') or { return '' }
	prefix := type_name[..start]
	mut depth := 0
	for i := start + 3; i < type_name.len; i++ {
		if type_name[i] == `[` {
			depth++
		} else if type_name[i] == `]` {
			depth--
			if depth == 0 {
				key := type_name[start + 4..i]
				if key == '' { return '' }
				if prefix == '' || key.all_before('[').contains('.') || key in builtin_type_names
					|| key == 'string' {
					return key
				}
				return '${prefix}${key}'
			}
		}
	}
	return ''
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
				if prefix == '' || value.all_before('[').contains('.')
					|| value in builtin_type_names || value == 'string' {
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
	mut type_name := g.type_name_in(g.modules[file], node.value_text())
	if type_name.all_before('[') !in g.struct_nodes && type_name !in g.union_nodes
		&& type_name !in g.aliases && type_name !in g.nested_structs
		&& node.value_text().all_before('[') in g.struct_nodes {
		// A struct of `builtin`, as `Error{}`.
		type_name = node.value_text()
	}
	if container_text(type_name) == 'string' && 'string' in g.struct_nodes {
		return g.string_header(node, mut state)
	}
	resolved := g.resolved_type_text(g.modules[file], node.value_text())
	if node.value_text() in g.current_generics || node.value_text().starts_with('chan ') {
		// `T{}` runs the defaults of any struct, which can have an invariant.
		is_channel := node.value_text().starts_with('chan ')
		if is_channel && node.children_count == 1 && !g.in_contract && g.constant_stack.len == 0
			&& !g.declares_checked_types() {
			return g.unmodeled_channel(node, mut state)
		}
		if g.in_contract || g.constant_stack.len > 0 || node.children_count > 1
			|| (is_channel && node.children_count == 1
				&& g.a.child_node(g.a.child_node(node, 0), 0).kind != .int_literal)
			|| (!is_channel && (node.children_count > 0 || g.declares_checked_types())) {
			if !is_channel && !g.in_contract && g.constant_stack.len == 0
				&& !g.declares_checked_types() {
				return g.unknown_struct_literal(node, type_name, true, mut state)
			}
			return g.failure(node, 'unsupported struct literal')
		}
		if !is_channel { g.unseen_effect(node, true, mut state)! }
		return Value{
			typ:       .opaque
			type_name: type_name
		}
	}
	base := type_name.all_before('[')
	// `Error{}`: a struct that no file of the program declares is one of `builtin`.
	is_builtin := !node.value_text().contains('.') && base !in g.struct_nodes
		&& base !in g.union_nodes && base !in g.aliases && base !in g.interfaces
		&& base !in g.ambiguous_structs
	if ((base in g.nested_structs && base !in g.ambiguous_structs) || is_builtin) && base !in g.struct_nodes && !g.in_contract
		&& g.constant_stack.len == 0 && !g.declares_checked_types() {
		return g.unknown_struct_literal(node, type_name, true, mut state)
	}
	if shape := g.array_alias_shape(node) {
		array := g.initialized_array(node, shape.element_type, -1, mut state)!
		return Value{ ...shape, term: array.term, length: array.length }
	}
	if node.children_count == 0 && type_name in g.aliases && !g.in_contract
		&& g.aliases[type_name].starts_with('[') && !g.declares_checked_types() {
		// `UUID{}` of `type UUID = [16]u8`
		g.unseen_effect(node, true, mut state)!
		return Value{
			typ:       .opaque
			type_name: type_name
		}
	}
	if is_c_type(node.value_text()) || is_c_type(resolved) {
		// A struct that C declares: the literal sets fields and zeroes the rest.
		return g.unknown_struct_literal(node, resolved, false, mut state)
	}
	declared := if type_name in g.aliases && resolved.all_before('[') in g.struct_nodes {
		// `Upstream{ ... }` of `type Upstream = driver.Upstream`
		resolved.all_before('[')
	} else {
		type_name.all_before('[')
	}
	decl_id := g.struct_nodes[declared] or {
		g.union_nodes[type_name] or {
			if g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() {
				return g.failure(node, 'unsupported struct literal')
			}
			// No loaded file declares the type.
			return g.unknown_struct_literal(node, type_name, true, mut state)
		}
	}
	// V checks the range of a field value, which no obligation would cover.
	decl_file, _ := g.node_source(g.a.node(decl_id))
	if g.mentions_range(g.modules[file], node.value_text())
		|| g.a.children_of(g.a.node(decl_id)).any(g.a.node(it).kind == .field_decl
			&& g.checked_type(g.modules[decl_file], g.a.node(it).typ_text(), false)) {
		return g.failure(node, 'unmodeled struct literals with range-typed fields are unsupported')
	}
	mut initialized := map[string]bool{}
	for id in g.a.children_of(node) {
		initialized[g.a.node(id).value] = true
	}
	// Defaults that run code are unseen code, which can run before or after
	// the explicit initializers.
	runs_code := g.literal_runs_code(decl_id, g.modules[file], node.value_text(), initialized)
	if runs_code { g.unseen_effect(node, true, mut state)! }
	children := g.a.children_of(node)
	record := declared
	active := children.len > 1 && children.any(g.can_change(it))
		&& !g.writes_fields_in_order(record, g.initialized_fields(record, children), children)
	mut marks := [g.order_mark(active, state)]
	for id in children {
		init := g.a.node(id)
		if init.kind != .field_init || init.children_count != 1 {
			return g.failure(init, 'unsupported struct literal field')
		}
		g.forget_value(g.a.child(init, 0), mut state)!
		if active {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
	}
	if active {
		g.join_operands(children, marks, mut state)
		g.check_operand_goals(children, marks, state)!
	}
	if runs_code { g.unseen_effect(node, true, mut state)! }
	return Value{
		typ:       .opaque
		type_name: type_name
	}
}

// unknown_struct_literal translates a literal of a struct whose declaration is not
// known. The initializers can run in any order, and with `runs_code`, unseen code
// before and after them.
fn (mut g Generator) unknown_struct_literal(node &flat.Node, type_name string, runs_code bool, mut state State) !Value {
	children := g.a.children_of(node)
	for id in children {
		init := g.a.node(id)
		if init.kind != .field_init || init.children_count != 1 {
			return g.failure(init, 'unsupported struct literal field')
		}
	}
	if runs_code { g.unseen_effect(node, true, mut state)! }
	active := children.len > 1 && children.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	for id in children {
		g.forget_value(g.a.child(g.a.node(id), 0), mut state)!
		if active {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
	}
	if active {
		g.join_operands(children, marks, mut state)
		g.check_operand_goals(children, marks, state)!
	}
	if runs_code { g.unseen_effect(node, true, mut state)! }
	return Value{
		typ:       .opaque
		type_name: type_name
	}
}

// string_header translates `string{ str: p, len: n }`, as `builtin` builds
// strings from raw memory: the length is modeled and the bytes are unknown.
fn (mut g Generator) string_header(node &flat.Node, mut state State) !Value {
	mut length := '(_ bv0 ${g.word_bits})'
	mut seen := map[string]bool{}
	for id in g.a.children_of(node) {
		init := g.a.node(id)
		if init.kind != .field_init || init.children_count != 1 || init.value !in [
			'str',
			'len',
			'is_lit',
		]
			|| seen[init.value] || g.contains_value_branch(id) {
			return g.failure(init, 'unsupported string literal field')
		}
		seen[init.value] = true
		if init.value == 'len' {
			value := g.expression(g.a.child(init, 0), mut state)!
			length = g.stored_value(g.coerce(init, value, .integer, false)!).term
			// A string with a negative length breaks what every reader assumes.
			nonnegative := '(bvsge ${length} (_ bv0 ${g.word_bits}))'
			g.safety(init, 'string length is not negative', nonnegative, mut state)
			state.path = g.path_and(state.path, nonnegative)
		} else {
			g.forget_value(g.a.child(init, 0), mut state)!
		}
	}
	g.uses_arrays = true
	result := Value{
		typ:          .text
		element_type: .unsigned8
		term:         g.fresh_array(.unsigned8)
		length:       length
	}
	g.share_result(node, result, state)!
	return result
}

// A name that no type has, standing for a generic parameter.
const unresolved_type = '__generic__'

// instance_type replaces the type parameters of a struct in the type of one of
// its fields: by those of the function being checked, as in `Node[T]`, or by
// `unresolved_type`.
fn instance_type(text string, generics []string, owner string) string {
	base := owner.trim_left('&')
	type_args := if base.contains('[') && base.ends_with(']') {
		split_type_arguments(base.all_after('[').all_before_last(']'))
	} else {
		[]string{}
	}
	mut result := text
	for index, name in generics {
		argument := if type_args.len == generics.len { type_args[index] } else { '' }
		known := argument.starts_with(unresolved_type) && argument != unresolved_type
			&& type_names(argument).len == 1
		result = replace_type_names(result, [name], if known { argument } else { unresolved_type })
	}
	return result
}

// own_type_names replaces the type parameters of the function being checked by
// names that no type has. Unlike `unresolved_type`, each stands for one type.
fn own_type_names(text string, generics []string) string {
	mut result := text
	for name in generics {
		result = replace_type_names(result, [name], '${unresolved_type}${name}')
	}
	return result
}

// has_unknown_name reports whether a type mentions a name that can stand for
// different types, such as the type parameter of a callee.
fn has_unknown_name(text string) bool {
	return type_names(text).any(it.all_after_last('.') == unresolved_type)
}

// replace_type_names replaces the names `from` in a type such as `map[K][]V`.
fn replace_type_names(text string, from []string, to string) string {
	mut out := []u8{}
	mut start := -1
	for i := 0; i <= text.len; i++ {
		c := if i < text.len { text[i] } else { u8(0) }
		if i < text.len && (c.is_letter() || c.is_digit() || c == `_` || c == `.`) {
			if start < 0 { start = i }
			continue
		}
		if start >= 0 {
			name := text[start..i]
			out << (if name in from { to } else { name }).bytes()
			start = -1
		}
		if i < text.len { out << c }
	}
	return out.bytestr()
}

// Resolve a written type with the imports of its own source file.
fn (g &Generator) type_name_at(file string, declared string) string {
	return g.resolve_type_name(g.modules[file], file, declared)
}

// Only a module is known for some signatures and fields. A prefix must
// then have the same meaning in every file that imports it.
fn (g &Generator) type_name_in(module_name string, declared string) string {
	return g.resolve_type_name(module_name, '', declared)
}

fn (g &Generator) resolve_type_name(module_name string, file string, declared string) string {
	// A `shared` object has the fields and methods of its type.
	raw := declared.trim_string_left('shared ')
	text := if g.current_generics.len > 0 {
		own_type_names(raw, g.current_generics)
	} else {
		raw
	}
	mut resolved := text
	if text.contains('.') {
		aliases := g.module_type_imports[module_name]
		mut out := []u8{}
		mut start := -1
		for i := 0; i <= text.len; i++ {
			c := if i < text.len { text[i] } else { u8(0) }
			if i < text.len && (c.is_letter() || c.is_digit() || c == `_` || c == `.`) {
				if start < 0 { start = i }
				continue
			}
			if start >= 0 {
				name := text[start..i]
				prefix := name.all_before_last('.')
				if name.contains('.') && prefix in aliases {
					target := if file != '' {
						g.file_imports[file][prefix] or { aliases[prefix] }
					} else {
						aliases[prefix]
					}
					out << '${target}.${name.all_after_last('.')}'.bytes()
				} else {
					out << name.bytes()
				}
				start = -1
			}
			if i < text.len { out << c }
		}
		resolved = out.bytestr()
	}
	return type_key(module_name, g.selective_type_names(module_name, file, g.decimal_lengths(module_name,
		resolved)))
}

// decimal_lengths replaces a constant that names the length of a fixed array, as
// in `[buffer_size]u8`, by its value.
fn (g &Generator) decimal_lengths(module_name string, text string) string {
	if !text.contains('[') { return text }
	mut out := ''
	mut rest := text
	for {
		start := rest.index('[') or { break }
		end := rest.index_after(']', start) or { break }
		name := rest[start + 1..end]
		out += rest[..start + 1]
		// `Box[T]` and `map[K]V` name types.
		is_length := start == 0 || !(rest[start - 1].is_letter() || rest[start - 1].is_digit()
			|| rest[start - 1] == `_`)
		value := if is_length && name in g.module_constants[module_name] {
			g.static_integer(g.module_constants[module_name][name], module_name, 0) or { -1 }
		} else {
			-1
		}
		out += if value >= 0 { value.str() } else { name }
		rest = rest[end..]
	}
	return out + rest
}

// A selective import belongs to the file that wrote it. Only fall back to
// the module-wide lookup when the declaration's file is unavailable.
fn (g &Generator) selective_type_names(module_name string, file string, text string) string {
	if module_name !in g.selective_imports { return text }
	if file != '' && file !in g.file_selections { return text }
	mut out := []u8{}
	mut start := -1
	for i := 0; i <= text.len; i++ {
		c := if i < text.len { text[i] } else { u8(0) }
		if i < text.len && (c.is_letter() || c.is_digit() || c == `_` || c == `.`) {
			if start < 0 { start = i }
			continue
		}
		if start >= 0 {
			name := text[start..i]
			if file != '' {
				target := g.file_selections[file][name] or { name }
				if target == '' { return unresolved_type }
				out << target.bytes()
			} else if !name.contains('.') && name in g.selective_imports[module_name] {
				target := g.selective_imports[module_name][name]
				local := type_key(module_name, name)
				if target == '' || local in g.struct_nodes || local in g.aliases || local in g.enums
					|| local in g.interfaces || local in g.structs || local in g.boxed_types {
					return unresolved_type
				}
				out << '${target}.${name}'.bytes()
			} else {
				out << name.bytes()
			}
			start = -1
		}
		if i < text.len { out << c }
	}
	return out.bytestr()
}

// memory_write starts a new memory epoch after a write or call.
fn (mut g Generator) memory_write() {
	g.memory_epoch++
	g.memory_writes++
}

// unseen_effect applies the effects of code that the proof does not see, such
// as an operator overload or a `str` method: it starts a new memory epoch and
// refreshes escaped locals, and with an opaque argument every exposed local.
fn (mut g Generator) unseen_effect(node &flat.Node, receives_opaque bool, mut state State) ! {
	g.current_calls_unseen = true
	g.memory_write()
	g.havoc_written(node, []string{}, map[string]bool{}, receives_opaque, false, mut state)!
}

// type_runs_code reports whether creating a zero value of a type can run code:
// a struct whose field defaults call functions or allocate, through nested,
// embedded and generic argument types. Unknown named types count as running
// code; pointers, arrays, maps and options start empty.
fn (g &Generator) type_runs_code(module_name string, text string, depth int) bool {
	if depth > 8 { return true }
	name := text.trim_left('&')
	if text.starts_with('&') || name.starts_with('[]') || name.starts_with('map[')
		|| name.starts_with('?') || name.starts_with('!') || name.starts_with('fn ')
		|| name.starts_with('chan ') || name == '' {
		return false
	}
	if name.starts_with('[') {
		// A fixed array holds zero values of its element type.
		return g.type_runs_code(module_name, name.all_after(']'), depth + 1)
	}
	if name in snapshot_element_names || name in builtin_type_names
		|| name in ['string', 'voidptr', 'byteptr', 'charptr', 'usize', 'isize'] {
		return false
	}
	key := g.type_name_in(module_name, name)
	base := key.all_before('[')
	if base in g.enums || base in g.interfaces { return false }
	// An alias, as `type Handle = Inner`, has the defaults of its target.
	if base in g.aliases {
		alias_file, _ := g.node_source(g.a.node(g.alias_nodes[base]))
		return g.type_runs_code(g.modules[alias_file], g.aliases[base], depth + 1)
	}
	decl_id := g.struct_nodes[base] or { return true }
	decl := g.a.node(decl_id)
	file, _ := g.node_source(decl)
	decl_module := g.modules[file]
	// The instance's generic arguments are checked below, so a generic
	// parameter stands for a type without defaults here.
	generics := decl.generic_params()
	for field_id in g.a.children_of(decl) {
		field := g.a.node(field_id)
		if field.kind != .field_decl { continue }
		for child in g.a.children_of(field) {
			if !g.is_plain_default(child) { return true }
		}
		field_type := if generics.len > 0 {
			replace_type_names(field.typ_text(), generics, 'int')
		} else {
			field.typ_text()
		}
		if g.type_runs_code(decl_module, field_type, depth + 1) { return true }
	}
	// Generic arguments are field types of the instance.
	if name.contains('[') {
		args := name.all_after('[').all_before_last(']')
		for arg in args.split(',') {
			if g.type_runs_code(module_name, arg.trim_space(), depth + 1) { return true }
		}
	}
	return false
}

// is_plain_default reports whether a field default runs no user code.
fn (g &Generator) is_plain_default(id flat.NodeId) bool {
	node := g.a.node(id)
	return match node.kind {
		.int_literal, .float_literal, .bool_literal, .char_literal, .enum_val, .nil_literal,
		.ident {
			true
		}
		.array_literal {
			g.a.children_of(node).all(g.a.node(it).kind in [.int_literal, .float_literal,
				.bool_literal])
		}
		.cast_expr, .infix {
			g.numeric_literal_type(id).is_float()
		}
		.string_literal {
			true
		}
		.prefix, .paren, .selector, .expr_stmt {
			g.a.children_of(node).all(g.is_plain_default(it))
		}
		.block {
			// `unsafe { nil }`
			node.value == 'unsafe' && node.children_count == 1
				&& g.is_plain_default(g.a.child(node, 0))
		}
		else {
			false
		}
	}
}

// is_c_global reports whether `id` is `C.name`, a C global, constant or macro.
fn (g &Generator) is_c_global(id flat.NodeId, state State) bool {
	node := g.a.node(id)
	if node.kind != .selector || node.children_count != 1 { return false }
	owner := g.a.child_node(node, 0)
	return owner.kind == .ident && owner.value == 'C' && owner.children_count == 0
		&& 'C' !in state.bindings
}

// global_read reads a `__global` with a declared type. Any thread or call can
// change it, so every read is a fresh value: a scalar, a string, or an opaque
// value of its type.
fn (mut g Generator) global_read(node &flat.Node, name string) ?Value {
	file, _ := g.node_source(node)
	module_name := g.modules[file]
	id := g.global_decls[module_name][name] or { return none }
	if id == flat.empty_node {
		if g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() { return none }
		return Value{ typ: .opaque }
	}
	decl := g.a.node(id)
	text := decl.typ_text()
	if text == '' {
		return Value{
			typ:       .opaque
			type_name: g.initializer_type(module_name, decl)
		}
	}
	if text == 'string' { return g.fresh_text(name) }
	if text in snapshot_element_names {
		typ := g.scalar(decl, text) or { return none }
		return g.fresh_scalar(name, typ)
	}
	return Value{
		typ:       .opaque
		type_name: g.type_name_in(module_name, text)
	}
}

// initializer_type names the type of a global declared as `x = Foo{}` or
// `x = &Foo{}`; it is empty for other initializers.
fn (g &Generator) initializer_type(module_name string, decl &flat.Node) string {
	if decl.children_count == 0 || int(g.a.child(decl, 0)) < 0 { return '' }
	mut value := g.a.child_node(decl, 0)
	mut prefix := ''
	if value.kind == .prefix && value.op == .amp && value.children_count == 1 {
		prefix = '&'
		value = g.a.child_node(value, 0)
	}
	if value.kind != .struct_init { return '' }
	return g.type_name_in(module_name, prefix + value.value_text())
}

// global_kind reports how a `__global` named at `node` reads: '' when it is no
// global with a declared type, 'opaque' when its type is not modeled.
fn (g &Generator) global_kind(node &flat.Node, name string) string {
	file, _ := g.node_source(node)
	id := g.global_decls[g.modules[file]][name] or { return '' }
	// Several files of the module declare it, for different targets.
	if id == flat.empty_node { return 'opaque' }
	text := g.a.node(id).typ_text()
	if text == '' { return 'opaque' }
	if text == 'string' || text in snapshot_element_names { return 'modeled' }
	return 'opaque'
}

// is_global_address reports whether `id`, the operand of `&`, is a `__global`
// or a field of one. An element of a global needs a bounds check.
fn (g &Generator) is_global_address(id flat.NodeId, state State) bool {
	mut node := g.a.node(id)
	for node.kind in [.selector, .paren] && node.children_count == 1 {
		node = g.a.child_node(node, 0)
	}
	if node.kind != .ident || node.children_count != 0 || node.value in state.bindings {
		return false
	}
	file, _ := g.node_source(node)
	return node.value in g.global_decls[g.modules[file]]
}

// writes_unmodeled_memory reports whether `lhs`, a field selection, writes a
// field that the proof does not model: a field of an unmodeled value, or an
// unmodeled field of a modeled struct.
fn (g &Generator) writes_unmodeled_memory(lhs flat.NodeId, state State) bool {
	if _ := g.opaque_operand(lhs, state) { return true }
	node := g.a.node(lhs)
	if node.kind != .selector || node.children_count != 1 { return false }
	if _ := g.opaque_operand(g.a.child(node, 0), state) { return true }
	return false
}

// unmodeled_write translates a write into memory the proof does not model,
// such as `p.next = q` for an unmodeled `p`. The value is checked and
// forgotten. The memory can alias anything exposed to unseen code, so the
// write acts like an unseen call.
fn (mut g Generator) unmodeled_write(node &flat.Node, mut state State) ! {
	g.check_unmodeled_target(node)!
	g.check_local_effect(node)!
	g.forget_value(g.a.child(node, 1), mut state)!
	g.written_value = g.order_mark(true, state)
	g.unseen_effect(node, true, mut state)!
}

// selects_element reports whether a field owner is an element of an array, or
// a field of one, as in `t.nodes[i].left`.
fn (g &Generator) selects_element(id flat.NodeId) bool {
	node := g.a.node(id)
	return match node.kind {
		.selector, .paren { node.children_count == 1 && g.selects_element(g.a.child(node, 0)) }
		.index { node.children_count == 2 && node.value == '' && node.op == .none }
		else { false }
	}
}

// assign_element_field checks the index and value of `t.nodes[i].left = x`.
fn (mut g Generator) assign_element_field(node &flat.Node, owner_id flat.NodeId, mut state State) ! {
	// An unsafe write can target an immutable array. Forget its snapshot
	// before evaluating the place, leaving independent fixed-array copies intact.
	if g.record_arrays.len > 0 {
		if root := g.address_root(owner_id) {
			if _ := g.bound_records(root, state) { g.escape_local(root, state) }
		}
	}
	active := node.children_count > 1 && g.can_change(g.a.child(node, 1))
	if node.op != .assign {
		g.unmodeled_update(node, mut state)!
		return
	}
	if g.can_change(owner_id) {
		value_id := g.a.child(node, 1)
		mut marks := [g.order_mark(true, state)]
		place := g.expression(owner_id, mut state)!
		if place.typ != .opaque {
			return g.failure(node, 'field assignment requires a mutable local struct')
		}
		marks << g.order_mark(true, state)
		restart_operand(marks, mut state)
		g.unmodeled_write(node, mut state)!
		marks << g.written_value
		g.join_operands([owner_id, value_id], marks, mut state)
		g.check_operand_goals([owner_id, value_id], marks, state)!
		return
	}
	start := g.order_mark(active, state)
	owner := g.expression(owner_id, mut state)!
	if owner.typ != .opaque {
		return g.failure(node, 'field assignment requires a mutable local struct')
	}
	chosen := g.order_mark(active, state)
	indexed := state.path
	if active { state.path = start.path }
	g.unmodeled_write(node, mut state)!
	g.settle_target(owner_id, OperandGoals{start, start, chosen}, indexed, active, active, chosen, mut
		state)!
}

// is_global_target reports whether an assignment target is a V or C global, or
// a field of one. Every read of a global gives a fresh value.
fn (g &Generator) is_global_target(id flat.NodeId, state State) bool {
	return g.is_c_global(id, state) || g.is_global_address(id, state)
}

// check_unmodeled_target rejects a write to a field whose value V or a struct
// invariant constrains, matched by the name of the field.
fn (g &Generator) check_unmodeled_target(node &flat.Node) ! {
	// A write to a field that an invariant can constrain would not be checked.
	target := g.a.child_node(node, 0)
	if target.kind == .selector {
		// `x.$(field.name)` can be any field.
		any_field := is_dynamic_field(target)
		for record, decl_id in g.struct_nodes {
			if g.has_invariant(record)
				&& g.a.children_of(g.a.node(decl_id)).any(g.a.node(it).kind == .field_decl
					&& (any_field || g.a.node(it).value == target.value)) {
				return g.failure(node, 'a write to an unmodeled struct can break an invariant of `${record}`')
			}
			// V checks the range of `p.percent = x`, which has no goal here.
			for id in g.a.children_of(g.a.node(decl_id)) {
				field := g.a.node(id)
				if field.kind != .field_decl || (!any_field && field.value != target.value) {
					continue
				}
				file, _ := g.node_source(field)
				if g.checked_type(g.modules[file], field.typ_text(), false) {
					return g.failure(node, 'writes to unmodeled range-typed fields are unsupported')
				}
			}
		}
	}
}

// unmodeled_update translates `p.n += x`, `p.items[i] |= x` or `p.n++` for
// memory outside the model. The old value is any value of the field's type.
fn (mut g Generator) unmodeled_update(node &flat.Node, mut state State) ! {
	g.check_unmodeled_target(node)!
	g.check_local_effect(node)!
	target := g.a.child(node, 0)
	begin := g.order_mark(g.can_change(target), state)
	start := g.order_mark(node.children_count > 1 && g.can_change(g.a.child(node, 1)), state)
	mut old := g.expression(target, mut state)!
	if node.kind == .postfix {
		g.stepped(node, old, mut state)!
	} else {
		value_id := g.a.child(node, 1)
		active := g.can_change(value_id)
		mark := g.order_mark(active, state)
		if g.can_change(target) {
			// The value can be read before the place.
			g.check_order(value_id, g.effects_since(begin, state), state)!
			state.path = begin.path
		}
		value := g.expression(value_id, mut state)!
		if old.typ == .opaque {
			// The element can be read and written after the value ran.
			if active {
				goals := OperandGoals{start, start, mark}
				if !g.recheck_operand(target, goals, state) {
					g.check_order(target, g.effects_since(mark, state), state)!
				}
			}
			// Only bitwise updates of a value of unknown width have no checks.
			if node.op !in [.pipe_assign, .amp_assign, .xor_assign]
				|| (value.typ != .opaque && !value.typ.is_integer()) {
				is_offset := node.op in [.plus_assign, .minus_assign] && old.pointer
					&& (value.typ.is_integer() || (value.typ == .opaque && !value.pointer))
				if !is_offset {
					if g.declares_checked_types() || value.typ in [.dictionary, .channel, .worker] {
						return g.failure(node, 'compound assignments to a value of an unknown type are unsupported')
					}
					g.escape_value(value, state)
					g.open_goal(node, 'the result fits its type', '${g.source_text(node)} fits', mut state)
				}
			}
		} else {
			if active {
				old = g.settle_value(target, old, g.can_panic(target), g.effects_since(mark, state),
					state)!
			}
			g.assignment_result(node, old, value, mut state)!
		}
	}
	g.unseen_effect(node, true, mut state)!
}

// c_global_comparison translates `x == C.EOF` and similar comparisons of a
// scalar with a C constant or global, whose value is unknown.
fn (mut g Generator) c_global_comparison(node &flat.Node, mut state State) ?Value {
	if node.op !in [.eq, .ne, .lt, .le, .gt, .ge] || node.children_count != 2 { return none }
	left := g.a.child(node, 0)
	right := g.a.child(node, 1)
	left_c := g.is_c_global(left, state)
	right_c := g.is_c_global(right, state)
	if left_c == right_c { return none }
	other := g.expression(if left_c { right } else { left }, mut state) or { return none }
	if !other.typ.is_integer() && other.typ != .boolean && !other.typ.is_float() { return none }
	// C compares in the constant's own type, which can be wider, unsigned or
	// floating point, so the result is unknown.
	return g.fresh_scalar(g.source_text(node), .boolean)
}

// literal_runs_code reports whether a literal of the struct declared at
// `decl_id`, spelled `text` such as `Node[T]`, runs code to create the
// defaults of the fields it leaves out. Type arguments replace the struct's
// type parameters in the omitted fields' types.
fn (g &Generator) literal_runs_code(decl_id flat.NodeId, module_name string, text string, initialized map[string]bool) bool {
	decl := g.a.node(decl_id)
	decl_file, _ := g.node_source(decl)
	decl_module := g.modules[decl_file]
	params := decl.generic_params()
	mut args := []string{}
	if params.len > 0 {
		if !text.contains('[') { return true }
		args = split_type_arguments(text.all_after('[').all_before_last(']'))
		if args.len != params.len { return true }
	}
	for field_id in g.a.children_of(decl) {
		field := g.a.node(field_id)
		if field.kind != .field_decl || initialized[field.value] { continue }
		for child in g.a.children_of(field) {
			if !g.is_plain_default(child) { return true }
		}
		mut field_type := field.typ_text()
		if params.len > 0 {
			// Unique placeholders keep one argument from being replaced again.
			for i, param in params {
				field_type = replace_type_names(field_type, [param], '__arg${i}__')
			}
			// The field type's own names belong to the declaring module and the
			// arguments to the literal's module, so they are checked apart.
			for i, arg in args {
				if field_type.contains('__arg${i}__') {
					field_type = field_type.replace('__arg${i}__', 'int')
					if g.type_runs_code(module_name, arg, 1) { return true }
				}
			}
		}
		if g.type_runs_code(decl_module, field_type, 1) { return true }
	}
	return false
}

// split_type_arguments splits `int, map[K]V` at its top-level commas.
fn split_type_arguments(text string) []string {
	mut parts := []string{}
	mut depth := 0
	mut start := 0
	for i, c in text {
		if c in [`[`, `(`] {
			depth++
		} else if c in [`]`, `)`] {
			depth--
		} else if c == `,` && depth == 0 {
			parts << text[start..i].trim_space()
			start = i + 1
		}
	}
	parts << text[start..].trim_space()
	return parts
}
