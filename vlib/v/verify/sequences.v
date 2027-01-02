module verify

import strings
import strconv
import v.flat
import v.pref

fn (g &Generator) parameter(node_id flat.NodeId) !Parameter {
	node := g.a.node(node_id)
	// The AST spells a `mut x T` parameter's type as `&T`.
	written := if node.is_mut && node.typ_text().starts_with('&') {
		node.typ_text()[1..]
	} else if node.typ_text().starts_with('...') {
		// A variadic parameter `...T` is an array `[]T`.
		'[]' + node.typ_text()[3..]
	} else {
		node.typ_text()
	}
	name, context_id := g.alias_resolution(node, written) or { written, node_id }
	// The rest of an alias's target type resolves in the alias's module.
	context := g.a.node(context_id)
	if name.starts_with('&') {
		record := g.record_type(context, name[1..])
		element := if record != '' { Scalar.record } else { g.scalar(context, name[1..])! }
		if record in g.interfaces {
			return g.failure(node, 'unsupported reference parameter')
		}
		if element != .record && !element.is_scalar() {
			return g.failure(node, 'unsupported reference parameter')
		}
		return Parameter{ node: node_id, name: node.value, typ: .reference, element_type: element, record_name: record }
	}
	record_name := g.record_type(context, name)
	if record_name != '' {
		if record_name in g.interfaces && (node.op == .dot || g.interfaces[record_name].len > 0) {
			return g.failure(node, 'interface parameters require immutable fields only')
		}
		return Parameter{ node: node_id, name: node.value, typ: .record, record_name: record_name }
	}
	if name == 'string' {
		return Parameter{ node: node_id, name: node.value, typ: .text, element_type: .unsigned8 }
	}
	if name.starts_with('[') {
		end := name.index(']') or { return g.failure(node, 'invalid array parameter type') }
		length_text := name[1..end]
		mut fixed_length := -1
		if length_text != '' {
			fixed_length = g.array_length(context, length_text) or {
				return g.failure(node, 'fixed array lengths must be nonnegative decimal constants')
			}
		}
		mut element := g.scalar(context, name[end + 1..]) or { Scalar.opaque }
		if !element.is_integer() && element != .boolean && !element.is_float() {
			// Elements of other types are opaque: the length is modeled.
			element = .opaque
		}
		context_file, _ := g.node_source(context)
		return Parameter{
			node:         node_id
			name:         node.value
			typ:          .array
			element_type: element
			fixed_length: fixed_length
			type_name:    g.type_name_at(context_file, name)
			alias_name:   if name != written { g.alias_key(node, written) } else { '' }
		}
	}
	return Parameter{
		node:      node_id
		name:      node.value
		typ:       g.scalar(context, name)!
		enum_name: g.enum_key(context, name)
		type_name: if name != written { g.alias_key(node, written) } else { '' }
	}
}

fn (g &Generator) array_sort(element Scalar) string {
	return '(Array (_ BitVec ${g.word_bits}) ${g.sort(element)})'
}

fn (mut g Generator) parameter_value(parameter Parameter, symbol string, mut state State) Value {
	if parameter.typ == .reference {
		value := if parameter.element_type == .record {
			g.symbolic_record(parameter.record_name, parameter.name)
		} else {
			g.fresh_scalar('*${parameter.name}', parameter.element_type)
		}
		return bind_reference(parameter, value, mut state.bindings)
	}
	if parameter.typ == .opaque {
		node := g.a.node(parameter.node)
		file, _ := g.node_source(node)
		fn_type, fn_module := g.function_type(g.modules[file], node.typ_text()) or { '', '' }
		return Value{
			typ:       .opaque
			type_name: g.type_name_in(g.modules[file], node.typ_text())
			pointer:   is_pointer_type(node.typ_text())
			fn_type:   fn_type
			fn_module: fn_module
			pointee:   scalar_pointee(node.typ_text())
		}
	}
	if parameter.typ.is_float() { return g.fresh_scalar(parameter.name, parameter.typ) }
	if parameter.typ == .record {
		return g.symbolic_record(parameter.record_name, parameter.name)
	}
	if parameter.typ !in [.array, .text] {
		declared := g.a.node(parameter.node).typ_text()
		type_name := if declared == 'usize' { declared } else { parameter.typ.name() }
		g.inputs << Input{ name: parameter.name, symbol: symbol, type_name: type_name }
		g.definitions << '(declare-fun ${symbol} () ${g.sort(parameter.typ)})'
		return Value{
			term:       symbol
			typ:        parameter.typ
			enum_name:  parameter.enum_name
			type_name:  parameter.type_name
			alias_name: parameter.type_name
		}
	}
	g.uses_arrays = true
	if parameter.element_type.is_float() { g.uses_floats = true }
	g.definitions << '(declare-fun ${symbol} () ${g.array_sort(parameter.element_type)})'
	mut length := '(_ bv${parameter.fixed_length} ${g.word_bits})'
	if parameter.fixed_length < 0 {
		length = '${symbol}_len'
		g.definitions << '(declare-fun ${length} () ${g.sort(.integer)})'
		g.inputs << Input{ name: '${parameter.name}.len', symbol: length, type_name: 'int' }
		state.path = g.path_and(state.path, '(bvsge ${length} (_ bv0 ${g.word_bits}))')
	}
	return Value{
		term:           symbol
		typ:            parameter.typ
		element_type:   parameter.element_type
		length:         length
		fixed_length:   parameter.fixed_length
		type_name:      parameter.type_name
		alias_name:     parameter.alias_name
		element_bounds: g.array_range(g.a.node(parameter.node))
	}
}

// The type of the `flags` field of an array header.
const array_flags_type = 'builtin.ArrayFlags'

fn (mut g Generator) selector(node &flat.Node, mut state State) !Value {
	if node.children_count != 1 {
		return g.failure(node, 'unsupported selector')
	}
	if owner := g.opaque_operand(g.a.child(node, 0), state) {
		return g.opaque_selector(node, owner, mut state)
	}
	if constant := g.imported_constant(node, state) {
		return constant
	}
	if value := g.imported_function_value(node, state) { return value }
	if value := g.type_name_value(node, mut state) { return value }
	value := g.expression(g.a.child(node, 0), mut state)!
	if (node.value == 'str' && value.typ == .text) || (node.value == 'data' && value.typ == .array) {
		return g.raw_pointer(node, value, state)
	}
	// An element of an unmodeled array, as in `t.nodes[i].left`.
	if value.typ == .opaque {
		return g.opaque_selector(node, value, mut state)
	}
	if value.typ == .reference {
		target := g.dereference(node, value, state)!
		if target.typ == .opaque { return g.opaque_selector(node, target, mut state) }
		if target.typ != .record { return g.failure(node, 'expected a struct reference') }
		return g.field_value(node, target)
	}
	if value.typ == .channel && node.value in ['len', 'cap'] {
		return Value{
			typ:  .integer
			term: if node.value == 'len' {
				value.length
			} else {
				value.capacity
			}
		}
	}
	if value.typ == .record {
		return g.field_value(node, value)
	}
	if value.typ == .array && !g.in_contract && g.constant_stack.len == 0 {
		// The header of an array, besides its length, is not modeled.
		if node.value in ['cap', 'offset', 'element_size'] {
			return g.fresh_scalar(g.source_text(node), .integer)
		}
		if node.value == 'flags' { return Value{ typ: .opaque, type_name: array_flags_type } }
	}
	if node.value == 'is_lit' && value.typ == .text && !g.in_contract && g.constant_stack.len == 0 {
		// Whether a string is a literal or was freed is not modeled.
		return g.fresh_scalar(g.source_text(node), .integer)
	}
	if node.value != 'len' || value.typ !in [.array, .text, .dictionary] {
		return g.failure(node, 'expected a struct field or array or string length')
	}
	return Value{ term: value.length, typ: .integer }
}

fn (mut g Generator) sequence_index(node &flat.Node, mut state State) !Value {
	if node.value == 'range' { return g.string_slice(node, '', mut state) }
	if !g.in_contract && g.constant_stack.len == 0 && node.children_count > 0
		&& g.a.child_node(node, 0).kind == .ident
		&& g.a.child_node(node, 0).value !in state.bindings && g.is_function_name(node) {
		// `handler[A, B]` without a call is a function value.
		return Value{ typ: .opaque, pointer: true }
	}
	if node.children_count != 2 || node.op != .none {
		return g.failure(node, 'only a single checked element index is supported')
	}
	if unmodeled := g.opaque_operand(g.a.child(node, 0), state) {
		if container_kind(unmodeled.type_name) == 'map' {
			found := g.opaque_map_read(node, unmodeled, mut state)!
			return Value{
				...found
				present: ''
			}
		}
	}
	pointer := g.opaque_operand(g.a.child(node, 0), state) or { Value{} }
	value := if pointer.typ == .opaque && pointer.pointee != '' {
		pointer
	} else {
		g.expression(g.a.child(node, 0), mut state)!
	}
	if value.typ == .reference {
		// `p[i]` of a `&u8` parameter reads memory around the target: any
		// value of the target's type.
		target := state.bindings[value.target] or {
			return g.failure(node, 'reference target is out of scope')
		}
		unmodeled := !target.value.typ.is_integer() || target.value.enum_name != ''
		if unmodeled && (g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types()) {
			return g.failure(node, 'indexing a reference requires an integer target')
		}
		index := g.position(g.a.child(node, 1), mut state)!
		if !index.typ.is_integer() {
			return g.failure(node, 'an element index must be an integer')
		}
		if unmodeled { return Value{ typ: .opaque } }
		return g.fresh_scalar(g.source_text(node), target.value.typ)
	}
	if value.typ == .opaque && value.pointee != '' {
		// `p[i]` reads unmodeled memory in `unsafe` code: any value of the
		// pointee type. V does not check the index.
		index := g.position(g.a.child(node, 1), mut state)!
		if !index.typ.is_integer() {
			return g.failure(node, 'an element index must be an integer')
		}
		return g.pointee_value(node, value.pointee)
	}
	if value.typ == .dictionary {
		found := g.map_lookup(g.a.child(node, 0), value, g.a.child(node, 1), mut state)!
		return Value{ ...found, present: '' }
	}
	if value.typ == .opaque { return g.opaque_index(node, value, mut state) }
	if value.typ !in [.array, .text] {
		return g.failure(node, 'indexing requires an array or string')
	}
	if value.typ == .array && g.overloads['[]'] {
		owner := g.a.node(g.unparenthesized(g.a.child(node, 0)))
		binding := if owner.kind == .ident && owner.children_count == 0 && owner.value in state.bindings {
			state.bindings[owner.value]
		} else {
			Binding{ value: value }
		}
		target := g.array_index_method(binding, '[]')
		if target != '' { return g.array_getter(node, owner, binding, target, mut state) }
	}
	index_bits := g.checked_index(node, value, mut state)!
	// The element is read after the index was evaluated.
	current := if g.can_change(g.a.child(node, 1)) {
		owner := g.a.child(node, 0)
		g.reread_sequence(owner, value, state) or {
			// The call can write through a shared buffer even if it
			// cannot reach the field's header. Read the new snapshot.
			g.snapshot(owner, state) or { value }
		}
	} else {
		value
	}
	// An index expression can expose the array, so look up the snapshot
	// only after evaluating the index and checking its bounds.
	if items := g.local_records(g.a.child_node(node, 0), state) {
		return g.indexed_record(items, index_bits)
	}
	return g.read_element(node, current, index_bits)
}

fn (g &Generator) array_getter_signature(node &flat.Node, target string) !Signature {
	signature := g.signatures[target] or { return g.failure(node, 'ambiguous array index getter') }
	if signature.ambiguous || signature.has_requires || g.takes_checked_type(signature)
		|| signature.decl == flat.empty_node || signature.parameters.len != 2
		|| signature.parameters[1].typ != 'int' || signature.parameters[1].is_mut
		|| g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'call to `${target}` cannot be abstracted')
	}
	return signature
}

// A getter takes a key, which need not be a valid position in the buffer.
// Only ordinary indexing dispatches here. Methods such as pop read storage.
fn (mut g Generator) array_getter(node &flat.Node, owner &flat.Node, binding Binding, target string, mut state State) !Value {
	signature := g.array_getter_signature(node, target)!
	// A non-scalar result could itself share the receiver's storage.
	result_type := g.scalar(g.a.node(signature.decl), signature.result) or { Scalar.opaque }
	if !result_type.is_scalar() && !result_type.is_float() {
		return g.failure(node, 'call to `${target}` cannot be abstracted')
	}
	array := binding.value
	if g.direct_array_index_method(binding, target) {
		key := g.position(g.a.child(node, 1), mut state)!
		if !key.typ.is_integer() { return g.failure(node, 'an element index must be an integer') }
		// A key expression can change the header before the receiver is read.
		if state.bindings[owner.value].value.length == array.length {
			if result := g.simple_array_method(target, '[]', binding, key) { return result }
		}
	} else {
		// The inferred receiver could also be a built-in array. Check that
		// access without assuming it succeeded on the overload path.
		if result_type != array.element_type {
			return g.failure(node, 'ambiguous array index getter')
		}
		g.index_with_bounds(node, array, false, mut state)!
	}
	g.check_local_effect(node)!
	if owner.kind == .ident && owner.children_count == 0 {
		g.escape_local(owner.value, state)
		if signature.parameters[0].is_mut || signature.parameters[0].typ.starts_with('&') {
			g.escaped_headers[owner.value] = true
		}
	} else {
		g.escape_operand_roots(node, state)
		g.escape_value(array, state)
	}
	g.unseen_effect(node, true, mut state)!
	return g.abstract_value(node, target, signature.result, mut state)
}

struct RecordArray {
	items []Value
	// Unlike the saved fields, array method dispatch uses the declared type.
	element string
	// For an empty or symbolic slice, retain the source and the captured
	// offset. Otherwise items contains exactly the selected elements.
	start  string
	length string
}

// Reversing [start, start + length) in a backing array of size n
// selects [n - start - length, n - start) in the reversed array.
fn (records RecordArray) reversed(bits int) RecordArray {
	if records.start == '' { return RecordArray{ ...records, items: records.items.reverse() } }
	end := '(bvadd ${records.start} ${records.length})'
	return RecordArray{
		...records
		items: records.items.reverse()
		start: '(bvsub (_ bv${records.items.len} ${bits}) ${end})'
	}
}

fn is_plain_slice(node &flat.Node) bool {
	return node.kind == .index && node.value == 'range' && node.op == .none
		&& node.children_count in [2, 3] && !node.is_mut
}

// Only a direct slice of a named array has a known source binding. In
// particular, parentheses around a slice can suppress the implicit clone.
fn (g &Generator) scalar_slice_source(node &flat.Node, state State) ?Binding {
	if !is_plain_slice(node) { return none }
	owner := g.a.child_node(node, 0)
	if owner.kind != .ident || owner.children_count != 0 || owner.is_mut { return none }
	source := state.bindings[owner.value] or { return none }
	if source.value.typ != .array || source.value.fixed_length >= 0
		|| source.value.element_type == .opaque {
		return none
	}
	return source
}

// Use the lexical context, as the checker does. Argument evaluation can
// unwrap an unsafe expression before reaching a declaration inside it.
fn (g &Generator) safe_slice_declaration(id flat.NodeId) bool {
	mut current := id
	for _ in 0 .. g.a.nodes.len {
		current = g.a.parent(current)
		if current == flat.empty_node { return false }
		parent := g.a.node(current)
		if parent.kind == .block && parent.value == 'unsafe' { return false }
		if parent.kind == .fn_decl { return true }
	}
	return false
}

fn (g &Generator) is_fixed_literal(node &flat.Node) bool {
	return node.kind == .postfix && node.op == .not && node.children_count == 1
		&& g.a.child_node(node, 0).kind == .array_literal
}

// A literal, checked slice or nested copy can record its fields directly
// under the destination name. Evaluate the receiver and its bounds once.
fn (mut g Generator) array_copy_receiver(id flat.NodeId, local string, mut state State) !Value {
	node := g.a.node(id)
	if node.is_mut { return g.expression(id, mut state) }
	if node.kind == .array_literal { return g.array_literal(node, false, local, mut state) }
	if g.is_fixed_literal(node) {
		return g.array_literal(g.a.child_node(node, 0), true, local, mut state)
	}
	if is_plain_slice(node) {
		source := g.array_copy_receiver(g.a.child(node, 0), local, mut state)!
		return g.slice_from(node, source, local, source.element_type == .opaque, mut state)
	}
	if g.is_array_copy_call(node) { return g.call_into(node, local, mut state) }
	return g.expression(id, mut state)
}

// Only use snapshots of immutable local arrays whose storage has not escaped.
// An opaque element write can preserve the length and buffer identity.
fn (g &Generator) local_records(owner &flat.Node, state State) ?RecordArray {
	if owner.kind != .ident || owner.children_count != 0 { return none }
	return g.bound_records(owner.value, state)
}

fn (g &Generator) bound_records(name string, state State) ?RecordArray {
	if g.record_arrays.len == 0 || g.escaped[name] { return none }
	binding := state.bindings[name] or { return none }
	array := binding.value
	if binding.is_mut || array.typ != .array || array.alias_name != '' || g.escaped_terms[array.term] {
		return none
	}
	records := g.record_arrays['${name} ${array.term}'] or { return none }
	if records.start == '' {
		if constant_length(array.length) != records.items.len { return none }
	} else if array.length != records.length {
		return none
	}
	return records
}

// The checked index selects exactly one element. Use the same condition
// for all fields, including nested records, strings and fixed arrays.
fn (mut g Generator) indexed_record(records RecordArray, offset string) Value {
	items := records.items
	index := if records.start == '' { offset } else { '(bvadd ${records.start} ${offset})' }
	position := constant_length(index)
	if position >= 0 && position < items.len { return items[position] }
	mut result := items[0]
	for i in 1 .. items.len {
		condition := '(= ${index} (_ bv${i} ${g.word_bits}))'
		result = g.merge_record(condition, items[i], result)
	}
	return result
}

fn (g &Generator) index_preserves_array_field(node &flat.Node, state State) bool {
	call := g.array_field_index_call(node, state) or { return false }
	root := g.cache_root(g.a.child(node, 0)) or { return false }
	return g.simple_array_call(call, state) != none && g.call_preserves_local_record(call, root, state)
}

fn (mut g Generator) checked_index(node &flat.Node, value Value, mut state State) !string {
	return g.index_with_bounds(node, value, true, mut state)
}

fn (mut g Generator) index_with_bounds(node &flat.Node, value Value, assume bool, mut state State) !string {
	index_id := g.a.child(node, 1)
	active := g.can_change(index_id)
	mark := g.order_mark(active, state)
	mut index := g.expression(index_id, mut state)!
	if index.typ == .opaque && !index.pointer && !g.in_contract && g.constant_stack.len == 0 {
		// An integer of a type that is not known here.
		index = g.fresh_scalar(g.source_text(g.a.node(index_id)), .signed64)
	}
	// `a[f(mut a)]` takes the length before or after the call.
	if active && g.reread_sequence(g.a.child(node, 0), value, state) == none
		&& !g.index_preserves_array_field(node, state) {
		g.check_order(g.a.child(node, 0), g.effects_since(mark, state), state)!
	}
	return g.check_index_value(node, index, value.length, assume, mut state)
}

// A saved index can be checked against different lengths without evaluating it again.
fn (mut g Generator) check_index_value(node &flat.Node, index Value, length string, assume bool, mut state State) !string {
	if !index.typ.is_integer() { return g.failure(node, 'an element index must be an integer') }
	index_type := g.actual_type(index)
	index64 := g.resize(index.term, index_type, .unsigned64)
	length64 := g.resize(length, .integer, .unsigned64)
	nonnegative := if index_type.is_unsigned() { 'true' } else { '(bvsge ${index64} (_ bv0 64))' }
	bounds := '(and ${nonnegative} (bvult ${index64} ${length64}))'
	description := if node.kind == .index_assign {
		'element index is in bounds after the call'
	} else {
		'element index is in bounds'
	}
	g.safety(node, description, bounds, mut state)
	// The select is only used under the checked bound, excluding SMT's otherwise
	// unconstrained values outside the V container's allocated elements.
	if assume { state.path = g.path_and(state.path, bounds) }
	return g.resize(index.term, index_type, .integer)
}

fn (mut g Generator) read_element(node &flat.Node, value Value, index_bits string) Value {
	return g.read_named_element(g.source_text(node), value, index_bits)
}

fn (mut g Generator) read_named_element(name string, value Value, index_bits string) Value {
	if value.element_type == .opaque {
		element := element_type_name(value.type_name)
		// Strings are immutable, so an element of `[]string` is a fresh string.
		if element == 'string' { return g.fresh_text(name) }
		return Value{
			typ:       .opaque
			type_name: element
		}
	}
	g.constrain_copied_element(value.term, index_bits)
	// The loop expansion search understands the two byte lookups and
	// their condition, but cannot evaluate a call to the string function.
	lookup := if value.typ == .text && value.term == g.loop_join.term {
		joined_byte(g.loop_join.left, g.loop_join.right, index_bits)
	} else {
		value.element_at(index_bits)
	}
	result := g.define(lookup, value.element_type)
	if value.typ == .array && name != '' {
		g.record_array_cell(value.term, index_bits)
	}
	if value.element_type.is_float() { return result }
	// Only the original, guarded SMT array has this fact. Stores and havoc
	// produce different terms. Array cells outside the logical length are free.
	if fact := g.array_ranges[value.term] {
		condition := g.integer_bounds_condition(fact.bounds, result.term)
		g.definitions << '(assert (=> (bvult ${index_bits} ${fact.length}) ${condition}))'
	}
	if name != '' {
		g.inputs << Input{ name: name, symbol: result.term, type_name: value.element_type.name() }
	}
	if value.typ == .text {
		g.record_text_read(value.term, index_bits, result.term)
	}
	return result
}

fn (g &Generator) is_spread(id flat.NodeId) bool {
	node := g.a.node(id)
	return node.kind == .prefix && node.value == '...' && node.children_count == 1
}

fn (g &Generator) plain_spread_array(array Value) bool {
	if array.typ != .array || array.fixed_length >= 0 || !array.element_type.is_scalar()
		|| array.alias_name != '' || array.element_bounds != '' {
		return false
	}
	if array.type_name != '' { return array.type_name == '[]${array.element_type.name()}' }
	// Inferred literals can lose the declared element name. A method on
	// []Score can override a builtin even though Score has int storage.
	for name, signature in g.signatures {
		if !name.contains('[]') || signature.parameters.len == 0 { continue }
		receiver := signature.parameters[0].typ.trim_left('&')
		if !receiver.starts_with('[]') || receiver[2..] in builtin_type_names { continue }
		if signature.decl == flat.empty_node { return false }
		element := g.scalar(g.a.node(signature.decl), receiver[2..]) or { continue }
		if element == array.element_type { return false }
	}
	return true
}

// A leading spread copies bytes at the destination element width. Check the
// source and destination before evaluating anything so other literals still
// use the usual operand ordering and effect checks.
fn (g &Generator) scalar_spread_source(assignment &flat.Node, state State) ?Value {
	literal := g.a.child_node(assignment, 1)
	if literal.kind != .array_literal || literal.typ != 0 || literal.is_mut
		|| literal.children_count == 0 || !g.is_spread(g.a.child(literal, 0))
		|| g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() {
		return none
	}
	spread := g.a.child_node(literal, 0)
	owner := g.a.child_node(spread, 0)
	if spread.is_mut || owner.kind != .ident || owner.children_count != 0 || owner.is_mut
		|| g.smart_cast_roots[owner.value] {
		return none
	}
	binding := state.bindings[owner.value] or { return none }
	source := binding.value
	element := source.element_type
	if !g.plain_spread_array(source) { return none }
	if assignment.kind != .decl_assign {
		lhs := g.a.child_node(assignment, 0)
		target := state.bindings[lhs.value] or { return none }
		if assignment.op != .assign || g.smart_cast_roots[lhs.value]
			|| !g.plain_spread_array(target.value) || target.value.element_type != element {
			return none
		}
	}
	for id in g.a.children_of(literal)[1..] {
		item := g.a.node(id)
		if item.is_mut || item.children_count != 0 { return none }
		if item.kind == .bool_literal && element == .boolean { continue }
		if item.kind == .int_literal && element.is_integer() { continue }
		if item.kind != .ident || g.smart_cast_roots[item.value] { return none }
		local := state.bindings[item.value] or { return none }
		if local.value.typ != element || local.value.enum_name != '' { return none }
	}
	return source
}

// Start with the source's current cells, even for a symbolic length. Give
// the result its own buffer and retain lazy reads through a saved slice.
fn (mut g Generator) scalar_spread_literal(node &flat.Node, source Value, mut state State) !Value {
	items := g.a.children_of(node)[1..]
	element := source.element_type
	mut stored := source.term
	mut length := source.length
	if items.len > 0 {
		length = g.grown_length(node, length, '(_ bv${items.len} ${g.word_bits})', false, mut state)
	}
	for i, id in items {
		item := g.expression(id, mut state)!
		value := g.stored_value(g.coerce(node, item, element, false)!)
		index := '(bvadd ${source.length} (_ bv${i} ${g.word_bits}))'
		stored = '(store ${stored} ${index} ${value.term})'
	}
	term := g.array_term(element, stored)
	if origin := g.array_copies[source.term] { g.array_copies[term] = origin }
	for i in 0 .. items.len {
		g.record_array_cell(term, '(bvadd ${source.length} (_ bv${i} ${g.word_bits}))')
	}
	return Value{ typ: .array, element_type: element, term: term, length: length }
}

// A spread copies the source elements into a new buffer. Reading a tracked
// local here does not expose its buffer to subsequent writes. A temporary
// uses its own fresh term, as in a loop over a literal.
fn (mut g Generator) spread_part(id flat.NodeId, spread bool, mut state State) !RecordArray {
	node := g.a.node(id)
	if !node.is_mut && !spread && g.stable_record_operand(id, state) {
		writes := g.memory_writes
		value := g.forgotten_value(id, mut state)!
		if writes == g.memory_writes && value.typ == .record && value.interface_name == '' {
			return RecordArray{ items: [value], element: g.literal_elements[int(id)] }
		}
		return RecordArray{}
	}
	if !node.is_mut && spread {
		if records := g.local_records(node, state) { return records }
		if g.is_fixed_literal(node) || is_plain_slice(node) || node.kind == .array_literal
			|| g.is_array_copy_call(node) {
			value := g.array_copy_receiver(id, '@spread', mut state)!
			return g.record_arrays['@spread ${value.term}'] or { g.spread_shape(value) }
		}
		if node.kind in [.ident, .array_init] {
			value := g.forgotten_value(id, mut state)!
			return g.spread_shape(value)
		}
	}
	g.hand_over(id, mut state)!
	return RecordArray{}
}

// Resolve aliases for the layout check only. Method lookup still needs the declared type.
fn (g &Generator) is_struct_array_element(element string) bool {
	if element.starts_with('&') { return false }
	layout := g.receiver_owner(element, '')
	return layout in g.structs && layout !in g.interfaces
}

// The row's declared type can be an alias of a dynamic or fixed array.
fn (g &Generator) is_row_type(element string) bool {
	return !element.starts_with('&') && container_kind(g.receiver_owner(element, '')) == 'array'
}

// A spread of a parameter or a large literal has a known length and
// element type even when there is no snapshot of its fields.
fn (g &Generator) spread_shape(value Value) RecordArray {
	if value.typ != .array || value.element_type != .opaque || value.length == '' {
		return RecordArray{}
	}
	element := element_type_name(value.type_name)
	if !g.is_struct_array_element(element) { return RecordArray{} }
	return RecordArray{ element: element, length: value.length }
}

// Sum the lengths without expanding any of the source arrays. Only the
// spread operands can contribute a symbolic number of elements.
fn (mut g Generator) spread_length(node &flat.Node, parts []RecordArray, mut state State) string {
	mut count := 0
	mut length := ''
	for part in parts {
		if part.length == '' {
			count += part.items.len
		} else if length == '' {
			length = part.length
		} else {
			length = g.grown_length(node, length, part.length, false, mut state)
		}
	}
	fixed := '(_ bv${count} ${g.word_bits})'
	if length == '' { return fixed }
	if count == 0 { return length }
	return g.grown_length(node, length, fixed, false, mut state)
}

// Keep at most max_copied_elements possible positions. A slice may have
// fewer live elements than its source, including none at all.
fn (records RecordArray) count_bound() int {
	if records.start == '' { return records.items.len }
	count := constant_length(records.length)
	return if count >= 0 { count } else { records.items.len }
}

fn (mut g Generator) join_record_spreads(parts []RecordArray) RecordArray {
	if parts.len == 1 { return parts[0] }
	// A leading spread determines the element type even when its slice is empty.
	element := parts[0].element
	mut items := []Value{}
	mut length := ''
	for part in parts {
		bound := part.count_bound()
		if bound == 0 { continue }
		if length == '' && part.start == '' {
			items << part.items
			continue
		}
		// A symbolic prefix places the next part at its actual length.
		// Positions outside the final length are never read.
		previous := items.len
		offset := if length == '' { '(_ bv${previous} ${g.word_bits})' } else { length }
		first := if length == '' { previous } else { 0 }
		for i in first .. previous + bound {
			position := '(_ bv${i} ${g.word_bits})'
			value := g.indexed_record(part, '(bvsub ${position} ${offset})')
			if i < previous {
				items[i] = g.merge_record('(bvult ${position} ${offset})', items[i], value)
			} else {
				items << value
			}
		}
		count := if part.start == '' { '(_ bv${bound} ${g.word_bits})' } else { part.length }
		length = g.define('(bvadd ${offset} ${count})', .integer).term
	}
	// Empty snapshots keep a source for unreachable checked reads.
	if items.len == 0 { return parts[0] }
	if length == '' { return RecordArray{ items: items, element: element } }
	return RecordArray{ items: items, element: element, start: g.zero_term(.integer), length: length }
}

fn (mut g Generator) spread_literal(node &flat.Node, fixed bool, local string, mut state State) !Value {
	if fixed || g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() {
		return g.failure(node, 'unsupported spread in an array literal')
	}
	children := g.a.children_of(node)
	operands := children.map(if g.is_spread(it) {
		g.a.child(g.a.node(it), 0)
	} else {
		it
	})
	active := operands.len > 1 && operands.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	mut known := local != ''
	mut parts := []RecordArray{}
	mut layout := ''
	mut bound := 0
	mut capture := true
	for i, id in operands {
		if active { restart_operand(marks, mut state) }
		if known {
			part := g.spread_part(id, g.is_spread(children[i]), mut state)!
			name := if part.items.len > 0 {
				part.items[0].record_name
			} else {
				g.receiver_owner(part.element, '')
			}
			if i == 0 { layout = name }
			known = name != '' && name == layout
			bound += part.count_bound()
			// An empty spread contributes its type but needs no saved fields.
			capture = capture && bound <= max_copied_elements
				&& (part.items.len > 0 || constant_length(part.length) == 0)
			parts << part
		} else {
			g.hand_over(id, mut state)!
		}
		if active {
			// A write can change another operand's source length or slice bounds.
			if known && g.effects_since(marks.last(), state).changed.len > 0 { known = false }
			marks << g.order_mark(true, state)
		}
	}
	if active {
		g.join_operands(operands, marks, mut state)
		g.check_operand_goals(operands, marks, state)!
	}
	if !known { return Value{ typ: .opaque } }
	element := parts[0].element
	term := g.fresh_array(.opaque)
	length := if capture {
		records := g.join_record_spreads(parts)
		// Even unreachable checked reads need a source item to select from.
		if records.items.len > 0 {
			g.record_arrays['${local} ${term}'] = records
		}
		if records.start == '' {
			'(_ bv${records.items.len} ${g.word_bits})'
		} else {
			records.length
		}
	} else {
		g.spread_length(node, parts, mut state)
	}
	return Value{
		typ:          .array
		element_type: .opaque
		type_name:    if !element.starts_with('&') && g.receiver_owner(element, '') == layout {
			'[]${element}'
		} else {
			''
		}
		term:         term
		length:       length
		fixed_length: -1
	}
}

// Look through signs and parentheses for type inference only. The expression
// still evaluates with its original sign, including negative zero.
fn (g &Generator) signed_literal_kind(id flat.NodeId) flat.NodeKind {
	mut child := g.a.node(id)
	for child.children_count == 1 && (child.kind == .paren
		|| (child.kind == .prefix && child.op in [.plus, .minus])) {
		child = g.a.child_node(child, 0)
	}
	return child.kind
}

// float_array_element follows the checker's numeric array inference. A declared
// f64 wins over f32, but a decimal literal takes the precision of an f32 element.
fn (g &Generator) float_array_element(children []flat.NodeId, values []Value, state State) Scalar {
	if values.any(!it.typ.is_float() && !it.typ.is_integer()) { return .opaque }
	if !values.any(it.typ == .float32) { return .float64 }
	mut element := Scalar.float32
	for i, value in values {
		if value.typ != .float64 { continue }
		if g.is_declared_float(children[i], state) { return .float64 }
		// A constant or compound expression may itself have a declared type.
		if g.signed_literal_kind(children[i]) != .float_literal { element = .opaque }
	}
	return element
}

// A conditional can build a struct in either branch. The first operand
// has already run, so check its effects before saving the other elements.
fn (g &Generator) stable_record_elements(children []flat.NodeId, before OrderMark, state State) bool {
	if g.a.node(children[0]).kind == .if_expr {
		effects := g.effects_since(before, state)
		if effects.memory || effects.changed.len > 0 { return false }
	} else if !g.stable_record_operand(children[0], state) {
		return false
	}
	return children[1..].all(g.stable_record_operand(it, state))
}

// The length in [size]Item can itself contain brackets.
fn fixed_literal_element(node &flat.Node) string {
	return flat.source_type_name(flat.source_type_syntax(node.typ).first_bracket_base())
}

// An explicit fixed array type takes precedence over the first element.
fn (g &Generator) record_literal_element(node &flat.Node) string {
	if node.typ != 0 { return g.type_key_at(node, fixed_literal_element(node)) }
	if node.children_count == 0 { return '' }
	return g.literal_elements[int(g.a.child(node, 0))]
}

fn (g &Generator) is_byte_literal(id flat.NodeId) bool {
	literal := g.a.node(id)
	if literal.kind != .int_literal { return false }
	magnitude := g.cast_magnitude(literal) or { return false }
	return magnitude <= 255
}

// An opaque element write can keep the array term. Only reuse the literal
// within the same memory epoch.
fn (g &Generator) byte_pop_key(term string) string {
	return 'byte-pop|${g.memory_epoch}|${term}'
}

fn (mut g Generator) array_alias_cast(node &flat.Node, shape Value, mut state State) !Value {
	id := g.unparenthesized(g.a.child(node, 0))
	source := g.a.node(id)
	array := if source.kind == .array_init {
		g.zero_array(source, mut state)!
	} else if g.a.children_of(source).any(g.is_spread(it)) {
		g.boxed_array_literal(source, mut state)!
	} else {
		// A direct array alias supplies the width of an immediate numeric
		// literal even when qualified. Chained and unexpanded aliases can
		// keep the operand's width. A bare [] always takes the resolved type.
		direct := g.direct_array_type(shape.alias_name) && !g.callconv_aliases[shape.alias_name]
		expected := if id == g.a.child(node, 0) && (source.children_count == 0 || direct) {
			shape.element_type
		} else {
			Scalar.opaque
		}
		g.array_literal_as(source, false, '', expected, false, mut state)!
	}
	// Some spreads give no length. The operands have already run.
	g.uses_arrays = true
	length := if array.typ == .array {
		array.length
	} else {
		g.fresh_length('${g.source_text(node)}.len')
	}
	if array.typ == .array && array.element_type == shape.element_type && array.element_bounds == '' {
		return Value{ ...shape, term: array.term, length: length }
	}
	// A cast can retain the operand's storage width. Built-in pops use the
	// runtime element size, but direct indexing can use the declared width.
	term := g.fresh_array(.opaque)
	if shape.element_type == .unsigned8 && array.element_type == .integer
		&& source.kind == .array_literal && source.typ == 0
		&& comptime_fact('little_endian') == 'true' && g.a.children_of(source).all(g.is_byte_literal(it)) {
		g.snapshots[g.byte_pop_key(term)] = array
	}
	return Value{ ...shape, element_type: .opaque, term: term, length: length }
}

fn (mut g Generator) array_literal(node &flat.Node, postfix_fixed bool, local string, mut state State) !Value {
	return g.array_literal_as(node, postfix_fixed, local, .opaque, false, mut state)
}

fn (mut g Generator) array_literal_as(node &flat.Node, postfix_fixed bool, local string, expected Scalar, direct_append bool, mut state State) !Value {
	// Both [a, b]! and [2]T[a, b] are fixed arrays.
	fixed := postfix_fixed || node.typ != 0
	if node.children_count == 0 {
		if fixed || g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'empty inferred array literals require a supported element type')
		}
		// An alias cast supplies the element type here. Otherwise the
		// destination decides it later, in `adopt_shape`.
		g.uses_arrays = true
		return Value{
			typ:          .array
			element_type: expected
			is_literal:   expected == .opaque
			term:         g.fresh_array(expected)
			length:       '(_ bv0 ${g.word_bits})'
			fixed_length: -1
		}
	}
	children := g.a.children_of(node)
	if children.any(g.is_spread(it)) { return g.spread_literal(node, fixed, local, mut state) }
	declared := if node.typ != 0 { fixed_literal_element(node) } else { '' }
	if node.typ != 0 {
		// In [1]Flag[false] the element is a Flag, even when its payload is a bool.
		element := g.type_key_at(node, declared)
		// Look through aliases for the layout, but keep the declared type for appends.
		layout := g.receiver_owner(element, '').all_before('[')
		// A chain that still names an alias after lookup has no known layout.
		if layout == unresolved_type || layout in g.boxed_types || layout in g.aliases {
			array := g.unmodeled_array_literal_from(node, fixed, children, false, mut state)!
			return Value{ ...array, type_name: '[${children.len}]${element}' }
		}
	}
	if first := g.opaque_operand(children[0], state) {
		return g.unmodeled_array_literal(node, fixed, first, mut state)
	}
	writes := g.memory_writes
	before := g.order_mark(local != '' && children.len <= max_copied_elements
		&& g.a.node(children[0]).kind == .if_expr, state)
	mut values := []Value{}
	mut has_value_branch := false
	for index, child in children {
		if g.contains_value_branch(child) { has_value_branch = true }
		if index == 0 && g.a.node(child).kind == .string_literal {
			return g.unmodeled_array_literal_from(node, fixed, children, true, mut state)
		}
		value := g.expression(child, mut state)!
		if value.typ in [.dictionary, .channel, .worker] {
			return g.failure(node, 'a map or handle cannot become an unmodeled value')
		}
		if index == 0 && !value.typ.is_scalar() && !value.typ.is_float() {
			// The first element was evaluated; the others are forgotten too.
			if value.typ == .record { g.record_invariant(node, value, mut state, false)! }
			g.escape_value(value, state)
			if value.typ == .record && value.interface_name == '' {
				// The element type survives even when writes or the size limit
				// prevent us from saving the fields. Evaluate each element once.
				element := g.record_literal_element(node)
				capture := local != '' && children.len <= max_copied_elements
					&& !g.record_carries_pointers(value.record_name, 0)
					&& g.stable_record_elements(children, before, state)
				if capture { values << value }
				for id in children[1..] {
					item := g.forgotten_value(id, mut state)!
					if capture { values << item }
				}
				array := g.unmodeled_array_literal_from(node, fixed,
					[]flat.NodeId{}, false, mut state)!
				if capture && writes == g.memory_writes && values.all(it.typ == .record
					&& it.interface_name == '' && it.record_name == value.record_name) {
					g.record_arrays['${local} ${array.term}'] = RecordArray{
						items:   values
						element: element
					}
				}
				if element == '' || element.starts_with('&')
					|| g.receiver_owner(element, '') != value.record_name {
					return array
				}
				size := if array.fixed_length >= 0 { children.len.str() } else { '' }
				return Value{ ...array, type_name: '[${size}]${element}' }
			}
			return g.unmodeled_array_literal(node, fixed, value, mut state)
		}
		values << value
	}
	if has_value_branch && values.any(it.promoted) {
		return g.failure(node, 'promoted narrow array elements beside value branches require explicit typed variables')
	}
	// Direct appends already checked each numeric literal, including signs.
	// For alias casts only bare literals take the expected width.
	element := if node.typ != 0 {
		g.scalar(node, declared) or { Scalar.opaque }
	} else if expected != .opaque && (direct_append || children.all(g.a.node(it).kind in [
		.int_literal,
		.float_literal,
	])) {
		expected
	} else if values.any(it.typ.is_float()) {
		g.float_array_element(children, values, state)
	} else {
		values[0].typ
	}
	if (!element.is_scalar() && !element.is_float())
		|| (element.is_float() && children.len > 1 && children.any(g.can_change(it))) {
		// All elements have already been evaluated. Keep only the length when
		// the storage type or the order of floating-point effects is unknown.
		return g.unmodeled_array_literal_from(node, fixed, []flat.NodeId{}, false, mut state)
	}
	if element.is_float() { g.uses_floats = true }
	g.uses_arrays = true
	symbol := 'a${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${symbol}_base () ${g.array_sort(element)})'
	mut term := '${symbol}_base'
	for index, value in values {
		// A sign around an out-of-range integer such as -(0x100000000)
		// can leave a symbolic int with a narrower range than the literal.
		converted := if element.is_float() && (value.unknown_literal
			|| (direct_append && value.typ.is_integer() && !value.is_literal)) {
			g.fresh_scalar('literal', element)
		} else if (node.typ != 0 || expected != .opaque) && element.is_float() && value.typ.is_integer() && value.is_literal {
			// Integer literals can round when stored in a declared float array.
			g.integer_as_float(value, element)
		} else {
			g.stored_value(g.coerce(node, value, element, false)!)
		}
		term = '(store ${term} (_ bv${index} ${g.word_bits}) ${converted.term})'
	}
	g.definitions << '(define-fun ${symbol} () ${g.array_sort(element)} ${term})'
	mut bounds := ''
	if !fixed && element == .integer {
		first := g.a.node(children[0])
		if first.kind == .cast_expr {
			if decl := g.alias_nodes[g.alias_key(first, first.value_text())] {
				bounds = g.a.node(decl).integer_range()
			}
		}
	}
	return Value{
		element_bounds: bounds
		term:           symbol
		typ:            .array
		element_type:   element
		length:         '(_ bv${values.len} ${g.word_bits})'
		fixed_length:   if fixed { values.len } else { -1 }
	}
}

fn (mut g Generator) string_literal(node &flat.Node) !Value {
	source := g.source_text(node)
	if source in string_pseudo_variables {
		return g.fresh_text(source)
	}
	if source.len > 1 && source[0] == `r` && source[1] in [`'`, `"`] && !g.in_contract {
		return g.fresh_text(source)
	}
	if source.len == 0 || (source[0] != u8(39) && source[0] != u8(34)) {
		return g.failure(node, 'prefixed string literals are unsupported')
	}
	// The parser decodes escapes such as `\n`, `\x41` and `\u00e9` into the
	// bytes that the program sees at run time.
	g.uses_arrays = true
	symbol := 'a${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${symbol}_base () ${g.array_sort(.unsigned8)})'
	// Tables in the source can have many thousands of bytes, so the nested term is written
	// in one go.
	mut term := strings.new_builder(node.value.len * 40 + 32)
	term.write_string('(store '.repeat(node.value.len))
	term.write_string('${symbol}_base')
	for index, byte in node.value.bytes() {
		term.write_string(' (_ bv${index} ${g.word_bits}) (_ bv${byte} 8))')
	}
	g.definitions << '(define-fun ${symbol} () ${g.array_sort(.unsigned8)} ${term.str()})'
	g.text_literals[symbol] = node.value
	return Value{
		term:         symbol
		typ:          .text
		element_type: .unsigned8
		length:       '(_ bv${node.value.len} ${g.word_bits})'
		fixed_length: node.value.len
	}
}

fn (mut g Generator) constant_value(node &flat.Node, name string) !Value {
	file := g.node_files[int(node.pos.id)] or { g.file }
	scope := if file in g.constant_scopes { g.constant_scopes[file] } else { g.constants }
	// When main shadows a builtin, shadowed_builtin_const_key can give
	// another module's alias the builtin type even though C emits the
	// module's own literal. An inferred local can then truncate the value.
	if g.constant_stack.len > 0 && g.modules[file] !in ['main', 'builtin']
		&& name in scope && name in g.module_constants['main'] && name in g.module_constants['builtin'] {
		builtin_type := g.builtin_constant_types[name].numeric_type
		if builtin_type == '' || g.constant_type(g.a, scope[name]).numeric_type != builtin_type {
			return g.failure(node, 'constant initializer depends on a shadowed builtin')
		}
	}
	return g.constant_in(node, name, scope)
}

// imported_constant resolves `time.second` to the constant `second` of the
// imported module `time`, evaluated in its own module.
fn (mut g Generator) imported_constant(node &flat.Node, state State) ?Value {
	if node.children_count != 1 { return none }
	owner := g.a.child_node(node, 0)
	if owner.kind != .ident || owner.children_count != 0 || owner.value in state.bindings {
		return none
	}
	file := g.node_files[int(node.pos.id)] or { g.file }
	module_name := g.file_imports[file][owner.value] or { return none }
	if module_name !in g.module_constants || node.value !in g.module_constants[module_name] {
		return none
	}
	// A blocked name, such as a global or a constant with attributes, has no
	// initializer to read; the fallbacks of `constant_in` would read the
	// importing module's declarations. Deferred validation replays lookups in
	// the current file's scope only.
	id := g.module_constants[module_name][node.value]
	if int(id) < 0 || int(id) >= g.a.nodes.len || g.validating_defer { return none }
	return g.constant_in(node, node.value, g.module_constants[module_name]) or { return none }
}

fn (mut g Generator) constant_in(node &flat.Node, name string, scope map[string]flat.NodeId) !Value {
	id := scope[name] or {
		file, _ := g.node_source(node)
		if value := g.function_name_value(qualified_function(g.modules[file], name)) {
			return value
		}
		return g.function_name_value(name) or { return g.builtin_bound(node, name) }
	}
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		if value := g.global_read(node, name) { return value }
		if !g.in_contract && g.constant_stack.len == 0 && !g.validating_defer {
			// One of several declarations, for different targets.
			return Value{ typ: .opaque }
		}
		return g.failure(node, 'constant/global declaration requires unsupported resolution')
	}
	key := int(id).str()
	if value := g.constant_values[key] {
		return g.initialized_value(node, name, g.current_constant(name, value), id, scope)
	}
	if key in g.constant_stack { return g.failure(node, 'recursive constant initializer') }
	if g.validating_defer && g.constant_stack.len == 0 {
		g.validation_constants << DeferredConstant{
			node: *node
			name: name
		}
	}
	if value := g.called_constant(id, name) {
		if value.typ == .opaque && g.in_contract {
			return g.failure(node, '`${name}` has a type outside the verification model')
		}
		g.constant_values[key] = value
		return value
	}
	initializer := g.a.node(id)
	initializer_file := g.node_files[int(initializer.pos.id)] or { g.file }
	source := g.sources[initializer_file] or { g.source }
	if initializer.kind == .offsetof_expr {
		if g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'unsupported constant initializer')
		}
		// The C compiler lays out the struct.
		return Value{ typ: .opaque }
	}
	function_preflight(initializer_file, source, initializer.pos.offset, initializer.pos.end, pref.new_preferences())!
	g.constant_stack << key
	defer { g.constant_stack.delete_last() }
	mut constant_state := State{}
	saved_enum := g.expected_enum
	mut value := g.expression(id, mut constant_state) or {
		if g.in_contract || g.constant_stack.len > 1 { return err }
		g.expected_enum = saved_enum
		// Nothing is known about a constant that the model cannot evaluate.
		Value{
			typ:       .opaque
			type_name: if initializer.kind == .struct_init {
				g.type_name_in(g.modules[initializer_file], initializer.value_text())
			} else if initializer.kind == .map_init {
				// The types of the keys and the values are not needed.
				'map[]'
			} else {
				''
			}
		}
	}
	// The C backend materializes every byte constant, while other scalar
	// constants can be macros or storage depending on address/field-name use.
	// Reject promoted expressions whose value would differ at that boundary.
	if value.typ == .unsigned8 { value = g.stored_value(value) }
	if value.promoted {
		return g.failure(initializer, 'promoted narrow constant initializers require an explicit cast')
	}
	g.constant_values[key] = value
	return g.initialized_value(node, name, g.current_constant(name, value), id, scope)
}

fn (g &Generator) builtin_bound(node &flat.Node, name string) !Value {
	if !name.starts_with('min_') && !name.starts_with('max_') {
		return g.failure(node, 'unknown variable or constant `${name}`')
	}
	type_name := name[4..]
	if type_name !in ['int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64'] {
		return g.failure(node, 'unknown builtin constant `${name}`')
	}
	typ := g.scalar(node, type_name)!
	term := if name.starts_with('max_') {
		'(_ bv${g.maximum(typ)} ${g.width(typ)})'
	} else if typ.is_unsigned() {
		'(_ bv0 ${g.width(typ)})'
	} else {
		g.minimum_bits(typ)
	}
	return Value{ term: term, typ: typ }
}

// array_length gives the length of a fixed array type: a decimal literal, or a
// constant such as `buffer_size` of the module that spells the type at `node`.
fn (g &Generator) array_length(node &flat.Node, text string) ?int {
	if text != '' && text.bytes().all(it.is_digit()) {
		return int(strconv.parse_uint(text, 10, 31) or { return none })
	}
	if text.contains_any('+-*() ') {
		// `[(bins + 1) * 2]T`
		value := g.computed_length(node, text.trim_space())?
		return if value >= 0 && value <= max_i32 { int(value) } else { none }
	}
	file, _ := g.node_source(node)
	mut module_name := g.modules[file]
	if text.contains('.') {
		module_name = g.file_imports[file][text.all_before('.')] or { return none }
	}
	value := g.static_integer(g.module_constants[module_name][text.all_after('.')] or {
		return none
	}, module_name, 0) or { return none }
	return if value >= 0 && value <= max_i32 { int(value) } else { none }
}

// computed_length evaluates the text of a constant expression with `+`, `-` and `*`.
fn (g &Generator) computed_length(node &flat.Node, text string) ?i64 {
	source := comptime_strip_parens(text)
	for operators in ['+-', '*'] {
		mut depth := 0
		// The last operator binds the least, as in `a - b - c`.
		for i := source.len - 1; i > 0; i-- {
			ch := source[i]
			if ch == `)` {
				depth++
			} else if ch == `(` {
				depth--
			} else if depth == 0 && operators.contains(ch.ascii_str()) {
				left := g.computed_length(node, source[..i])?
				right := g.computed_length(node, source[i + 1..])?
				value := match ch {
					`+` { left + right }
					`-` { left - right }
					else { left * right }
				}
				return if value >= 0 && value <= max_i32 { value } else { none }
			}
		}
	}
	if source == '' || source.contains_any('+-*() ') { return none }
	return i64(g.array_length(node, source)?)
}

// static_integer evaluates a constant initializer such as `4 * page_size`.
fn (g &Generator) static_integer(id flat.NodeId, module_name string, depth int) ?i64 {
	if int(id) < 0 || int(id) >= g.a.nodes.len || depth > 16 { return none }
	node := g.a.node(id)
	match node.kind {
		.int_literal {
			value := (g.integer_literal(node, false) or { return none }).literal_integer
			return if value >= 0 && value <= max_i32 { value } else { none }
		}
		.paren {
			if node.children_count != 1 { return none }
			return g.static_integer(g.a.child(node, 0), module_name, depth + 1)
		}
		.ident {
			return g.static_integer(g.module_constants[module_name][node.value] or { return none }, module_name,
				depth + 1)
		}
		.infix {
			if node.children_count != 2 || node.op !in [.plus, .minus, .mul] { return none }
			left := g.static_integer(g.a.child(node, 0), module_name, depth + 1)?
			right := g.static_integer(g.a.child(node, 1), module_name, depth + 1)?
			value := match node.op {
				.plus { left + right }
				.minus { left - right }
				else { left * right }
			}
			return if value >= 0 && value <= max_i32 { value } else { none }
		}
		else {
			return none
		}
	}
}

// array_shape returns the element type and fixed length (-1 for dynamic) of a
// scalar array type such as `[]u8` or `[4]int`.
fn (g &Generator) array_shape(node &flat.Node, name string) !(Scalar, int) {
	end := name.index(']') or { return g.failure(node, 'invalid array type') }
	mut fixed_length := -1
	if end > 1 {
		fixed_length = g.array_length(node, name[1..end]) or {
			return g.failure(node, 'fixed array lengths must be nonnegative decimal constants')
		}
	}
	element := g.scalar(node, name[end + 1..]) or { Scalar.opaque }
	if !element.is_integer() && element != .boolean && !element.is_float() {
		return Scalar.opaque, fixed_length
	}
	return element, fixed_length
}

// string_slice models `s[low..high]`, flattened to the string, the optional
// low bound (`empty` when left out) and the optional high bound. The result is
// a fresh string reading the same bytes; strings are immutable, so sharing them
// is unobservable. Array slices use array_view.
fn (mut g Generator) string_slice(node &flat.Node, local string, mut state State) !Value {
	if node.children_count !in [2, 3] || (node.op != .none && (g.in_contract
		|| g.constant_stack.len > 0)) {
		return g.failure(node, 'unsupported slice expression')
	}
	value := g.expression(g.a.child(node, 0), mut state)!
	return g.slice_from(node, value, local, false, mut state)
}

fn (mut g Generator) slice_from(node &flat.Node, value Value, local string, copying bool, mut state State) !Value {
	if (node.op != .none || value.typ == .opaque) && !g.in_contract && g.constant_stack.len == 0 {
		return g.unmodeled_slice(node, value, mut state)
	}
	if value.typ == .array {
		return g.array_view(node, value, local, copying, mut state)
	}
	if value.typ != .text { return g.failure(node, 'slicing requires an array or a string') }
	start, length, known, _ := g.slice_range(node, value, mut state)!
	return g.string_slice_value(node, value, start, length, known)
}

fn (mut g Generator) string_slice_value(node &flat.Node, value Value, start string, length string, known int) !Value {
	if value.text_parts + 1 > max_text_parts {
		// A long chain of slices keeps the length and forgets the bytes.
		return g.text_of_length(length)
	}
	body := value.element_at('(bvadd i ${start})')
	return g.text_value(node, body, length, known, value.text_parts + 1)
}

// unmodeled_slice translates `s#[low..high]`, whose bounds V clamps, and a slice of
// a value whose length or type is not known here.
fn (mut g Generator) unmodeled_slice(node &flat.Node, value Value, mut state State) !Value {
	if value.typ !in [.text, .array, .opaque] || value.pointer {
		return g.failure(node, 'slicing requires an array or a string')
	}
	bounds := g.a.children_of(node)[1..]
	active := bounds.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	for id in bounds {
		if active { restart_operand(marks, mut state) }
		if g.a.node(id).kind != .empty {
			bound := g.expression(id, mut state)!
			if !bound.typ.is_integer() && (bound.typ != .opaque || bound.pointer) {
				return g.failure(node, 'a slice bound must be an integer')
			}
		}
		if active { marks << g.order_mark(true, state) }
	}
	if active {
		g.join_operands(bounds, marks, mut state)
		g.check_operand_goals(bounds, marks, state)!
		if g.reread_sequence(g.a.child(node, 0), value, state) == none {
			g.check_order(g.a.child(node, 0), g.effects_since(marks[0], state), state)!
		}
	}
	if node.op == .none {
		inside := g.open_goal(node, 'slice bounds are in range', '${g.source_text(node)} is in range', mut
			state)
		state.path = g.path_and(state.path, inside)
	}
	if value.typ == .opaque {
		name := container_text(value.type_name)
		count := if name.starts_with('[') { name[1..].all_before(']') } else { '' }
		return Value{
			typ:       .opaque
			type_name: value.type_name.replace_once('[${count}]', '[]')
		}
	}
	length := g.fresh_length('${g.source_text(node)}.len')
	state.path = g.path_and(state.path, '(bvule ${length} ${value.length})')
	if value.typ == .text { return g.text_of_length(length) }
	return g.shared_array_slice(node, value, length, value.type_name, state)
}

// ArrayCopy describes the initial contents of a slice. For a live view
// the source and start are relative to the array that owns the buffer.
struct ArrayCopy {
	// Only a real slice marks the allocation for detachment on pop.
	// A tail created by pop_left alone does not set that marker.
	is_slice bool
	base     string
	source   string
	start    string
	length   string
}

// A view shares its source buffer even when its contents can be expressed
// using an earlier copy. A store or append cannot introduce an alias to
// another live allocation, even if the array grows.
fn (mut g Generator) inherit_array_buffer(term string, source string) {
	if buffer := g.array_buffers[source] { g.array_buffers[term] = buffer }
}

// A store keeps the original base for unchanged cells. A live view can
// fold through another view, but must stop at an independent copy.
fn (mut g Generator) record_slice(term string, source string, start string, length string, is_slice bool) {
	origin := g.array_copies[source] or { ArrayCopy{} }
	// A shifted owner must keep its own allocation as the source, even
	// if the initial contents came from an independent clone.
	same_buffer := g.array_buffers[source] == g.array_buffers[origin.source]
	nested := origin.base == source && if g.escaped_terms[term] {
		g.escaped_terms[source] && same_buffer
	} else {
		g.array_buffers[term] != g.array_buffers[source] || same_buffer
	}
	g.array_copies[term] = ArrayCopy{
		is_slice: is_slice
		base:     term
		source:   if nested { origin.source } else { source }
		start:    if nested { '(bvadd ${origin.start} ${start})' } else { start }
		length:   length
	}
}

// A branch can replace an array or detach it with pop on just one path.
// Keep the two possible sources separate until an indexed store selects
// which buffer changes. A resize invalidates the choice.
struct ArrayChoice {
	condition string
	left      string
	right     string
	length    string
}

fn (g &Generator) known_array_choice(array Value) ?ArrayChoice {
	choice := g.array_choices[array.term] or { return none }
	if choice.length != array.length || choice.left !in g.array_buffers
		|| choice.right !in g.array_buffers {
		return none
	}
	return choice
}

// A change to the managed slice marker invalidates either form of storage.
fn (mut g Generator) forget_array_buffer(term string) {
	g.array_buffers.delete(term)
	g.array_choices.delete(term)
}

// A store updates only the buffer selected on this path. On the other
// path a saved view still reads the contents from before the branch.
fn (mut g Generator) store_in_branch(element Scalar, condition string, updated string, source string) string {
	term := g.array_term(element, '(ite ${condition} ${updated} ${source})')
	g.inherit_array_buffer(term, source)
	if origin := g.array_copies[source] { g.array_copies[term] = origin }
	return term
}

// A tail can still write into its source allocation. A clone may have
// the same initial cells, but writes to it never reach the original.
fn (g &Generator) array_tail(term string) ?ArrayCopy {
	origin := g.array_copies[term] or { return none }
	if origin.base != term || term !in g.array_buffers
		|| g.array_buffers[term] != g.array_buffers[origin.source] {
		return none
	}
	return origin
}

// A view saved before pop_left keeps its original offset. For a view
// saved between two pops, include the offset of the intermediate tail.
fn (g &Generator) updated_view(term string, before string, after string) ?(string, string) {
	view := g.array_copies[term] or { return none }
	if view.base != term { return none }
	if view.source == before { return after, view.start }
	old := g.array_tail(before)?
	next := g.array_tail(after)?
	if old.start != next.start { return none }
	if view.source == old.source { return next.source, view.start }
	middle := g.array_tail(view.source)?
	if middle.source != old.source { return none }
	return next.source, '(bvadd ${middle.start} ${view.start})'
}

// Match the view to its own buffer. A view unrelated to both branches
// is disjoint from either store.
fn (g &Generator) array_write_for_view(term string, previous string, updated string) (string, string) {
	// A view taken after the join reads the selected array directly.
	if previous == '' || g.array_choices.len == 0 || term !in g.array_buffers {
		return previous, updated
	}
	old := g.array_choices[previous] or { return previous, updated }
	next := g.array_choices[updated] or { return previous, updated }
	if g.array_buffers[term] == g.array_buffers[old.left] { return old.left, next.left }
	return old.right, next.right
}

// A view taken after a branch can use either allocation. A later pop
// separates the owner from both, so writes to it leave the view intact.
fn (g &Generator) view_is_disjoint(term string, written string) bool {
	if written == '' { return false }
	if buffer := g.array_buffers[term] { return buffer != written }
	view := g.array_copies[term] or { return false }
	if view.base != term { return false }
	choice := g.array_choices[view.source] or { return false }
	left := g.array_buffers[choice.left] or { return false }
	right := g.array_buffers[choice.right] or { return false }
	return written != left && written != right
}

// A conditional store can give both the owner and its views new terms.
// Reconnect a view only if both arms refer to the corresponding owner at
// the same offset. A pop or reallocation can break this relation.
fn (mut g Generator) merge_array_views(condition string, yes State, no State, joined State) {
	mut sources := map[string]string{}
	mut owners := map[string]string{}
	for name, binding in joined.bindings {
		value := binding.value
		if !binding.is_mut || value.typ != .array { continue }
		left := yes.bindings[name].value.term
		right := no.bindings[name].value.term
		if left == right { continue }
		if value.term in g.array_buffers {
			sources['${left} ${right}'] = value.term
			// A conditional write through a tail also changes the original
			// buffer. Join that buffer once for all views saved before the pop.
			if !g.escaped[name] || value.term in g.array_copies || g.escaped_terms[value.term] {
				continue
			}
			a := g.array_tail(left) or { continue }
			b := g.array_tail(right) or { continue }
			if a.start != b.start || a.length != value.length || b.length != value.length
				|| g.array_copies[a.source].base != g.array_copies[b.source].base {
				continue
			}
			source := g.store_in_branch(value.element_type, condition, a.source, b.source)
			g.record_slice(value.term, source, a.start, value.length, a.is_slice && b.is_slice)
			sources['${a.source} ${b.source}'] = source
		} else if value.fixed_length < 0 && !g.escaped_terms[value.term] && !g.escaped_header(name)
			&& left in g.array_buffers && right in g.array_buffers
			&& g.array_buffers[left] != g.array_buffers[right] {
			g.array_choices[value.term] = ArrayChoice{condition, left, right, value.length}
			owners[left] = value.term
			owners[right] = value.term
		}
	}
	if !g.shares_locals || g.array_copies.len == 0 || (sources.len == 0 && owners.len == 0) {
		return
	}
	for name, binding in joined.bindings {
		if !g.is_shared_view(binding) { continue }
		value := binding.value
		buffer := g.array_buffers[value.term] or { continue }
		left := yes.bindings[name].value.term
		right := no.bindings[name].value.term
		if left == right { continue }
		a := g.array_copies[left] or { continue }
		b := g.array_copies[right] or { continue }
		if a.base != left || b.base != right || a.start != b.start { continue }
		key := '${a.source} ${b.source}'
		source := sources[key] or {
			// Only one arm still owns this buffer. Join the contents the
			// views actually saw, including writes before the other arm
			// detached. Reuse that source for every offset into the buffer.
			if g.array_buffers[a.source] != buffer || g.array_buffers[b.source] != buffer {
				continue
			}
			owner := owners[a.source] or { owners[b.source] or { continue } }
			choice := g.array_choices[owner] or { continue }
			if choice.left != a.source && choice.right != b.source { continue }
			live := g.store_in_branch(value.element_type, condition, a.source, b.source)
			g.array_choices[owner] = ArrayChoice{
				...choice
				left:  if choice.left == a.source { live } else { choice.left }
				right: if choice.right == b.source { live } else { choice.right }
			}
			sources[key] = live
			live
		}
		if g.array_buffers[source] == buffer {
			g.record_slice(value.term, source, a.start, value.length, a.is_slice && b.is_slice)
		}
	}
}

// constrain_copied_element relates just the requested cell of the initial
// buffer to the source. Later stores may override that cell independently.
fn (mut g Generator) constrain_copied_element(term string, index string) {
	mut origin := g.array_copies[term] or { return }
	mut cell := index
	for {
		position := '(bvadd ${origin.start} ${cell})'
		equal := '(= (select ${origin.base} ${cell}) (select ${origin.source} ${position}))'
		g.definitions << '(assert (=> (bvult ${cell} ${origin.length}) ${equal}))'
		// A store between slices prevents folding the offsets. Constrain
		// the earlier copy too, in case the store left this cell untouched.
		origin = g.array_copies[origin.source] or { return }
		cell = g.define(position, .integer).term
	}
}

// array_view models a checked slice. Fixed arrays and both implicit and
// explicit clones copy the selected elements into independent storage.
fn (mut g Generator) array_view(node &flat.Node, value Value, local string, cloning bool, mut state State) !Value {
	if g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'array slices share their buffer and are not supported here')
	}
	writes := g.memory_writes
	start, length, known, low := g.slice_range(node, value, mut state)!
	// A fixed array slice dispatches methods on the dynamic array type.
	type_name := if value.fixed_length >= 0 && value.type_name != '' {
		value.type_name.replace_once('[${value.fixed_length}]', '[]')
	} else {
		value.type_name
	}
	save_view := value.fixed_length < 0 && !cloning && local != '' && value.element_type != .opaque
		&& g.a.child_node(node, 0).kind == .ident
	stable := (value.fixed_length >= 0 || cloning || save_view)
		&& writes == g.memory_writes
		&& !g.a.children_of(node)[1..].any(g.may_write(it))
	records := if stable && local != '' && value.element_type == .opaque {
		// A temporary uses the destination name at each step of the copy.
		// Always recheck a named source for escapes after evaluating the bounds.
		source := g.a.child_node(node, 0)
		if cloning && source.kind != .ident {
			g.record_arrays['${local} ${value.term}'] or { RecordArray{} }
		} else {
			g.local_records(source, state) or { RecordArray{} }
		}
	} else {
		RecordArray{}
	}
	if stable && (value.element_type != .opaque || records.items.len > 0) {
		count := if known >= 0 { '(_ bv${known} ${g.word_bits})' } else { length }
		if save_view {
			// Keep a separate term so writes can update a live view
			// without changing snapshots taken before the write.
			view := g.shared_array_slice(node, value, count, type_name, state)!
			g.inherit_array_buffer(view.term, value.term)
			g.record_slice(view.term, value.term, start, count, true)
			return view
		}
		term := g.fresh_array(value.element_type)
		if value.element_type != .opaque {
			g.array_buffers[term] = term
			g.record_slice(term, value.term, start, count, false)
		} else if known <= 0 || records.start != '' {
			// Slicing an earlier symbolic copy adds its captured offset.
			offset := if records.start == '' { start } else { '(bvadd ${records.start} ${start})' }
			g.record_arrays['${local} ${term}'] = RecordArray{
				...records
				start:  offset
				length: count
			}
		} else if low >= 0 && low <= records.items.len - known {
			// Invalid bounds must yield a counterexample without indexing
			// outside the verifier's own snapshot.
			g.record_arrays['${local} ${term}'] = RecordArray{
				...records
				items: records.items[low..low + known]
			}
		}
		return Value{
			...value
			term:         term
			length:       count
			type_name:    type_name
			fixed_length: -1
		}
	}
	return g.shared_array_slice(node, value, length, type_name, state)
}

fn (mut g Generator) shared_array_slice(node &flat.Node, value Value, length string, type_name string, state State) !Value {
	if root := g.address_root(g.a.child(node, 0)) {
		if binding := state.bindings[root] {
			if binding.is_mut { g.share_local(node, root)! }
			// A dynamic field slice shares the elements without exposing the
			// enclosing record or the field's array header. A fixed array can
			// store its elements directly inside the record.
			if binding.is_mut || binding.value.typ != .record || value.fixed_length >= 0 {
				g.escaped[root] = true
			}
		}
	}
	g.shares_locals = true
	term := g.fresh_array(value.element_type)
	g.escaped_terms[term] = true
	return Value{
		...value
		term:         term
		length:       length
		type_name:    type_name
		fixed_length: -1
	}
}

// slice_range checks the bounds of `value[low..high]` and returns the start and
// length as `int` terms, then the known count and lower bound (-1 if unknown).
fn (mut g Generator) slice_range(node &flat.Node, value Value, mut state State) !(string, string, int, int) {
	length64 := g.resize(value.length, .integer, .unsigned64)
	active := g.can_change(g.a.child(node, 1))
		|| (node.children_count == 3 && g.can_change(g.a.child(node, 2)))
	mark := g.order_mark(active, state)
	before := state.path
	low, known_low := g.slice_bound(node, g.a.child(node, 1), '(_ bv0 64)', 0, mut state)!
	lowered := state.path
	if active { state.path = before }
	mut high := length64
	mut known_high := if value.typ == .array && value.fixed_length < 0 {
		constant_length(value.length)
	} else {
		value.fixed_length
	}
	if node.children_count == 3 {
		high, known_high = g.slice_bound(node, g.a.child(node, 2), length64, known_high, mut state)!
	}
	if active {
		state.path = g.path_and(lowered, state.path)
		effects := g.effects_since(mark, state)
		bounds := g.a.children_of(node)[1..]
		for operand in bounds {
			if !g.can_change(operand) || bounds.all(g.can_change(it)) {
				g.check_order(operand, effects, state)!
			}
		}
		if g.reread_sequence(g.a.child(node, 0), value, state) == none {
			g.check_order(g.a.child(node, 0), effects, state)!
		}
	}
	bounds := '(and (bvule ${low} ${high}) (bvule ${high} ${length64}))'
	g.safety(node, 'slice bounds are in range', bounds, mut state)
	state.path = g.path_and(state.path, bounds)
	start := g.resize(low, .unsigned64, .integer)
	// Preserve an exact zero for spreads, including a[i..i]. Compare the
	// evaluated bounds only after checking both and their range.
	if value.typ == .array && value.element_type == .opaque
		&& (low == high || (known_low >= 0 && known_low == known_high)) {
		return start, g.zero_term(.integer), 0, known_low
	}
	length := g.resize('(bvsub ${high} ${low})', .unsigned64, .integer)
	known := if known_low >= 0 && known_high >= known_low { known_high - known_low } else { -1 }
	return start, length, known, known_low
}

// Keep the known value alongside the unsigned term so a bound is evaluated
// only once. A negative bound still fails its own obligation.
fn (mut g Generator) slice_bound(node &flat.Node, id flat.NodeId, default string, known_default int, mut state State) !(string, int) {
	if g.a.node(id).kind == .empty { return default, known_default }
	mut bound := g.expression(id, mut state)!
	if bound.typ == .opaque && !bound.pointer && !g.in_contract && g.constant_stack.len == 0 {
		bound = g.fresh_scalar(g.source_text(g.a.node(id)), .signed64)
	}
	if !bound.typ.is_integer() { return g.failure(node, 'a slice bound must be an integer') }
	bound_type := g.actual_type(bound)
	bound64 := g.resize(bound.term, bound_type, .unsigned64)
	if !bound_type.is_unsigned() {
		nonnegative := '(bvsge ${bound64} (_ bv0 64))'
		g.safety(node, 'slice bound is not negative', nonnegative, mut state)
		state.path = g.path_and(state.path, nonnegative)
	}
	known := if bound.is_literal && bound.typ == .integer && bound.literal_integer >= 0
		&& bound.literal_integer <= max_i32 {
		int(bound.literal_integer)
	} else {
		-1
	}
	return bound64, known
}
