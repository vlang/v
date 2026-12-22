module verify

import v.flat

// Dynamic array assignment can share storage. Only a fresh literal or clone
// may become mutable, and no local may keep an alias to a mutable array.
fn (g &Generator) check_array_source(id flat.NodeId, mutable bool, state State) ! {
	inner := g.unwrap_value(id)
	if inner != id {
		g.check_array_source(inner, mutable, state)!
		return
	}
	node := g.a.node(id)
	g.check_forwarded_arrays(id, state)!
	if node.kind in [.array_literal, .array_init] { return }
	if node.kind == .call && node.children_count == 1 {
		callee := g.a.child_node(node, 0)
		if callee.kind == .selector && callee.value == 'clone' { return }
	}
	if mutable || (node.kind == .ident && state.bindings[node.value].is_mut) {
		return g.failure(node, 'mutable array aliases are unsupported, use .clone()')
	}
}

// unwrap_value removes parentheses and `unsafe` around one expression, which
// name the same storage as the expression inside.
fn (g &Generator) unwrap_value(id flat.NodeId) flat.NodeId {
	mut current := id
	for int(current) >= 0 && int(current) < g.a.nodes.len {
		node := g.a.node(current)
		if node.kind == .paren && node.children_count == 1 && node.value == '' {
			current = g.a.child(node, 0)
		} else if node.kind == .block && node.value == 'unsafe' && node.children_count == 1
			&& g.a.child_node(node, 0).kind == .expr_stmt
			&& g.a.child_node(node, 0).children_count == 1 {
			current = g.a.child(g.a.child_node(node, 0), 0)
		} else {
			break
		}
	}
	return current
}

// check_forwarded_arrays rejects a branch, handler or block whose value can be
// a local dynamic array, as `$if x { a } $else { b }` or `f() or { a }`. The
// result shares the buffer of a local that the expression does not name.
fn (g &Generator) check_forwarded_arrays(id flat.NodeId, state State) ! {
	node := g.a.node(g.unwrap_value(id))
	if node.kind !in [.block, .comptime_if, .if_expr, .match_stmt, .or_expr] { return }
	// The call in `f(a) or { b }` or `f(a)!` checks its own arguments.
	children := g.a.children_of(node)
	parts := if node.kind == .or_expr && children.len > 0 { children[1..] } else { children }
	for name, binding in state.bindings {
		if binding.value.typ == .array && binding.value.fixed_length < 0
			&& parts.any(g.mentions_ident(it, name)) {
			return g.failure(node, 'the value can share storage with the array `${name}`')
		}
	}
}

// Explicit stores keep the default Z3 and cvc5 array theories compatible.
const max_zero_elements = 64

// The largest length an array initializer may request.
const max_i32 = 2147483647

fn (mut g Generator) zero_array(node &flat.Node, mut state State) !Value {
	text := node.typ_text()
	fixed := text.starts_with('[') && !text.starts_with('[]')
	if !fixed && text != '[]${node.value_text()}' {
		return g.failure(node, 'unsupported dynamic array initializer')
	}
	mut element := Scalar.opaque
	mut fixed_length := -1
	if fixed {
		element, fixed_length = g.array_shape(node, text)!
	} else {
		element = g.scalar(node, node.value_text()) or { Scalar.opaque }
		if element != .boolean && !element.is_integer() && !element.is_float() {
			element = .opaque
		}
	}
	mut len_id := flat.empty_node
	mut cap_id := flat.empty_node
	mut init_id := flat.empty_node
	for id in g.a.children_of(node) {
		field := g.a.node(id)
		if field.kind != .field_init || field.children_count != 1 {
			return g.failure(node, 'unsupported array initializer field')
		}
		match field.value {
			'len' { len_id = g.a.child(field, 0) }
			'cap' { cap_id = g.a.child(field, 0) }
			'init' { init_id = g.a.child(field, 0) }
			else { return g.failure(node, 'unsupported array initializer field') }
		}
	}
	if fixed && (len_id != flat.empty_node || cap_id != flat.empty_node) {
		return g.failure(node, 'unsupported fixed array initializer')
	}
	// Zero values of other types can run their defaults.
	file, _ := g.node_source(node)
	if element == .opaque && (fixed_length > 0 || len_id != flat.empty_node)
		&& init_id == flat.empty_node
		&& g.type_runs_code(g.modules[file], node.value_text(), 0) {
		return g.failure(node, 'array elements with computed defaults are unsupported')
	}
	mut length := '(_ bv${if fixed { fixed_length } else { 0 }} ${g.word_bits})'
	for id in [len_id, cap_id] {
		if id == flat.empty_node { continue }
		value := g.expression(id, mut state)!
		if !value.typ.is_integer() { return g.failure(node, 'an array length must be an integer') }
		value_type := g.actual_type(value)
		wide := g.resize(value.term, value_type, .unsigned64)
		nonnegative := if value_type.is_unsigned() {
			'true'
		} else {
			'(bvsge ${wide} (_ bv0 64))'
		}
		// The allocation multiplies the capacity by the element size in 64
		// bits; at most 2^31 - 1 elements never wraps.
		fits := '(bvule ${wide} (_ bv${max_i32} 64))'
		condition := '(and ${nonnegative} ${fits})'
		g.safety(node, 'array length or capacity is not negative and below 2^31', condition, mut
			state)
		state.path = g.path_and(state.path, condition)
		if id == len_id {
			length = g.resize(wide, .unsigned64, .integer)
		}
	}
	g.uses_arrays = true
	if element.is_float() { g.uses_floats = true }
	// `init` runs once per element, so only when the length is positive. In a
	// dynamic array, `index` and `it` name the element's index.
	if init_id != flat.empty_node && (g.mentions_ident(init_id, 'index')
		|| (!fixed && g.mentions_ident(init_id, 'it')) || g.contains_call(init_id)) {
		return g.failure(node, 'array init expressions with calls, `index` or `it` are unsupported')
	}
	positive := '(bvsgt ${length} (_ bv0 ${g.word_bits}))'
	mut filled := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, positive)
	}
	if element == .opaque {
		// Elements of other types are not modeled; `init` is still checked.
		if init_id != flat.empty_node { g.forget_value(init_id, mut filled)! }
		// The declared type names the methods of `[]string{}` and the like.
		return Value{
			typ:          .array
			type_name:    if fixed { '' } else { g.type_name_in(g.modules[file], text) }
			element_type: element
			term:         g.fresh_array(element)
			length:       length
			fixed_length: fixed_length
		}
	}
	mut fill := g.zero_term(element)
	if init_id != flat.empty_node {
		value := g.expecting_enum(init_id, g.enum_key(node, node.value_text()), mut filled)!
		fill = g.stored_value(g.coerce(node, value, element, false)!).term
	}
	// Facts that `init` established only hold when it ran.
	state.path = g.path_and(state.path, '(or (not ${positive}) ${filled.path})')
	return Value{
		typ:            .array
		element_type:   element
		element_bounds: g.array_range(node)
		term:           g.array_term(element, '((as const ${g.array_sort(element)}) ${fill})')
		length:         length
		fixed_length:   fixed_length
	}
}

// mentions_ident reports whether an expression uses the identifier `name`.
fn (g &Generator) mentions_ident(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .ident && node.value == name { return true }
	return g.a.children_of(node).any(g.mentions_ident(it, name))
}

// contains_call reports whether an expression contains a call.
fn (g &Generator) contains_call(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.call, .string_interp, .struct_init, .array_init, .map_init] { return true }
	// A C macro can expand to code with effects.
	if node.kind == .selector && node.children_count == 1 && g.a.child_node(node, 0).kind == .ident
		&& g.a.child_node(node, 0).value == 'C' {
		return true
	}
	return g.a.children_of(node).any(g.contains_call(it))
}

fn (mut g Generator) fresh_array(element Scalar) string {
	if element.is_float() { g.uses_floats = true }
	symbol := 'a${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${symbol} () ${g.array_sort(element)})'
	return symbol
}

fn (mut g Generator) array_term(element Scalar, term string) string {
	if element.is_float() { g.uses_floats = true }
	symbol := 'a${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(define-fun ${symbol} () ${g.array_sort(element)} ${term})'
	return symbol
}

fn (g &Generator) mutable_array(owner &flat.Node, state State) !Value {
	binding := state.bindings[owner.value] or { return g.failure(owner, 'unknown array local') }
	if owner.kind != .ident || owner.children_count != 0 || !binding.is_mut || binding.value.typ != .array || g.in_value_branch {
		return g.failure(owner, 'expected a mutable array local outside a value branch')
	}
	return binding.value
}

// Indexed writes to a local map go to the map model; all others are array writes.
fn (g &Generator) assigns_map_element(node &flat.Node, state State) bool {
	if node.children_count != 2 { return false }
	lhs := g.a.child_node(node, 0)
	if lhs.kind != .index || lhs.children_count != 2 { return false }
	owner := g.a.child_node(lhs, 0)
	if owner.kind != .ident { return false }
	binding := state.bindings[owner.value] or { return false }
	return binding.value.typ == .dictionary
}

fn (mut g Generator) write_element(node &flat.Node, mut state State) ! {
	if node.children_count != 2 || node.value != '' {
		return g.failure(node, 'unsupported indexed assignment')
	}
	lhs := g.a.child_node(node, 0)
	if lhs.kind != .index || lhs.children_count != 2 || lhs.op != .none || lhs.value != '' {
		return g.failure(lhs, 'expected a single array index')
	}
	owner := g.a.child_node(lhs, 0)
	if unmodeled := g.opaque_operand(g.a.child(lhs, 0), state) {
		// `s.items[i] = v` of an unmodeled array or map. An array write panics
		// out of bounds, so the index is checked against the snapshot length.
		if node.op != .assign {
			return g.failure(node, 'compound assignments into unmodeled memory are unsupported')
		}
		match container_kind(unmodeled.type_name) {
			'map' {
				g.forget_value(g.a.child(lhs, 1), mut state)!
			}
			'array' {
				snapshot := g.snapshot(g.a.child(lhs, 0), state) or {
					return g.failure(node, 'unsupported write to an unmodeled array')
				}
				g.checked_index(lhs, snapshot, mut state)!
			}
			else {
				return g.failure(node, 'unsupported indexed write to an unmodeled value')
			}
		}
		g.unmodeled_write(node, mut state)!
		return
	}
	if owner.kind == .selector && owner.children_count == 1 {
		g.write_field_element(node, lhs, owner, mut state)!
		return
	}
	array := g.mutable_array(owner, state)!
	index := g.checked_index(lhs, array, mut state)!
	rhs := g.expression(g.a.child(node, 1), mut state)!
	if array.element_type == .opaque {
		if node.op != .assign {
			return g.failure(node, 'compound assignment to an unmodeled element')
		}
		g.store_element(owner.value, array, index, '', array.length, mut state)
		return
	}
	value := if node.op == .assign {
		g.stored_value(g.coerce(node, rhs, array.element_type, false)!)
	} else {
		old := g.read_element(lhs, array, index)
		g.assignment_result(node, old, rhs, mut state)!
	}
	g.store_element(owner.value, array, index, value.term, array.length, mut state)
}

fn is_append(node &flat.Node) bool {
	return node.kind == .infix && node.op == .left_shift && node.children_count == 2
}

fn (mut g Generator) append_element(node &flat.Node, mut state State) ! {
	owner := g.a.child_node(node, 0)
	if _ := g.opaque_operand(g.a.child(node, 0), state) {
		// Appending to an unmodeled array, such as a field `s.items`, writes
		// unmodeled memory, which can be an escaped local or the caller's
		// array behind a pointer. The appended value is no longer modeled.
		g.forget_value(g.a.child(node, 1), mut state)!
		// A field of a modeled local struct, as `c.subs << x`, is memory of its
		// own; any other unmodeled array can be reached through pointers.
		owner_node := g.a.node(g.a.child(node, 0))
		in_record := owner_node.kind == .selector && owner_node.children_count == 1
			&& g.record_path(g.a.child(owner_node, 0), state) != none
		if !in_record {
			g.check_local_effect(node)!
			g.unseen_effect(node, true, mut state)!
		}
		return
	}
	array := g.mutable_array(owner, state)!
	if array.fixed_length >= 0 { return g.failure(node, 'cannot append to a fixed array') }
	// Any value can be appended to an array of opaque elements; V's checker
	// has validated its type. An appended array shares its buffer.
	value := if array.element_type == .opaque {
		g.forget_value(g.a.child(node, 1), mut state)!
		Value{
			typ: .opaque
		}
	} else {
		rhs := g.expression(g.a.child(node, 1), mut state)!
		if array.element_bounds != '' && rhs.typ == .array && rhs.element_type == .integer && rhs.fixed_length < 0 {
			g.check_range_elements(node, array.element_bounds, rhs, 'appended', array.element_bounds, mut state)
			length := g.grown_length(node, array.length, rhs.length, false, mut state)
			// Retain the exact length, forgetting contents after a symbolic copy.
			state.bindings[owner.value] = Binding{ is_mut: true, value: Value{ ...array, term: g.fresh_array(array.element_type), length: length } }
			return
		}
		g.stored_value(g.coerce(node, rhs, array.element_type, false)!)
	}
	if array.element_bounds != '' {
		g.safety(node, 'appended value in ${array.element_bounds} range', g.integer_bounds_condition(array.element_bounds, value.term), mut state)
	}
	length := g.grown_length(node, array.length, '(_ bv1 ${g.word_bits})', false, mut state)
	g.store_element(owner.value, array, array.length, value.term, length, mut state)
}

fn (mut g Generator) store_element(name string, array Value, index string, term string, length string, mut state State) {
	if array.element_type == .opaque {
		// Opaque contents are not modeled; only the length changes.
		state.bindings[name] = Binding{ is_mut: true, value: Value{ ...array, length: length } }
		return
	}
	updated := g.array_term(array.element_type, '(store ${array.term} ${index} ${term})')
	state.bindings[name] = Binding{ is_mut: true, value: Value{ ...array, term: updated, length: length } }
}

fn (mut g Generator) grown_length(node &flat.Node, left string, right string, text bool, mut state State) string {
	// Both lengths are nonnegative signed ints. Their sum fits in an unsigned
	// word. The string allocator also needs one byte for its trailing zero.
	length := g.define('(bvadd ${left} ${right})', .integer).term
	limit := g.maximum(.integer) - if text { u64(1) } else { u64(0) }
	g.safety(node, 'sequence length is in range', '(bvule ${length} (_ bv${limit} ${g.word_bits}))', mut state)
	return length
}

fn (mut g Generator) merge_sequence(node &flat.Node, condition string, left Value, right Value) !Value {
	length := if left.length == right.length {
		left.length
	} else {
		g.define('(ite ${condition} ${left.length} ${right.length})', .integer).term
	}
	if left.typ == .text {
		body := '(ite ${condition} ${left.element_at('i')} ${right.element_at('i')})'
		known := if left.fixed_length == right.fixed_length { left.fixed_length } else { -1 }
		return g.text_value(node, body, length, known, left.text_parts + right.text_parts + 1)
	}
	term := g.array_term(left.element_type, '(ite ${condition} ${left.term} ${right.term})')
	return Value{ ...left, term: term, length: length }
}

fn (mut g Generator) loop_sequence(name string, value Value, resized bool, mut state State) Value {
	g.uses_arrays = true
	mut length := value.length
	if resized && (value.typ == .text || value.fixed_length < 0) {
		length = g.fresh_scalar('loop ${name}.len', .integer).term
		state.path = g.path_and(state.path, '(bvsge ${length} (_ bv0 ${g.word_bits}))')
	}
	return Value{
		typ:            value.typ
		element_type:   value.element_type
		element_bounds: value.element_bounds
		term:           g.fresh_array(value.element_type)
		length:         length
		fixed_length:   if value.typ == .text { -1 } else { value.fixed_length }
		// The element type of an array of unmodeled elements stays known.
		type_name:      value.type_name
	}
}

// write_field_element translates `s.items[i] = v` for a fixed array field of a
// mutable local struct, with the same bounds obligation as a local array.
fn (mut g Generator) write_field_element(node &flat.Node, lhs &flat.Node, owner &flat.Node, mut state State) ! {
	if g.in_value_branch {
		return g.failure(owner, 'expected a mutable array outside a value branch')
	}
	name := g.field_owner(node, owner, state)!
	_, current := g.mutable_field(owner, name, state)!
	if current.typ != .array { return g.failure(owner, 'expected an array field') }
	index := g.checked_index(lhs, current, mut state)!
	rhs := g.expression(g.a.child(node, 1), mut state)!
	value := if node.op == .assign {
		g.stored_value(g.coerce(node, rhs, current.element_type, false)!)
	} else {
		old := g.read_element(lhs, current, index)
		g.assignment_result(node, old, rhs, mut state)!
	}
	// The right side may have changed the record; store into its latest value.
	record, _ := g.mutable_field(owner, name, state)!
	array := g.field_value(owner, record)!
	updated := g.array_term(array.element_type, '(store ${array.term} ${index} ${value.term})')
	g.store_field(name, record, owner.value, updated, mut state)
}

// zero_term is the zero value of a scalar element: false, 0 or +0.0.
fn (g &Generator) zero_term(element Scalar) string {
	if element == .boolean { return 'false' }
	if element.is_float() {
		return '((_ to_fp ${element.fp_format()}) (_ bv0 ${g.width(element)}))'
	}
	return '(_ bv0 ${g.width(element)})'
}
