module verify

import v.flat

// Dynamic array assignment can share storage. Only a fresh literal or clone
// may become mutable, and no local may keep an alias to a mutable array.
fn (g &Generator) check_array_source(id flat.NodeId, mutable bool, state State) ! {
	node := g.a.node(id)
	if node.kind == .paren && node.children_count == 1 {
		g.check_array_source(g.a.child(node, 0), mutable, state)!
		return
	}
	if node.kind in [.array_literal, .array_init] { return }
	if node.kind == .call && node.children_count == 1 {
		callee := g.a.child_node(node, 0)
		if callee.kind == .selector && callee.value == 'clone' { return }
	}
	if mutable || (node.kind == .ident && state.bindings[node.value].is_mut) {
		return g.failure(node, 'mutable array aliases are unsupported, use .clone()')
	}
}

// Explicit stores keep the default Z3 and cvc5 array theories compatible.
const max_zero_elements = 64

fn (mut g Generator) zero_array(node &flat.Node) !Value {
	if node.children_count > 1 || node.typ_text() != '[]${node.value_text()}' {
		return g.failure(node, 'unsupported dynamic array initializer')
	}
	mut element := g.scalar(node, node.value_text()) or { Scalar.opaque }
	if element != .boolean && !element.is_integer() && !element.is_float() {
		element = .opaque
	}
	// `[]T{len: n}` creates `n` zero values, whose defaults can run code.
	file, _ := g.node_source(node)
	if element == .opaque && node.children_count == 1
		&& g.type_runs_code(g.modules[file], node.value_text(), 0) {
		return g.failure(node, 'array elements with computed defaults are unsupported')
	}
	mut count := 0
	if node.children_count == 1 {
		field := g.a.child_node(node, 0)
		if field.kind != .field_init || field.value != 'len' || field.children_count != 1
			|| g.a.child_node(field, 0).kind != .int_literal {
			return g.failure(node, 'array initializer requires a literal length')
		}
		length := g.integer_literal(g.a.child_node(field, 0), false)!
		if length.literal_integer > max_zero_elements {
			return g.failure(node, 'zero-filled array expansion budget exceeded')
		}
		count = int(length.literal_integer)
	}
	g.uses_arrays = true
	mut term := g.fresh_array(element)
	zero := g.zero_term(element)
	for index in 0 .. (if element == .opaque { 0 } else { count }) {
		term = '(store ${term} (_ bv${index} ${g.word_bits}) ${zero})'
	}
	return Value{
		typ:          .array
		element_type: element
		term:         if count > 0 && element != .opaque {
			g.array_term(element, term)
		} else {
			term
		}
		length:       '(_ bv${count} ${g.word_bits})'
	}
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
		// Appending to an unmodeled array, such as a field `s.items`, only
		// writes unmodeled memory. The appended value is no longer modeled.
		g.forget_value(g.a.child(node, 1), mut state)!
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
		g.stored_value(g.coerce(node, rhs, array.element_type, false)!)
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
		typ:          value.typ
		element_type: value.element_type
		term:         g.fresh_array(value.element_type)
		length:       length
		fixed_length: if value.typ == .text { -1 } else { value.fixed_length }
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
