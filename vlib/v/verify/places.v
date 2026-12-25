module verify

import v.flat

// is_unknown_place reports whether an assignment target lies in memory that no
// local names: a field or an element of a global or of what a call returned.
fn (g &Generator) is_unknown_place(id flat.NodeId, state State) bool {
	mut node := g.a.node(g.unwrap_value(id))
	if node.kind !in [.index, .selector] { return false }
	for {
		// The index of a cast is one of a pointer: `(&u8(p))[i] = v`.
		if node.kind == .call || node.kind == .cast_expr { return true }
		if node.kind !in [.index, .selector, .paren] || node.children_count == 0
			|| (node.kind == .index && (node.children_count != 2 || node.value != '')) {
			break
		}
		node = g.a.node(g.unwrap_value(g.a.child(node, 0)))
	}
	return node.kind == .ident && node.children_count == 0 && node.value !in state.bindings
		&& g.global_kind(node, node.value) != ''
}

// append_place translates `m[key] << v`, `t.nodes[i].items << v` and `global << v`:
// the place is read for its goals, and the append writes unmodeled memory.
fn (mut g Generator) append_place(node &flat.Node, mut state State) ! {
	owner_id := g.a.child(node, 0)
	rhs_id := g.a.child(node, 1)
	owner := g.a.node(owner_id)
	if owner.kind !in [.ident, .index, .selector] {
		return g.failure(owner, 'unknown array local')
	}
	g.check_unmodeled_target(node)!
	g.check_local_effect(node)!
	active := g.can_change(owner_id) || g.can_change(rhs_id)
	mut marks := [g.order_mark(active, state)]
	place := g.expression(owner_id, mut state)!
	if place.typ !in [.opaque, .array] || place.pointer || place.fixed_length >= 0
		|| place.element_bounds != '' {
		return g.failure(owner, 'expected an array to append to')
	}
	element := element_type_name(place.type_name)
	if element != '' && g.mentions_range('', element) {
		return g.failure(node, 'appending to an unmodeled array of a range type is unsupported')
	}
	if element == '' && place.typ == .opaque && g.declares_checked_types() {
		return g.failure(node, 'the appended value can have a range type')
	}
	if active {
		marks << g.order_mark(true, state)
		restart_operand(marks, mut state)
	}
	g.forget_value(rhs_id, mut state)!
	if active {
		marks << g.order_mark(true, state)
		g.join_operands([owner_id, rhs_id], marks, mut state)
		g.check_operand_goals([owner_id, rhs_id], marks, state)!
	}
	g.unseen_effect(node, true, mut state)!
}

// write_place translates `global.items[i] = v` and `f(x).n += v`: the target is read
// for its goals, and the write is one to unmodeled memory.
fn (mut g Generator) write_place(node &flat.Node, mut state State) ! {
	if node.op != .assign || node.kind == .postfix {
		if node.children_count > 1 && g.can_change(g.a.child(node, 0))
			&& g.can_change(g.a.child(node, 1)) {
			g.order_goal(node, state)!
		}
		g.unmodeled_update(node, mut state)!
		return
	}
	target := g.a.child(node, 0)
	rhs := g.a.child(node, 1)
	g.check_unmodeled_target(node)!
	g.check_local_effect(node)!
	active := g.can_change(target) || g.can_change(rhs)
	mut marks := [g.order_mark(active, state)]
	place := g.expression(target, mut state)!
	if g.a.node(g.unwrap_value(target)).kind == .index {
		element := place.type_name
		if (element == '' && place.typ == .opaque && g.declares_checked_types())
			|| (element != '' && g.mentions_range('', element)) {
			return g.failure(node, 'writes to unmodeled range-typed elements are unsupported')
		}
	}
	if active {
		marks << g.order_mark(true, state)
		restart_operand(marks, mut state)
	}
	g.forget_value(rhs, mut state)!
	if active {
		marks << g.order_mark(true, state)
		g.join_operands([target, rhs], marks, mut state)
		g.check_operand_goals([target, rhs], marks, state)!
	}
	g.unseen_effect(node, true, mut state)!
}

// step_unknown translates `x++` of a number whose type is not known here. Nothing
// shows that the result fits.
fn (mut g Generator) step_unknown(node &flat.Node, mut state State) {
	g.open_goal(node, 'the result fits its type', '${g.source_text(node)} fits', mut state)
}

// stepped gives the value of `x++` or `x--` for the old value `old`.
fn (mut g Generator) stepped(node &flat.Node, old Value, mut state State) !Value {
	if old.typ == .opaque {
		if !old.pointer { g.step_unknown(node, mut state) }
		return Value{ ...old, fn_type: '' }
	}
	if !old.typ.is_integer() && !old.typ.is_float() {
		return g.failure(node, 'increment requires an integer')
	}
	one := if old.typ.is_float() {
		g.coerce(node, Value{ typ: .integer, term: '(_ bv1 ${g.word_bits})', is_literal: true, literal_integer: 1, literal_atom: true }, old.typ, true)!
	} else {
		Value{ term: '(_ bv1 ${g.width(old.typ)})', typ: old.typ }
	}
	op := if node.op == .inc { flat.Op.plus } else { flat.Op.minus }
	result := g.binary(node, op, old, one, mut state)!
	return g.stored_value(Value{ ...result, typ: old.typ })
}

// increment_element translates `a[i]++` for a local array or map.
fn (mut g Generator) increment_element(node &flat.Node, target &flat.Node, mut state State) ! {
	owner := g.a.child_node(target, 0)
	index_id := g.a.child(target, 1)
	if !g.is_steady_place(index_id, state) {
		return g.failure(node, 'increment requires a local variable')
	}
	binding := state.bindings[owner.value]
	if !binding.is_mut { return g.failure(owner, 'expected a mutable local') }
	if binding.value.typ == .dictionary {
		key := g.map_key(binding.value.key_type, index_id, mut state)!
		found := g.map_find(binding.value, key)
		result := g.stepped(node, g.define(found.term, found.typ), mut state)!
		updated := g.map_store(node, binding.value, key, result, state.path)!
		state.bindings[owner.value] = Binding{ is_mut: true, value: updated }
		return
	}
	array := g.mutable_array(owner, state)!
	if array.element_bounds != '' {
		return g.failure(node, 'increment of a range-typed element is unsupported')
	}
	index := g.checked_index(target, array, mut state)!
	if array.element_type == .opaque {
		g.step_unknown(node, mut state)
		return
	}
	result := g.stepped(node, g.read_element(target, array, index), mut state)!
	g.store_element(owner.value, array, index, result.term, array.length, mut state)
}

// increment_field_element translates `s.counts[i]++` for a fixed array field of a local
// struct.
fn (mut g Generator) increment_field_element(node &flat.Node, target &flat.Node, mut state State) ! {
	owner := g.a.child_node(target, 0)
	if !g.is_steady_place(g.a.child(target, 1), state) {
		return g.failure(node, 'increment requires a local variable')
	}
	name := g.field_owner(node, owner, state)!
	record, current := g.mutable_field(owner, name, state)!
	if current.typ != .array || current.fixed_length < 0 || current.element_bounds != ''
		|| (!current.element_type.is_integer() && !current.element_type.is_float()) {
		return g.failure(owner, 'expected an array field of numbers')
	}
	index := g.checked_index(target, current, mut state)!
	result := g.stepped(node, g.read_element(target, current, index), mut state)!
	updated := g.array_term(current.element_type, '(store ${current.term} ${index} ${result.term})')
	g.store_field(name, record, owner.value, updated, mut state)
}

// flag_method translates `s.flags.set(f)`, `clear` and `toggle` of a flag enum in a
// local or a field of a struct local, or in unmodeled memory.
fn (mut g Generator) flag_method(node &flat.Node, place_id flat.NodeId, flags Value, method string, mut state State) !Value {
	if g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'flag updates are unsupported here')
	}
	argument := g.a.children_of(node)[1]
	if g.can_change(place_id) { g.order_goal(node, state)! }
	mark := g.order_mark(g.can_change(argument), state)
	flag := g.expecting_enum(argument, flags.enum_name, mut state)!
	if g.can_change(argument) { g.check_order(place_id, g.effects_since(mark, state), state)! }
	if flag.typ != flags.typ { return g.failure(node, 'expected a flag of the same enum') }
	updated := match method {
		'set' { '(bvor ${flags.term} ${flag.term})' }
		'clear' { '(bvand ${flags.term} (bvnot ${flag.term}))' }
		else { '(bvxor ${flags.term} ${flag.term})' }
	}
	result := g.define(updated, flags.typ)
	place := g.a.node(place_id)
	if place.kind == .ident && place.children_count == 0 {
		if binding := state.bindings[place.value] {
			if !binding.is_mut || binding.value.typ != flags.typ {
				return g.failure(place, 'expected a mutable flag enum')
			}
			state.bindings[place.value] = Binding{
				is_mut: true
				value:  Value{ ...binding.value, term: result.term }
			}
			return Value{ typ: .void }
		}
	}
	mut root := g.address_root(place_id) or { '' }
	if state.bindings[root].value.typ == .reference { root = state.bindings[root].value.target }
	binding := state.bindings[root]
	if binding.value.typ == .record {
		key := g.field_key(place_id) or { return g.failure(place, 'expected a flag enum field') }
		owner := g.record_path(g.a.child(place, 0), state) or {
			return g.failure(place, 'expected a flag enum field')
		}
		if !binding.is_mut || g.has_invariant(owner.record_name) || owner.interface_name != ''
			|| key !in binding.value.fields {
			return g.failure(place, 'expected a mutable flag enum field')
		}
		if state.bindings[g.address_root(place_id) or { '' }].value.typ == .reference {
			g.check_local_effect(node)!
		}
		mut fields := binding.value.fields.clone()
		fields[key] = result.term
		state.bindings[root] = Binding{ is_mut: true, value: Value{ ...binding.value, fields: fields } }
		return Value{ typ: .void }
	}
	if g.declares_checked_types() { return g.failure(place, 'expected a mutable flag enum') }
	g.check_local_effect(node)!
	g.unseen_effect(node, true, mut state)!
	return Value{ typ: .void }
}

// position evaluates the index of an element of raw memory. One of a type that is
// not known here is any integer.
fn (mut g Generator) position(id flat.NodeId, mut state State) !Value {
	index := g.expression(id, mut state)!
	if index.typ == .opaque && !index.pointer && !g.in_contract && g.constant_stack.len == 0 {
		return g.fresh_scalar(g.source_text(g.a.node(id)), .integer)
	}
	return index
}
