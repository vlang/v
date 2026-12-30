module verify

import v.flat

// address gives a pointer to a new object that holds a value.
fn (value Value) address() Value {
	name := if value.typ == .record { value.record_name } else { value.type_name }
	return Value{
		typ:       .opaque
		pointer:   true
		type_name: if name == '' { '' } else { '&${name}' }
	}
}

// The target is a binding identity, never a snapshot of the current SSA
// term. Rebinding references and storing them in aggregates are forbidden.
fn (mut g Generator) address_of(node &flat.Node, mut state State) !Value {
	operand := g.a.node(g.unwrap_value(g.a.child(node, 0)))
	if operand.kind == .struct_init {
		object := g.struct_literal(operand, mut state)!
		if object.typ == .opaque && !g.in_contract && g.constant_stack.len == 0 {
			return Value{
				typ:       .opaque
				pointer:   true
				type_name: if object.type_name == '' { '' } else { '&${object.type_name}' }
			}
		}
		// A hidden binding gives each allocation its own lifetime, branch
		// merges and deferred accesses under the existing scope rules.
		name := '@heap${g.next_symbol}'
		g.next_symbol++
		state.bindings[name] = Binding{ is_mut: true, value: object }
		return Value{ typ: .reference, target: name }
	}
	if operand.kind == .assoc && !g.in_contract && g.constant_stack.len == 0 {
		return g.forgotten_value(g.a.child(node, 0), mut state)!.address()
	}
	if operand.kind == .as_expr && operand.children_count > 0 && !g.in_contract
		&& g.constant_stack.len == 0 {
		return g.variant_address(node, g.a.child(node, 0), mut state)
	}
	if operand.kind != .ident || operand.children_count != 0 {
		if operand.kind !in [.selector, .index] || g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'address requires a local or a plain struct literal')
		}
		// `&s.items[i]` points into memory that is written through the pointer.
		place := g.a.child(node, 0)
		value := g.forgotten_value(place, mut state)!
		g.expose_place(node, place, state)!
		name := match value.typ {
			.opaque { value.type_name }
			.record { value.record_name }
			.text { 'string' }
			else { '' }
		}
		return Value{
			typ:       .opaque
			pointer:   true
			type_name: if name == '' { '' } else { '&${name}' }
		}
	}
	binding := state.bindings[operand.value] or { return g.failure(node, 'unknown reference target') }
	if binding.value.typ in [.opaque, .text, .array] && !g.in_contract && g.constant_stack.len == 0 {
		// `&child` of a value that is not modeled, or of an array header.
		g.expose_place(node, g.a.child(node, 0), state)!
		pointed := if binding.value.typ == .text { 'string' } else { binding.value.type_name }
		return Value{
			typ:       .opaque
			pointer:   true
			type_name: if pointed == '' || binding.value.pointer { '' } else { '&${pointed}' }
		}
	}
	if binding.value.typ != .record && !binding.value.typ.is_scalar() {
		return g.failure(node, 'expected an integer, Boolean or struct reference target')
	}
	// A reference can outlive the statement that exposes the struct's headers.
	if binding.array_lengths.len > 0 { g.escaped_headers[operand.value] = true }
	return Value{ typ: .reference, target: operand.value }
}

fn (g &Generator) dereference(node &flat.Node, ref Value, state State) !Value {
	binding := state.bindings[ref.target] or { return g.failure(node, 'reference target is out of scope') }
	return binding.value
}

// Restrict stateful operations to statements with a known evaluation order.
// Conditional loop induction only tracks direct scalar and field writes.
fn (g &Generator) check_local_effect(node &flat.Node) ! {
	if g.in_induction || g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'unsupported reference, thread or channel effect in this context')
	}
}

fn (mut g Generator) assignment_value(node &flat.Node, mut state State, mut array_lengths []ArrayFieldLength) !Value {
	id := g.a.child(node, 1)
	expr := g.a.node(id)
	if expr.kind == .array_literal {
		if source := g.scalar_spread_source(node, state) {
			return g.scalar_spread_literal(expr, source, mut state)
		}
	}
	if node.kind == .decl_assign {
		if value := g.forwarded_opaque(id, state) { return value }
		lhs := g.a.child_node(node, 0)
		// Match the checker's implicit slice clone on direct declarations.
		// An unsafe block opts into sharing even if both locals are mutable.
		if expr.kind == .index && lhs.value != '_' {
			if source := g.scalar_slice_source(expr, state) {
				if (node.is_mut || lhs.is_mut || source.is_mut) && g.safe_slice_declaration(id) {
					return g.array_view(expr, source.value, '', true, mut state)
				}
			}
		}
		// Save the destination of an immutable slice or literal. Copies
		// of mutable fixed arrays can reuse an opaque term after writes.
		if !node.is_mut && !lhs.is_mut && !expr.is_mut {
			if expr.kind == .index && expr.value == 'range' {
				return g.string_slice(expr, lhs.value, mut state)
			}
			// Parentheses and a single-expression unsafe block can suppress
			// the implicit clone. Keep the initial cells as a shared view.
			if expr.kind in [.paren, .block] {
				inner := g.a.node(g.unwrap_value(id))
				if source := g.scalar_slice_source(inner, state) {
					return g.array_view(inner, source.value, lhs.value, false, mut state)
				}
			}
			if expr.kind == .array_literal {
				return g.array_literal(expr, false, lhs.value, mut state)
			}
			if expr.kind == .postfix && expr.op == .not && expr.children_count == 1
				&& g.a.child_node(expr, 0).kind == .array_literal {
				return g.array_literal(g.a.child_node(expr, 0), true, lhs.value, mut state)
			}
		}
		if expr.kind == .prefix && expr.op == .amp && expr.children_count == 1 {
			return g.address_of(expr, mut state)
		}
		if expr.kind == .struct_init && expr.value_text().starts_with('chan ') {
			if !g.is_modeled_channel(expr, g.a.child_node(node, 0).value) {
				return g.unmodeled_channel(expr, mut state)
			}
			return g.new_channel(expr)
		}
		if expr.kind == .struct_init && !expr.is_mut {
			return g.struct_literal_with_lengths(expr, '', false, mut state, mut array_lengths)
		}
		if expr.kind == .spawn_expr {
			if !g.is_modeled_worker(expr, state) { return g.spawned_value(expr, mut state) }
			return g.spawn_worker(expr, mut state)
		}
	}
	if node.op == .assign {
		if expr.kind == .prefix && expr.op == .arrow && expr.children_count == 1
			&& g.names_channel(g.a.child_node(expr, 0), state) {
			return g.channel_receive(expr, mut state)
		}
		if expr.kind == .call && expr.children_count == 1 {
			callee := g.a.child_node(expr, 0)
			if callee.kind == .selector && callee.value == 'wait' && callee.children_count == 1
				&& int(g.a.child(expr, 0)) !in g.method_targets {
				return g.wait_worker(callee, mut state)
			}
		}
	}
	value := if node.kind == .decl_assign && expr.kind == .sizeof_expr {
		g.size_or_value(id, mut state)!
	} else if node.kind == .decl_assign && !node.is_mut && !g.a.child_node(node, 0).is_mut
		&& g.is_array_copy_call(expr) {
		g.call_into(expr, g.a.child_node(node, 0).value, mut state)!
	} else if node.kind == .decl_assign {
		g.expression_for_storage(id, .opaque, mut state)!
	} else if node.op == .assign {
		target := state.bindings[g.a.child_node(node, 0).value].value
		if target.typ == .array {
			g.array_assignment_value(id, target, mut state)!
		} else {
			g.expression_for_storage(id, if target.typ.is_float() {
				target.typ
			} else {
				Scalar.void
			}, mut state)!
		}
	} else {
		g.expression(id, mut state)!
	}
	if value.typ in [.channel, .worker] {
		return g.failure(node, 'channel and thread aliases are unsupported')
	}
	if node.kind == .decl_assign && value.typ == .record {
		g.copy_record_array_lengths(id, '', mut state, mut array_lengths)
	}
	return value
}

// Each parameter describes a live read-only object. Checking independent
// symbolic values also covers the case where two parameters alias.
fn bind_reference(parameter Parameter, value Value, mut bindings map[string]Binding) Value {
	name := '@arg.${parameter.name}'
	bindings[name] = Binding{ value: value }
	return Value{ typ: .reference, target: name }
}

// reference_argument binds a reference parameter to a copy of the caller's
// target. It also returns the target, so an expanded call can write back.
fn (mut g Generator) reference_argument(parameter Parameter, id flat.NodeId, mut state State, mut bindings map[string]Binding) !(Value, string) {
	node := g.a.node(id)
	ref := if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
		g.address_of(node, mut state)!
	} else {
		g.expression(id, mut state)!
	}
	if ref.typ == .opaque && ref.present == '' && !g.in_contract && parameter.record_name != ''
		&& parameter.element_type == .record && parameter.record_name !in g.interfaces
		&& !g.record_holds_invariant(parameter.record_name, 0) {
		// V accepted the argument, so it points to some struct of this type.
		name := '@heap${g.next_symbol}'
		g.next_symbol++
		value := g.symbolic_record(parameter.record_name, g.source_text(node))
		state.bindings[name] = Binding{ value: value }
		return bind_reference(parameter, value, mut bindings), name
	}
	if ref.typ == .record && node.kind == .ident && node.value !in state.bindings && !g.in_contract
		&& ref.interface_name == '' && parameter.element_type == .record
		&& ref.record_name == parameter.record_name
		&& !g.record_holds_invariant(parameter.record_name, 0) {
		// V passes the address of a constant struct.
		name := '@heap${g.next_symbol}'
		g.next_symbol++
		state.bindings[name] = Binding{ value: ref }
		return bind_reference(parameter, ref, mut bindings), name
	}
	if ref.typ != .reference { return g.failure(node, 'expected an explicit reference') }
	value := g.dereference(node, ref, state)!
	if value.typ != parameter.element_type || value.record_name != parameter.record_name {
		return g.failure(node, 'incompatible reference argument')
	}
	return bind_reference(parameter, value, mut bindings), ref.target
}

// is_reassigned reports whether some statement assigns another value to a local.
fn (g &Generator) is_reassigned(node &flat.Node, name string) bool {
	children := g.a.children_of(node)
	if node.kind == .postfix && children.len == 1 && g.a.node(children[0]).kind == .ident
		&& g.a.node(children[0]).value == name {
		return true
	}
	if node.kind == .assign {
		// Several targets are listed in pairs with the values, or after a call.
		for index, id in children {
			if index % 2 == 1 && node.value == '' { continue }
			if int(id) >= 0 && g.a.node(id).kind == .ident && g.a.node(id).value == name {
				return true
			}
		}
	}
	return children.any(int(it) >= 0 && g.is_reassigned(g.a.node(it), name))
}

// pointer_value turns a reference to a local struct or parameter into a pointer to
// unmodeled memory, for a variable that can point to other objects later. Unseen code
// can write the object from here on, as every write through the pointer does.
fn (mut g Generator) pointer_value(value Value, state State) ?Value {
	target := state.bindings[value.target] or { return none }
	if target.value.typ.is_integer() || target.value.typ.is_float() {
		g.escape_value(value, state)
		return Value{
			typ:       .opaque
			pointer:   true
			type_name: target.value.typ.name()
			pointee:   target.value.typ.name()
		}
	}
	if target.value.typ != .record || target.value.interface_name != ''
		|| g.has_invariant(target.value.record_name) {
		return none
	}
	g.escape_value(value, state)
	return Value{
		typ:       .opaque
		pointer:   true
		type_name: '&${target.value.record_name}'
	}
}

// moves_target reports whether evaluating a pointer can change something. Pointer
// arithmetic, as `p + i`, has no overload.
fn (g &Generator) moves_target(id flat.NodeId) bool {
	node := g.a.node(g.unwrap_value(id))
	if node.kind == .infix && node.op in [.plus, .minus] {
		return g.a.children_of(node).any(g.moves_target(it))
	}
	return g.can_change(g.unwrap_value(id))
}

// variant_address translates `&(x as T)`, which points to the variant that the sum type
// value `x` holds: a write through it changes `x`.
fn (mut g Generator) variant_address(node &flat.Node, id flat.NodeId, mut state State) !Value {
	assertion := g.unwrap_value(id)
	value := g.forgotten_value(assertion, mut state)!
	subject := g.a.child(g.a.node(assertion), 0)
	if g.address_root(subject) != none { g.expose_place(node, subject, state)! }
	name := match value.typ {
		.opaque { value.type_name }
		.record { value.record_name }
		.text { 'string' }
		else { '' }
	}
	return Value{
		typ:       .opaque
		pointer:   true
		type_name: if name == '' || value.pointer { '' } else { '&${name}' }
	}
}
