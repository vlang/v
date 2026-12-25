module verify

import v.flat

// IteratedKind names what a loop over an unmodeled value binds.
struct IteratedKind {
	// The declared types of the bindings, or '' when they are not known.
	key     string
	element string
	// The key counts the iterations.
	counted bool
	// The value can be an iterator, whose `next` method is unseen code.
	runs_next bool
}

fn (g &Generator) iterated_kind(value Value) ?IteratedKind {
	match value.typ {
		.text {
			return IteratedKind{ element: 'u8', counted: true }
		}
		.array {
			return IteratedKind{
				element: if value.element_type == .opaque {
					element_type_name(value.type_name)
				} else {
					value.element_type.name()
				}
				counted: true
			}
		}
		.dictionary {
			return IteratedKind{
				key:     if value.key_type.is_integer() { value.key_type.name() } else { '' }
				element: if value.element_type.is_integer() {
					value.element_type.name()
				} else {
					''
				}
			}
		}
		.opaque {
			match container_kind(value.type_name) {
				'map' {
					return IteratedKind{
						key:     map_key_type_name(value.type_name)
						element: map_value_type_name(value.type_name)
					}
				}
				'array' {
					count := container_text(value.type_name)[1..].all_before(']')
					return IteratedKind{
						element: element_type_name(value.type_name.replace_once('[${count}]', '[]'))
						counted: true
					}
				}
				else {
					return IteratedKind{ runs_next: true }
				}
			}
		}
		.record, .reference {
			return IteratedKind{ runs_next: true }
		}
		else {
			return none
		}
	}
}

// unmodeled_loop translates a loop over a map, an iterator, or a value whose type is
// not known here, by one arbitrary iteration: its bindings have any value of their
// types. `evaluated` is the value when V stores it before the loop.
fn (mut g Generator) unmodeled_loop(node &flat.Node, key_name string, value_id flat.NodeId, owner_id flat.NodeId, evaluated Value, body []flat.NodeId, mut state State) ! {
	mut index_name := ''
	mut element_name := key_name
	if value_id != flat.empty_node {
		index_name = key_name
		element_name = g.loop_binding(value_id, state)!
		if index_name == element_name && index_name != '_' {
			return g.failure(node, 'iteration bindings must be distinct')
		}
	}
	owner := g.a.node(owner_id)
	mut value := evaluated
	if value.typ == .void {
		value = g.iterated_value(owner_id, mut state)!
	}
	kind := g.iterated_kind(value) or {
		return g.failure(owner, 'array iteration requires an array')
	}
	if value.typ in [.record, .reference] {
		// `next` can keep the address of the iterator.
		g.escape_value(value, state)
		if root := g.address_root(owner_id) { g.escape_local(root, state) }
	}
	// V reads any other value again before every iteration.
	reread := owner.kind !in [.call, .or_expr, .array_literal, .map_init] && g.has_index(owner_id)
	g.arbitrary_loop(node, ArbitraryLoop{
		body:     body
		form:     .unmodeled
		key:      index_name
		element:  element_name
		source:   if reread { owner_id } else { flat.empty_node }
		iterated: kind
	}, 'a loop over this value is unsupported here', mut state)!
}

fn (mut g Generator) iterated_value(id flat.NodeId, mut state State) !Value {
	node := g.a.node(id)
	if node.kind == .prefix && node.op == .mul && node.children_count == 1 {
		// `for x in *p`: the target can be any array, map or iterator.
		pointer := g.expression(g.a.child(node, 0), mut state)!
		if pointer.typ == .opaque {
			return Value{ typ: .opaque, type_name: pointer.type_name.trim_string_left('&') }
		}
	}
	return g.expression(id, mut state)!
}

fn (mut g Generator) bind_iterated(node &flat.Node, loop ArbitraryLoop, index string, mut state State) ! {
	kind := loop.iterated
	if loop.key !in ['', '_'] {
		state.bindings[loop.key] = Binding{
			value: if kind.counted {
				Value{ typ: .integer, term: index }
			} else {
				g.unknown_value(node, kind.key)!
			}
		}
	}
	if loop.element !in ['', '_'] {
		if loop.writes_it {
			// The value is the element itself, which unseen code can change.
			state.bindings[loop.element] = Binding{
				value:  Value{
					typ:       .opaque
					type_name: kind.element.trim_string_left('&')
					pointer:   is_pointer_type(kind.element)
				}
				is_mut: true
			}
			return
		}
		state.bindings[loop.element] = Binding{ value: g.unknown_value(node, kind.element)! }
	}
}

// typed_range translates a range loop with a bound that is no `int`.
fn (mut g Generator) typed_range(node &flat.Node, key string, body []flat.NodeId, low_id flat.NodeId, low Value, high_id flat.NodeId, mut state State) ! {
	if g.is_reread_bound(high_id) {
		g.typed_loop(node, key, body, low_id, low, Value{}, high_id, true, mut state)!
		return
	}
	high := g.expression(high_id, mut state)!
	g.typed_loop(node, key, body, low_id, low, high, high_id, false, mut state)!
}

fn (mut g Generator) typed_loop(node &flat.Node, key string, body []flat.NodeId, low_id flat.NodeId, low Value, high Value, bound flat.NodeId, reread bool, mut state State) ! {
	g.arbitrary_loop(node, ArbitraryLoop{
		body:   body
		form:   .typed_range
		key:    key
		first:  low
		last:   high
		lowest: low_id
		bound:  bound
		source: if reread { bound } else { flat.empty_node }
	}, 'a loop over this range is unsupported here', mut state)!
}

// typed_guard gives the loop variable of a typed range any value from the first
// bound on, and returns the condition for another iteration.
fn (mut g Generator) typed_guard(node &flat.Node, loop ArbitraryLoop, mut state State) !(Value, string) {
	low := loop.first
	high := if loop.source == flat.empty_node {
		loop.last
	} else {
		g.expression(loop.source, mut state)!
	}
	for bound in [low, high] {
		if (bound.typ != .opaque && !bound.typ.is_integer()) || bound.pointer {
			return g.failure(node, 'range bounds must be integers')
		}
	}
	other := g.fresh_scalar('another iteration', .boolean).term
	// The C variable has the type of the first bound, which is `int` for a literal.
	stored := if low.is_literal && !low.rune_literal { Scalar.integer } else { low.typ }
	// V types it like that too, but `i` in `for i in 0 .. n` has the type of `n`.
	typed_by_last := g.is_literal_bound(loop.lowest) && !g.is_literal_bound(loop.bound)
	bound := if typed_by_last { high } else { low }
	if bound.typ == .opaque || stored == .opaque {
		return Value{ typ: .opaque, type_name: bound.type_name }, other
	}
	typ := if typed_by_last { high.typ } else { stored }
	index := g.fresh_scalar(if loop.key in ['', '_'] { 'loop index' } else { loop.key }, typ)
	if high.typ == .opaque { return index, other }
	first := g.extend_to(g.stored_value(low).term, low.typ, range_bits)
	last := g.extend_to(g.stored_value(high).term, high.typ, range_bits)
	current := g.extend_to(index.term, typ, range_bits)
	if high.typ != stored {
		// The variable reaches the last bound without wrapping, and C compares both
		// without changing the sign of one.
		limit := g.maximum(stored)
		mut fits := '(bvsle ${last} (_ bv${limit} ${range_bits}))'
		if stored.is_unsigned() != high.typ.is_unsigned() {
			zero := '(_ bv0 ${range_bits})'
			fits = '(and ${fits} (bvsle ${zero} ${first}) (bvsle ${zero} ${last}))'
		}
		g.safety(g.a.node(loop.bound), 'range bounds fit in the type of the loop variable', fits, mut state)
		state.path = g.path_and(state.path, fits)
	}
	// Every increment follows a comparison with the bound, so the index does not wrap.
	state.path = g.path_and(state.path, '(bvsle ${first} ${current})')
	condition := g.define('(bvslt ${current} ${last})', .boolean).term
	if typ != stored && loop.body.any(g.depends_on_width(it, loop.key)) {
		// C computes `~i` and `i << n` with the bits of the variable.
		return Value{ typ: .opaque, type_name: typ.name() }, condition
	}
	return index, condition
}

// is_literal_bound reports whether a range bound is a literal for V: a number, a
// rune or a constant that is one.
fn (g &Generator) is_literal_bound(id flat.NodeId) bool {
	mut current := id
	for _ in 0 .. 8 {
		if int(current) < 0 || int(current) >= g.a.nodes.len { return false }
		node := g.a.node(current)
		if node.kind in [.int_literal, .float_literal, .char_literal] { return true }
		if node.kind != .ident || node.children_count != 0 { return false }
		current = g.module_constants[g.modules[g.node_source_file(node)]][node.value] or {
			return false
		}
	}
	return false
}

// depends_on_width reports whether an expression has other bits when the variable
// `name` has a wider C type than its V type. A cast, a call or an index ends
// that type.
fn (g &Generator) depends_on_width(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .sizeof_expr {
		return node.value_text() == name || g.a.children_of(node).any(g.mentions(it, name))
	}
	if (node.kind == .prefix && node.op in [.minus, .bit_not])
		|| (node.kind == .infix && node.op == .left_shift) {
		if g.mentions(g.a.child(node, 0), name) { return true }
	}
	return g.a.children_of(node).any(g.depends_on_width(it, name))
}

fn (g &Generator) mentions(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .ident && node.value == name { return true }
	if node.kind in [.cast_expr, .call, .index] { return false }
	return g.a.children_of(node).any(g.mentions(it, name))
}

// Bits that hold every integer with its sign.
const range_bits = 66

// mut_loop translates `for mut x in items { x.n++ }`. The binding names an element, so
// a write through it is one to unmodeled memory. A body that assigns to the
// binding itself is unsupported.
fn (mut g Generator) mut_loop(node &flat.Node, key_name string, value_id flat.NodeId, owner_id flat.NodeId, body []flat.NodeId, mut state State) ! {
	message := 'only immutable range and array loops are supported'
	if g.in_contract || g.in_value_branch || g.declares_checked_types() {
		return g.failure(node, message)
	}
	element := if value_id == flat.empty_node {
		key_name
	} else {
		g.loop_binding(value_id, state)!
	}
	if element !in ['', '_'] && body.any(g.assigns_name(it, element)) {
		// `x = v` writes the element that `x` names.
		g.element_names[element]++
		defer { g.element_names[element]-- }
		g.mut_elements(node, key_name, element, value_id, owner_id, body, message, mut state)!
		return
	}
	g.mut_elements(node, key_name, element, value_id, owner_id, body, message, mut state)!
}

fn (mut g Generator) mut_elements(node &flat.Node, key_name string, element string, value_id flat.NodeId, owner_id flat.NodeId, body []flat.NodeId, message string, mut state State) ! {
	g.check_local_effect(node)!
	value := g.iterated_value(owner_id, mut state)!
	kind := g.iterated_kind(value) or { return g.failure(node, message) }
	if value.typ !in [.opaque, .array] || kind.runs_next && value.typ != .opaque {
		return g.failure(node, message)
	}
	root := g.address_root(owner_id) or { '' }
	header := g.escaped_headers[root]
	g.expose_place(node, owner_id, state)!
	if !header && value.typ == .array {
		// The binding points to an element, not to the header with the length.
		g.escaped_headers.delete(root)
	}
	g.escape_value(value, state)
	g.unseen_effect(node, true, mut state)!
	mut index_name := ''
	if value_id != flat.empty_node {
		index_name = key_name
		if index_name == element && index_name != '_' {
			return g.failure(node, 'iteration bindings must be distinct')
		}
	}
	g.arbitrary_loop(node, ArbitraryLoop{
		body:      body
		form:      .unmodeled
		key:       index_name
		element:   element
		source:    if g.has_index(owner_id) { owner_id } else { flat.empty_node }
		iterated:  kind
		writes_it: true
	}, message, mut state)!
	// The last iteration can have written an element.
	g.unseen_effect(node, true, mut state)!
}

// assigns_name reports whether a statement assigns to the variable `name` itself, or
// passes it on in a way that can replace it.
fn (g &Generator) assigns_name(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	children := g.a.children_of(node)
	if node.kind == .assign {
		for index, child in children {
			if index == 1 && children.len == 2 { break }
			if g.names_ident(child, name) { return true }
		}
	}
	if node.kind == .postfix && children.len == 1 && g.names_ident(children[0], name) {
		return true
	}
	if node.is_mut && node.kind == .ident && node.value == name { return true }
	return children.any(g.assigns_name(it, name))
}

fn (g &Generator) names_ident(id flat.NodeId, name string) bool {
	node := g.a.node(g.unwrap_value(id))
	if node.kind == .prefix && node.children_count == 1 {
		return g.names_ident(g.a.child(node, 0), name)
	}
	return node.kind == .ident && node.value == name
}
