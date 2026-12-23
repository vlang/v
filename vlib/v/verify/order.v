module verify

import v.flat

// C leaves the order of most operand evaluations open, and C compilers use
// that freedom: in `p.x + bump(mut p)` one of them reads `p.x` before the call
// and another one after it. A value is only modeled when no other operand can
// change what it reads.

// can_change reports whether evaluating an operand can change a local or
// memory: by a call, or by a statement in a branch that gives a value.
fn (g &Generator) can_change(id flat.NodeId) bool {
	if g.contains_call(id) { return true }
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.assign, .index_assign, .selector_assign, .postfix, .asm_stmt]
		|| is_append(node) {
		return true
	}
	// An operator overload is a call. The operand types are not known here, so
	// every operator that some type of the program overloads can be one.
	if node.kind == .in_expr && g.overloads['=='] { return true }
	if node.kind == .infix && g.overloads.len > 0 {
		symbol := match node.op {
			.plus { '+' }
			.minus { '-' }
			.mul { '*' }
			.div { '/' }
			.mod { '%' }
			.eq, .ne { '==' }
			.lt, .gt, .le, .ge { '<' }
			else { '' }
		}
		if symbol != '' && g.overloads[symbol] { return true }
	}
	return g.a.children_of(node).any(g.can_change(it))
}

// OrderMark records the locals and the unseen effects at one point.
struct OrderMark {
	bindings map[string]Binding
	effects  int
	// What was known at this point, as the path condition.
	path string
}

// OrderEffects lists the locals that changed between two marks, and whether
// unseen code ran, which can change memory outside the model.
struct OrderEffects {
	changed map[string]bool
	// Those of them whose length changed too, for strings and arrays.
	resized map[string]bool
	memory  bool
}

// order_mark returns a mark, or an empty one when no operand of an expression
// contains a call that could change something.
fn (g &Generator) order_mark(active bool, state State) OrderMark {
	if !active { return OrderMark{} }
	return OrderMark{
		bindings: state.bindings.clone()
		effects:  g.memory_effects
		path:     state.path
	}
}

// order_effects compares the locals of a mark with their later values.
fn (g &Generator) order_effects(before OrderMark, after OrderMark) OrderEffects {
	mut changed := map[string]bool{}
	mut resized := map[string]bool{}
	for name, binding in before.bindings {
		later := after.bindings[name] or { continue }
		if same_term(binding.value, later.value) { continue }
		changed[name] = true
		if binding.value.typ !in [.array, .text] || binding.value.length != later.value.length {
			resized[name] = true
		}
	}
	return OrderEffects{
		changed: changed
		resized: resized
		memory:  before.effects != after.effects
	}
}

fn (g &Generator) effects_since(before OrderMark, state State) OrderEffects {
	return g.order_effects(before, OrderMark{ bindings: state.bindings, effects: g.memory_effects })
}

// same_term reports whether two values of one local are the same terms.
fn same_term(a Value, b Value) bool {
	return a.typ == b.typ && a.term == b.term && a.length == b.length && a.target == b.target
		&& a.head == b.head && a.capacity == b.capacity && a.joined == b.joined
		&& a.entries.len == b.entries.len && a.fields == b.fields
}

// reads_changed reports whether an expression reads something in `effects`.
fn (g &Generator) reads_changed(id flat.NodeId, effects OrderEffects, state State) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	// Naming an unmodeled value copies it; only looking into it reads memory.
	if node.kind == .ident && node.children_count == 0
		&& !effects.changed[node.value] {
		if binding := state.bindings[node.value] {
			if binding.value.typ == .opaque { return false }
		}
	}
	return g.reads_inside(id, effects, state)
}

fn (g &Generator) reads_inside(id flat.NodeId, effects OrderEffects, state State) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .ident && node.children_count == 0 {
		if effects.changed[node.value] { return true }
		binding := state.bindings[node.value] or { return false }
		if binding.value.typ == .reference {
			return effects.memory || effects.changed[binding.value.target]
		}
		return binding.value.typ == .opaque
	}
	// An unmodeled field, as `b.items` of a local struct, can point into a
	// changed local or into memory that a call wrote.
	if node.kind == .selector {
		if _ := g.opaque_operand(id, state) { return true }
	}
	if node.kind == .selector && node.value == 'len' && node.children_count == 1 {
		owner := g.a.child_node(node, 0)
		if owner.kind == .ident && effects.changed[owner.value] && !effects.resized[owner.value] {
			return false
		}
	}
	return g.a.children_of(node).any(g.reads_inside(it, effects, state))
}

// can_panic reports whether evaluating an expression has obligations of its
// own, which hold only for the values it was checked with.
fn (g &Generator) can_panic(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .struct_init && node.children_count == 0 { return false }
	inner := g.unwrap_value(id)
	if inner != id { return g.can_panic(inner) }
	// A cast to a pointer checks nothing.
	if node.kind == .cast_expr && node.children_count == 1 && g.unmodeled_cast(node) {
		return g.can_panic(g.a.child(node, 0))
	}
	match node.kind {
		.ident, .selector, .paren, .call, .int_literal, .bool_literal, .string_literal,
		.char_literal,
		.float_literal, .enum_val, .empty, .string_interp, .directive {
		}
		.infix {
			if node.op !in [.eq, .ne, .lt, .le, .gt, .ge, .logical_and, .logical_or, .amp, .pipe,
				.xor] {
				return true
			}
		}
		.prefix {
			// `&x.f` takes an address; `&a[i]` still checks the index.
			if node.op !in [.not, .bit_not, .amp] { return true }
		}
		else {
			return true
		}
	}
	return g.a.children_of(node).any(g.can_panic(it))
}

// is_plain_concatenation reports whether a string expression only joins
// operands that have no obligations of their own.
fn (g &Generator) is_plain_concatenation(id flat.NodeId) bool {
	node := g.a.node(id)
	if node.kind == .infix && node.op == .plus && node.children_count == 2 {
		return g.is_plain_concatenation(g.a.child(node, 0))
			&& g.is_plain_concatenation(g.a.child(node, 1))
	}
	return !g.can_panic(id)
}

// settle_operand returns the value of an operand whatever the order in which
// it and the code behind `effects` run.
fn (mut g Generator) settle_operand(id flat.NodeId, value Value, effects OrderEffects, state State) !Value {
	if (effects.changed.len == 0 && !effects.memory) || !g.reads_changed(id, effects, state) {
		return value
	}
	node := g.a.node(id)
	// Nothing about an unmodeled value is known.
	if value.typ in [.opaque, .void] { return value }
	if current := g.reread_sequence(id, value, state) { return current }
	// The length obligation of a concatenation is repeated by the next one.
	if (value.typ == .text && g.is_plain_concatenation(id)) || !g.can_panic(id) {
		if value.typ.is_integer() || value.typ.is_float() || value.typ == .boolean {
			return Value{
				...g.fresh_scalar(g.source_text(node), value.typ)
				enum_name: value.enum_name
				type_name: value.type_name
			}
		}
		if value.typ == .text { return g.fresh_text(g.source_text(node)) }
		if value.typ == .array && value.fixed_length < 0 && value.element_bounds == '' {
			term := g.fresh_array(value.element_type)
			g.escaped_terms[term] = true
			return Value{
				...value
				term:   term
				length: g.fresh_length('${g.source_text(node)}.len')
			}
		}
	}
	return g.failure(node, 'the value depends on the evaluation order of a call that changes it')
}

// reread_sequence returns the current value of a string or an array local whose
// contents, but not its length, changed. An operand copies only the pointer and
// the length, so the contents are read after every operand was evaluated.
fn (g &Generator) reread_sequence(id flat.NodeId, value Value, state State) ?Value {
	node := g.a.node(g.unwrap_value(id))
	if node.kind != .ident || node.children_count != 0 || value.typ !in [.text, .array]
		|| (value.typ == .array && value.fixed_length >= 0) {
		return none
	}
	binding := state.bindings[node.value] or { return none }
	if binding.value.typ != value.typ || binding.value.length != value.length { return none }
	return binding.value
}

// check_order rejects an expression, already evaluated, that reads something
// a later operand changed.
fn (g &Generator) check_order(id flat.NodeId, effects OrderEffects, state State) ! {
	if (effects.changed.len > 0 || effects.memory) && g.reads_changed(id, effects, state) {
		return g.failure(g.a.node(id), 'the value depends on the evaluation order of a call that changes it')
	}
}

// check_operand_order rejects operands of one expression when one of them reads
// what another one changes. `marks` has the state before the first operand and
// after each one; operands without a mark cannot change anything.
fn (g &Generator) check_operand_order(operands []flat.NodeId, marks []OrderMark, state State) ! {
	for changer in 0 .. marks.len - 1 {
		effects := g.order_effects(marks[changer], marks[changer + 1])
		if effects.changed.len == 0 && !effects.memory { continue }
		for index, id in operands {
			if index != changer { g.check_order(id, effects, state)! }
		}
	}
}

// writes_fields_in_order reports whether a struct literal lists its fields in
// the order of their declaration, in which every C compiler evaluates them.
fn (g &Generator) writes_fields_in_order(record string, names []string) bool {
	decl_id := g.struct_nodes[record] or { return false }
	mut next := 0
	for field_id in g.a.children_of(g.a.node(decl_id)) {
		field := g.a.node(field_id)
		if field.kind == .field_decl && next < names.len && field.value == names[next] { next++ }
	}
	return next == names.len
}

// reread_buffers returns a value that was collected before later operands of
// the same expression ran. Its string fields are copied headers, so a call
// that wrote their memory since `start` changed their bytes.
fn (mut g Generator) reread_buffers(value Value, start OrderMark, state State) Value {
	if start.bindings.len == 0 && start.effects == 0 { return value }
	effects := g.effects_since(start, state)
	if effects.memory || (g.shares_locals && effects.changed.len > 0) {
		return g.rewritten_buffers(value)
	}
	return value
}

// restart_operand forgets what the operands so far established, before the next
// one is checked: after `needs(n)`, where `needs` ensures `n != 0`, the operand
// `10 / n` can still run first. `marks[0]` is the state before every operand.
fn restart_operand(marks []OrderMark, mut state State) {
	state.path = marks[0].path
}

// join_operands assumes what every operand established, once all of them ran.
fn (mut g Generator) join_operands(marks []OrderMark, mut state State) {
	mut path := marks[1].path
	for mark in marks[2..] { path = g.path_and(path, mark.path) }
	state.path = path
}
