module verify

import v.flat

// A private FIFO needs no schedule assumptions. Its logical indices advance
// monotonically modulo the word size. The live window is bounded by capacity.
fn (mut g Generator) new_channel(node &flat.Node) !Value {
	if node.children_count != 1 || node.op != .none {
		return g.failure(node, 'expected a buffered channel with a literal capacity')
	}
	element := g.scalar(node, node.value_text()[5..])!
	if !element.is_scalar() {
		return g.failure(node, 'channels require integer or Boolean elements')
	}
	field := g.a.child_node(node, 0)
	if field.kind != .field_init || field.value != 'cap' || field.children_count != 1
		|| g.a.child_node(field, 0).kind != .int_literal {
		return g.failure(node, 'expected a literal channel capacity')
	}
	size := g.integer_literal(g.a.child_node(field, 0), false)!
	if size.literal_integer <= 0 { return g.failure(node, 'unbuffered channels are unsupported') }
	// The runtime allocates both the element buffer and two status bytes
	// per slot. Keep both byte counts representable even on 32-bit targets.
	stride := if element == .boolean || g.width(element) <= 16 { 2 } else { g.width(element) / 8 }
	if size.literal_integer > 2147483647 / stride {
		return g.failure(node, 'channel buffer exceeds the supported size')
	}
	g.uses_arrays = true
	symbol := 'q${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${symbol} () ${g.array_sort(element)})'
	zero := '(_ bv0 ${g.word_bits})'
	return Value{ typ: .channel, element_type: element, term: symbol, length: zero, head: zero, capacity: size.term }
}

fn (mut g Generator) queue_term(element Scalar, term string) string {
	symbol := 'q${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(define-fun ${symbol} () ${g.array_sort(element)} ${term})'
	return symbol
}

fn (g &Generator) handle(owner &flat.Node, typ Scalar, state State) !Value {
	g.check_local_effect(owner)!
	binding := state.bindings[owner.value] or { return g.failure(owner, 'unknown local handle') }
	if owner.kind != .ident || owner.children_count != 0 || binding.value.typ != typ {
		return g.failure(owner, 'expected a local ${typ.name()} handle')
	}
	return binding.value
}

fn (mut g Generator) channel_send(node &flat.Node, mut state State) ! {
	if node.children_count != 2 { return g.failure(node, 'unsupported channel send') }
	owner := g.a.child_node(node, 0)
	if !g.names_channel(owner, state) {
		g.unmodeled_send(node, mut state)!
		return
	}
	queue := g.handle(owner, .channel, state)!
	value := g.expression(g.a.child(node, 1), mut state)!
	payload := g.convert_value(node, value, queue.element_type, '')!
	room := '(bvult ${queue.length} ${queue.capacity})'
	g.safety(node, 'channel send has space', room, mut state)
	state.path = g.path_and(state.path, room)
	tail := '(bvadd ${queue.head} ${queue.length})'
	term := g.queue_term(queue.element_type, '(store ${queue.term} ${tail} ${payload.term})')
	length := g.define('(bvadd ${queue.length} (_ bv1 ${g.word_bits}))', .integer)
	state.bindings[owner.value] = Binding{ value: Value{ ...queue, term: term, length: length.term } }
}

fn (g &Generator) names_channel(owner &flat.Node, state State) bool {
	if owner.kind != .ident || owner.children_count != 0 { return false }
	binding := state.bindings[owner.value] or { return false }
	return binding.value.typ != .opaque
}

// unmodeled_send translates `s.jobs <- x`. The program can wait there while other
// threads run, so it acts like a call of unseen code.
fn (mut g Generator) unmodeled_send(node &flat.Node, mut state State) ! {
	if g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() {
		return g.failure(node, 'expected a local channel handle')
	}
	g.check_local_effect(node)!
	children := g.a.children_of(node)
	if children.any(g.can_change(it)) {
		mut marks := [g.order_mark(true, state)]
		for id in children {
			g.forget_value(id, mut state)!
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
		g.join_operands(children, marks, mut state)
		g.check_operand_goals(children, marks, state)!
	} else {
		for id in children { g.forget_value(id, mut state)! }
	}
	g.unseen_effect(node, true, mut state)!
}

// unmodeled_receive translates `<-s.jobs`, which gives any value.
fn (mut g Generator) unmodeled_receive(node &flat.Node, mut state State) !Value {
	if g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'expected a local channel handle')
	}
	g.check_local_effect(node)!
	channel := g.forgotten_value(g.a.child(node, 0), mut state)!
	if channel.typ != .opaque { return g.failure(node, 'expected a local channel handle') }
	g.unseen_effect(node, true, mut state)!
	return Value{ typ: .opaque }
}

fn (mut g Generator) channel_receive(node &flat.Node, mut state State) !Value {
	owner := g.a.child_node(node, 0)
	queue := g.handle(owner, .channel, state)!
	available := '(bvugt ${queue.length} (_ bv0 ${g.word_bits}))'
	g.safety(node, 'channel receive has data', available, mut state)
	state.path = g.path_and(state.path, available)
	head := g.define('(bvadd ${queue.head} (_ bv1 ${g.word_bits}))', .integer)
	length := g.define('(bvsub ${queue.length} (_ bv1 ${g.word_bits}))', .integer)
	state.bindings[owner.value] = Binding{ value: Value{ ...queue, head: head.term, length: length.term } }
	return g.define('(select ${queue.term} ${queue.head})', queue.element_type)
}

fn (mut g Generator) merge_term(condition string, left string, right string, typ Scalar) string {
	if left == right { return left }
	return g.define('(ite ${condition} ${left} ${right})', typ).term
}

fn (mut g Generator) merge_channel(condition string, left Value, right Value) Value {
	term := if left.term == right.term {
		left.term
	} else {
		g.queue_term(left.element_type, '(ite ${condition} ${left.term} ${right.term})')
	}
	return Value{
		...left
		term:   term
		head:   g.merge_term(condition, left.head, right.head, .integer)
		length: g.merge_term(condition, left.length, right.length, .integer)
	}
}

// select_statement translates `select { ... }`. The program can wait there while other
// threads run, and any of the arms can be the one that runs then.
fn (mut g Generator) select_statement(node &flat.Node, mut state State) ! {
	if g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types()
		|| node.children_count == 0 {
		return g.failure(node, 'unsupported select statement')
	}
	g.check_local_effect(node)!
	mut operands := []flat.NodeId{}
	mut arms := []SelectArm{}
	for id in g.a.children_of(node) {
		branch := g.a.node(id)
		parts := g.a.children_of(branch)
		if branch.kind != .select_branch || (branch.value != 'else' && parts.len == 0) {
			return g.failure(branch, 'unsupported select arm')
		}
		if branch.value == 'else' {
			arms << SelectArm{
				body: parts
			}
			continue
		}
		mut name := ''
		mut key := parts[0]
		mut body := parts[1..].clone()
		if branch.value == 'recv' && parts.len > 1 && g.a.node(key).kind == .ident {
			name = g.a.node(key).value
			key = parts[1]
			body = parts[2..].clone()
		} else if branch.value != '' {
			return g.failure(branch, 'unsupported select arm')
		}
		operation := g.a.node(key)
		if operation.op == .arrow && operation.kind in [.prefix, .infix] {
			if g.names_channel(g.a.child_node(operation, 0), state) {
				return g.failure(operation, 'a select over a local channel handle is unsupported')
			}
			operands << g.a.children_of(operation)
		} else {
			// A timeout.
			operands << key
		}
		if name != '' && name != '_' && name in state.bindings {
			return g.failure(branch, 'variable `${name}` is already declared')
		}
		arms << SelectArm{
			name:   name
			is_mut: name != '' && g.a.node(parts[0]).is_mut
			body:   body
		}
	}
	// V evaluates every channel, value and timeout before it waits.
	mut marks := [g.order_mark(true, state)]
	for id in operands {
		g.forget_value(id, mut state)!
		marks << g.order_mark(true, state)
		restart_operand(marks, mut state)
	}
	g.join_operands(operands, marks, mut state)
	g.check_operand_goals(operands, marks, state)!
	g.unseen_effect(node, true, mut state)!
	g.select_arms(node, arms, mut state)!
}

struct SelectArm {
	name   string
	is_mut bool
	body   []flat.NodeId
}

// select_arms checks every arm. Which one runs is not known.
fn (mut g Generator) select_arms(node &flat.Node, arms []SelectArm, mut state State) ! {
	if arms.len == 1 {
		outer_names := state.bindings.keys()
		arm := arms[0]
		if arm.name !in ['', '_'] {
			state.bindings[arm.name] = Binding{
				value:  Value{ typ: .opaque }
				is_mut: arm.is_mut
			}
		}
		g.statements(arm.body, mut state)!
		for name in state.bindings.keys() {
			if name !in outer_names { state.bindings.delete(name) }
		}
		return
	}
	chosen := g.fresh_scalar('the select arm runs', .boolean).term
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, chosen)
	}
	mut no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(chosen))
	}
	g.select_arms(node, arms[..1], mut yes)!
	g.select_arms(node, arms[1..], mut no)!
	g.merge_states(node, chosen, yes, no, mut state)!
}
