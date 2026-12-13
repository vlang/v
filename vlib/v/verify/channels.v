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
