module verify

import v.flat

// Bound translation work as well as the size of emitted verification queries.
// Symbolic loops must additionally prove that no running path exceeds this budget.
const max_range_steps = 64

fn (g &Generator) loop_binding(id flat.NodeId, state State) !string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return error('missing loop binding')
	}
	key := g.a.node(id)
	if key.kind != .ident || key.is_mut || key.children_count != 0
		|| key.value == '' || key.value in state.bindings {
		return g.failure(key, 'loop requires a fresh immutable iteration variable')
	}
	return key.value
}

// body_writes_whole reports whether a loop body may change the length of the
// mutable array `name`. Element writes keep the length; appends, assignments
// and field writes to the array may not.
fn (g &Generator) body_writes_whole(body []flat.NodeId, name string) bool {
	mut writes := map[string]bool{}
	for id in body { g.loop_writes(id, mut writes) }
	for key, _ in writes {
		if key == name || key.starts_with('${name}.') { return true }
	}
	return false
}

// The C lowering may re-evaluate the upper bound on every iteration. Only
// accept bounds whose values cannot change in the body.
fn (g &Generator) stable_range_bound(id flat.NodeId, body []flat.NodeId, state State) !Value {
	node := g.a.node(id)
	if node.kind == .int_literal {
		value := g.integer_literal(node, false)!
		if value.literal_integer < 0 || value.literal_integer > 2147483647 {
			return g.failure(node, 'unsupported literal range bound')
		}
		return value
	}
	if node.kind == .ident && node.children_count == 0 {
		if binding := state.bindings[node.value] {
			if !binding.is_mut && binding.value.typ == .integer {
				return binding.value
			}
		}
	}
	if node.kind == .selector && node.value == 'len' && node.children_count == 1 {
		owner := g.a.child_node(node, 0)
		if owner.kind == .ident && owner.children_count == 0 {
			if binding := state.bindings[owner.value] {
				if binding.value.typ == .array
					&& (!binding.is_mut || !g.body_writes_whole(body, owner.value)) {
					return Value{ typ: .integer, term: binding.value.length }
				}
			}
		}
	}
	return g.failure(node, 'symbolic range bounds require immutable int locals or immutable array lengths')
}

fn (mut g Generator) range_loop(id flat.NodeId, mut state State) ! {
	node := g.a.node(id)
	// Project parsing uses formatter mode, which preserves inclusive syntax
	// instead of reporting the normal parser error.
	if g.a.formatter_sources[int(id)] == '...' {
		return g.failure(node, 'only exclusive range loops are supported')
	}
	if node.op !in [.none, .amp] || node.is_mut || node.value !in ['3', '4']
		|| (node.op == .amp && node.value == '4') {
		return g.failure(node, 'only immutable range and array loops are supported')
	}
	header := node.value.int()
	children := g.a.children_of(node)
	if children.len < header || int(children[2]) < 0 || int(children[2]) >= g.a.nodes.len {
		return g.failure(node, 'unsupported loop header')
	}
	key := g.loop_binding(children[0], state)!
	// Nothing points to the new variables, although others can have had their names.
	g.escaped.delete(key)
	if children[1] != flat.empty_node { g.escaped.delete(g.a.node(children[1]).value) }
	mut low_id := children[2]
	mut high_id := flat.empty_node
	if header == 4 {
		high_id = children[3]
	} else {
		range_node := g.a.node(low_id)
		if range_node.kind != .range {
			if node.op == .amp {
				g.mut_loop(node, key, children[1], low_id, children[header..], mut state)!
				return
			}
			// Parentheses preserve whether V rereads a binding or captures a value.
			for {
				outer := g.a.node(low_id)
				if outer.kind != .paren || outer.value != '' || outer.children_count != 1 { break }
				low_id = g.a.child(outer, 0)
			}
			g.array_loop(node, key, children[1], low_id, children[header..], mut state)!
			return
		}
		if range_node.children_count != 2 {
			return g.failure(node, 'unsupported range loop header')
		}
		low_id = g.a.child(range_node, 0)
		high_id = g.a.child(range_node, 1)
	}
	if children[1] != flat.empty_node || int(low_id) < 0 || int(high_id) < 0
		|| int(low_id) >= g.a.nodes.len || int(high_id) >= g.a.nodes.len {
		return g.failure(node, 'missing range bounds or unexpected value binding')
	}
	body := children[header..]
	low := g.stable_range_bound(low_id, body, state) or {
		// V evaluates the low bound once.
		g.expression(low_id, mut state)!
	}
	if low.typ != .integer {
		g.typed_range(node, key, body, low_id, low, high_id, mut state)!
		return
	}
	high := g.stable_range_bound(high_id, body, state) or {
		// V's transformer reads an identifier, a field chain such as `a.len`,
		// or a cast or index of those again before every iteration; it stores
		// any other bound, such as `n - 1` or a call, in a temporary first.
		high_node := g.a.node(high_id)
		if high_node.kind == .prefix && high_node.op == .mul {
			return g.failure(node, 'a dereferenced range bound is unsupported')
		}
		if g.is_reread_bound(high_id) {
			// The kind of the bound, without the goals of reading it.
			goals := g.obligations.len
			mut probe := State{ bindings: state.bindings.clone(), path: state.path }
			kind := g.expression(high_id, mut probe)!.typ
			g.obligations = g.obligations[..goals].clone()
			if kind != .integer {
				g.typed_range(node, key, body, low_id, low, high_id, mut state)!
				return
			}
			g.dynamic_iterations(node, key, body, low, high_id, mut state)!
			return
		}
		value := g.expression(high_id, mut state)!
		if value.typ != .integer {
			g.typed_loop(node, key, body, low_id, low, value, high_id, false, mut state)!
			return
		}
		g.symbolic_iterations(node, key, '', Value{}, body, low, value, mut state)!
		return
	}
	// V re-reads an `a.len` bound on every iteration, so a call in the body
	// must not change that array's length.
	high_node := g.a.node(high_id)
	saved_bound := g.loop_bound_owner
	g.loop_bound_owner = if high_node.kind == .selector && high_node.value == 'len' {
		g.a.child_node(high_node, 0).value
	} else if high_node.kind == .ident {
		// `unsafe` code can write a variable that is not `mut`.
		high_node.value
	} else {
		''
	}
	defer { g.loop_bound_owner = saved_bound }
	if g.a.node(low_id).kind == .int_literal && g.a.node(high_id).kind == .int_literal {
		if high.literal_integer < low.literal_integer {
			return g.failure(node, 'unsupported literal range bounds')
		}
		g.literal_iterations(node, key, '', Value{}, body, low.literal_integer,
			high.literal_integer, mut state)!
	} else {
		start := g.checkpoint(state)
		g.symbolic_iterations(node, key, '', Value{}, body, low, high, mut state) or {
			if !changes_length(err) { return err }
			g.restore(start, mut state)
			g.loop_bound_owner = ''
			g.dynamic_iterations(node, key, body, low, high_id, mut state)!
		}
	}
}

struct StringJoinLoop {
	source flat.NodeId = flat.empty_node
	term   string
	left   Value
	right  Value
}

struct SliceLoop {
	term    string
	start   string
	source  Value
	records RecordArray
}

fn (mut g Generator) selected_iterable(id flat.NodeId, mut state State) !Value {
	node := g.a.node(id)
	if node.kind != .match_stmt || node.children_count < 2 {
		return g.expression(id, mut state)
	}
	saved := g.loop_match_arms
	g.loop_match_arms = g.a.children_of(node)[1..]
	defer { g.loop_match_arms = saved }
	return g.expression(id, mut state)
}

fn (mut g Generator) array_loop(node &flat.Node, key string, value_id flat.NodeId, owner_id flat.NodeId, body []flat.NodeId, mut state State) ! {
	owner := g.a.node(owner_id)
	// An unmodeled array such as `s.items` iterates over its snapshot while the
	// body cannot write memory, so the snapshot holds in every iteration.
	if owner.kind == .selector && !body.any(g.may_write(it)) {
		if snapshot := g.snapshot(owner_id, state) {
			writes := g.memory_writes
			start := g.checkpoint(state)
			g.iterate_array(node, key, value_id, snapshot, body, mut state)!
			if g.memory_writes == writes { return }
			// Code that runs implicitly, such as an overload, also writes.
			g.restore(start, mut state)
		}
	}
	// `for k, v in m` over an unmodeled map binds unknown keys and values.
	if unmodeled := g.opaque_operand(owner_id, state) {
		if container_kind(unmodeled.type_name) == 'map' {
			g.map_iterations(node, key, value_id, owner_id, unmodeled, body, mut state)!
			return
		}
	}
	// V reads a field such as `s.items` again on every iteration, so a body
	// that can write sees a new snapshot of its length and elements each time.
	if owner.kind == .selector {
		if _ := g.snapshot(owner_id, state) {
			g.snapshot_iterations(node, key, value_id, owner_id, body, mut state)!
			return
		}
	}
	// V evaluates a value branch once. Fixed arrays are copied, while
	// dynamic arrays and strings can share storage with the loop body.
	if owner.kind in [.if_expr, .match_stmt] {
		value := g.selected_iterable(owner_id, mut state)!
		if value.typ !in [.text, .array] {
			g.unmodeled_loop(node, key, value_id, owner_id, value, body, mut state)!
			return
		}
		if value.typ == .array && value.fixed_length >= 0 {
			g.iterate_array(node, key, value_id, value, body, mut state)!
			return
		}
		if g.try_readonly_iteration(node, key, value_id, value, body, mut state)! { return }
		// Each index is visited once. Unknown elements cover any writes
		// through aliases without losing the selected length.
		g.uses_arrays = true
		g.iterate_array(node, key, value_id, Value{
			...value
			term:       g.fresh_array(value.element_type)
			text_parts: 0
		}, body, mut state)!
		return
	}
	// V evaluates a string concatenation once and iterates its own bytes.
	// Other uses of + can be overloads with unmodeled results.
	if owner.kind == .infix && owner.op == .plus {
		saved := g.loop_join
		g.loop_join = StringJoinLoop{ source: owner_id }
		defer { g.loop_join = saved }
		value := g.expression(owner_id, mut state)!
		if value.typ == .text {
			g.iterate_array(node, key, value_id, value, body, mut state)!
		} else {
			g.unmodeled_loop(node, key, value_id, owner_id, value, body, mut state)!
		}
		return
	}
	// A literal has its own contents. A call result can share a buffer,
	// so only keep its elements if the body cannot write memory.
	fixed := owner.kind == .postfix && owner.op == .not && owner.children_count == 1
		&& g.a.child_node(owner, 0).kind == .array_literal
	if fixed || owner.kind in [.array_literal, .string_literal]
		|| (owner.kind == .call && !body.any(g.may_write(it))) {
		array := if fixed {
			g.array_literal(g.a.child_node(owner, 0), true, loop_literal_owner, mut state)!
		} else if owner.kind == .array_literal {
			g.array_literal(owner, false, loop_literal_owner, mut state)!
		} else if g.is_array_copy_call(owner) {
			g.call_into(owner, loop_literal_owner, mut state)!
		} else {
			g.expression(owner_id, mut state)!
		}
		if array.typ !in [.array, .text] {
			g.unmodeled_loop(node, key, value_id, owner_id, array, body, mut state)!
			return
		}
		writes := g.memory_writes
		g.iterate_array(node, key, value_id, array, body, mut state)!
		if owner.kind == .call && g.memory_writes != writes {
			return g.failure(node, 'the body of a loop over a call result can write memory')
		}
		return
	}
	// V stores a call result in a temporary once, so its length is fixed. A
	// body that writes can change a shared buffer, but each element is read
	// once, at its own iteration, so unknown contents cover every order.
	if owner.kind == .call {
		array := if g.is_array_copy_call(owner) {
			g.call_into(owner, loop_literal_owner, mut state)!
		} else {
			g.expression(owner_id, mut state)!
		}
		if array.typ !in [.array, .text] {
			g.unmodeled_loop(node, key, value_id, owner_id, array, body, mut state)!
			return
		}
		g.uses_arrays = true
		g.iterate_array(node, key, value_id, Value{
			...array
			term: if array.element_type == .opaque {
				array.term
			} else {
				g.fresh_array(array.element_type)
			}
		}, body, mut state)!
		return
	}
	// V captures a slice once, before entering the loop.
	if owner.kind == .index && owner.value == 'range' && owner.children_count in [2, 3]
		&& owner.op == .none {
		// V slices the array after evaluating the bounds, so a bound that can
		// write memory, such as `a[f(mut a)..]`, could change its length.
		for bound in g.a.children_of(owner)[1..] {
			if g.may_write(bound) {
				return g.failure(owner, 'a slice bound of a loop must not write memory')
			}
		}
		start := g.checkpoint(state)
		source := g.expression(g.a.child(owner, 0), mut state)!
		if source.typ !in [.array, .text] {
			// A slice of an array that is not modeled.
			g.restore(start, mut state)
			sliced := g.expression(owner_id, mut state)!
			g.unmodeled_loop(node, key, value_id, owner_id, sliced, body, mut state)!
			return
		}
		writes := g.memory_writes
		offset, length, known, _ := g.slice_range(owner, source, mut state)!
		if g.memory_writes != writes {
			return g.failure(owner, 'a slice bound of a loop must not write memory')
		}
		g.uses_arrays = true
		slice := if source.typ == .text {
			g.string_slice_value(owner, source, offset, length, known)!
		} else {
			// A distinct term identifies this slice even in nested loops over
			// the same source. The element read uses the captured offset.
			Value{
				...source
				term:         g.fresh_array(source.element_type)
				length:       length
				fixed_length: known
			}
		}
		saved := g.loop_slice
		g.loop_slice = SliceLoop{
			term:    slice.term
			start:   offset
			source:  source
			records: g.local_records(g.a.child_node(owner, 0), state) or { RecordArray{} }
		}
		defer { g.loop_slice = saved }
		// Only a dynamic array shares its buffer. If the loop can write
		// it, keep the index bounds but read from the fresh slice term.
		if source.typ == .array && source.fixed_length < 0 {
			if g.try_readonly_iteration(node, key, value_id, slice, body, mut state)! { return }
			g.loop_slice = SliceLoop{ ...g.loop_slice, source: Value{ length: source.length } }
		}
		g.iterate_array(node, key, value_id, slice, body, mut state)!
		return
	}
	evaluated := g.loop_array_value(owner_id, body, mut state)!
	if evaluated.typ == .array {
		g.iterate_array(node, key, value_id, evaluated, body, mut state)!
		return
	}
	if evaluated.typ != .void {
		g.unmodeled_loop(node, key, value_id, owner_id, evaluated, body, mut state)!
		return
	}
	binding := state.bindings[owner.value] or { Binding{} }
	if owner.kind != .ident || owner.children_count != 0 || binding.value.typ !in [
		.array,
		.text,
	] {
		g.unmodeled_loop(node, key, value_id, owner_id, Value{ typ: .void }, body, mut state)!
		return
	}
	array := binding.value
	// Read each element from the current binding. A write to an array or
	// reassignment of a string can change the contents without resizing it.
	saved_owner := g.loop_array_owner
	// An empty string only validates the unreachable body. Its assignments
	// cannot resize the loop or consume the remaining expansion budget.
	g.loop_array_owner = if array.typ == .text && array.fixed_length == 0 {
		''
	} else {
		owner.value
	}
	defer { g.loop_array_owner = saved_owner }
	start := g.checkpoint(state)
	g.iterate_array(node, key, value_id, array, body, mut state) or {
		if !changes_length(err) { return err }
		// V reads the length and the elements again before every iteration.
		g.restore(start, mut state)
		g.loop_array_owner = ''
		if array.typ == .text {
			g.snapshot_iterations(node, key, value_id, owner_id, body, mut state)!
			return
		}
		g.unmodeled_loop(node, key, value_id, owner_id, array, body, mut state)!
	}
}

fn changes_length(err IError) bool {
	return err.msg().contains('can change its length in the loop')
}

// Checkpoint is what a translation that is given up has to undo.
struct Checkpoint {
	inputs      int
	definitions int
	obligations int
	deferred    int
	steps       int
	calls       int
	passes      int
	frames      []LoopFrame
	jumps       []GotoFrame
	inline_exit InlineExit
	constants   map[string]Value
	bindings    map[string]Binding
	path        string
}

fn (g &Generator) checkpoint(state State) Checkpoint {
	return Checkpoint{
		inputs:      g.inputs.len
		definitions: g.definitions.len
		obligations: g.obligations.len
		deferred:    g.deferred.len
		steps:       g.range_steps_left
		calls:       g.inline_steps_left
		passes:      g.loop_passes_left
		frames:      g.loop_frames.clone()
		jumps:       g.goto_frames.clone()
		inline_exit: g.inline_exit
		constants:   g.constant_values.clone()
		bindings:    state.bindings.clone()
		path:        state.path
	}
}

fn (mut g Generator) restore(start Checkpoint, mut state State) {
	g.inputs = g.inputs[..start.inputs].clone()
	g.definitions = g.definitions[..start.definitions].clone()
	g.obligations = g.obligations[..start.obligations].clone()
	g.deferred = g.deferred[..start.deferred].clone()
	g.range_steps_left = start.steps
	g.inline_steps_left = start.calls
	g.loop_frames = start.frames.clone()
	g.goto_frames = start.jumps.clone()
	g.inline_exit = start.inline_exit
	g.constant_values = start.constants.clone()
	state.bindings = start.bindings.clone()
	state.path = start.path
	// No read of the abandoned translation may be reused.
	g.memory_epoch++
}

// loop_array_value evaluates an array that V reads once before the loop, such as
// `os.ls(path)!`, a constant, or a local of an unmodeled array type. The body can
// change the elements, so their values are unknown where it writes. It gives
// a `void` value for a loop over anything else, or the evaluated value.
fn (mut g Generator) loop_array_value(owner_id flat.NodeId, body []flat.NodeId, mut state State) !Value {
	other := Value{ typ: .void }
	owner := g.a.node(owner_id)
	writes := body.any(g.may_write(it))
	if owner.kind == .ident && owner.children_count == 0 {
		if binding := state.bindings[owner.value] {
			if binding.value.typ != .opaque || (binding.is_mut && writes)
				|| g.smart_cast_roots[owner.value] {
				return other
			}
		} else if g.global_kind(owner, owner.value) != '' {
			return other
		}
	} else if owner.kind !in [.or_expr, .selector] || (owner.kind == .selector && writes) {
		return other
	}
	value := g.expression(owner_id, mut state)!
	if value.typ == .array {
		return if writes && value.element_type != .opaque {
			Value{ ...value, term: g.fresh_array(value.element_type) }
		} else {
			value
		}
	}
	if value.typ != .opaque || value.pointer || container_kind(value.type_name) != 'array' {
		return value
	}
	count := container_text(value.type_name)[1..].all_before(']')
	if count != '' && (count.len > 9 || !count.bytes().all(it.is_digit())) { return value }
	type_name := value.type_name.replace_once('[${count}]', '[]')
	element_name := element_type_name(type_name)
	element := if element_name in snapshot_element_names {
		g.scalar(owner, element_name)!
	} else {
		Scalar.opaque
	}
	g.uses_arrays = true
	return Value{
		typ:          .array
		element_type: element
		type_name:    type_name
		term:         g.fresh_array(element)
		length:       if count != '' {
			'(_ bv${count} ${g.word_bits})'
		} else {
			half := g.fresh_scalar('${g.source_text(owner)}.len', .integer)
			g.define('(bvlshr ${half.term} (_ bv1 ${g.word_bits}))', .integer).term
		}
		fixed_length: -1
	}
}

// try_readonly_iteration uses the original elements only when the loop
// cannot write to shared memory, including through implicit calls.
fn (mut g Generator) try_readonly_iteration(node &flat.Node, key string, value_id flat.NodeId, value Value, body []flat.NodeId, mut state State) !bool {
	if body.any(g.may_write(it)) { return false }
	writes := g.memory_writes
	start := g.checkpoint(state)
	g.iterate_array(node, key, value_id, value, body, mut state)!
	if g.memory_writes == writes { return true }
	g.restore(start, mut state)
	return false
}

// A literal temporary has no local name. Its fresh term distinguishes it
// from literals of other loops, including nested ones.
const loop_literal_owner = '@loop'

fn (g &Generator) iteration_records(array Value, state State) ?RecordArray {
	if array.typ != .array || array.element_type != .opaque || g.record_arrays.len == 0 {
		return none
	}
	if g.loop_array_owner != '' {
		// A previous iteration could have exposed the buffer to a write.
		return g.bound_records(g.loop_array_owner, state)
	}
	return g.record_arrays['${loop_literal_owner} ${array.term}'] or { none }
}

// iterate_array expands a loop over the elements of `array`.
fn (mut g Generator) iterate_array(node &flat.Node, key string, value_id flat.NodeId, array Value, body []flat.NodeId, mut state State) ! {
	mut index_name := ''
	mut element_name := key
	if value_id != flat.empty_node {
		index_name = key
		element_name = g.loop_binding(value_id, state)!
		if index_name == element_name && index_name != '_' {
			return g.failure(node, 'array iteration bindings must be distinct')
		}
	}
	mut count := array.fixed_length
	if count < 0 {
		if records := g.iteration_records(array, state) {
			if records.start == '' { count = records.items.len }
		}
	}
	if count >= 0 {
		g.literal_iterations(node, index_name, element_name, array, body, 0, i64(count), mut state)!
	} else {
		g.symbolic_iterations(node, index_name, element_name, array, body,
			Value{ typ: .integer, term: '(_ bv0 ${g.word_bits})' },
			Value{ typ: .integer, term: array.length }, mut state)!
	}
}

fn (mut g Generator) literal_iterations(node &flat.Node, key string, element string, array Value, body []flat.NodeId, low i64, high i64, mut state State) ! {
	count := high - low
	cost := if count == 0 { 1 } else { count }
	if cost > i64(g.range_steps_left)
		|| (count > 1 && body.any(g.contains_expanded_loop(it, false, false))) {
		g.arbitrary_loop(node, ArbitraryLoop{
			form:    .range
			body:    body
			key:     key
			element: element
			array:   array
			low:     '(_ bv${low} ${g.word_bits})'
			high:    '(_ bv${high} ${g.word_bits})'
		}, 'literal range loop expansion budget exceeded', mut state)!
		return
	}
	g.range_steps_left -= int(cost)
	if count == 0 {
		// Validate even unreachable bodies, without exporting their effects.
		mut unreachable := State{
			bindings: state.bindings.clone()
			path:     'false'
		}
		g.range_iteration(node, key, element, array, body, '(_ bv${low} ${g.word_bits})',
			mut unreachable)!
		return
	}
	mut breaks := []State{}
	for index in low .. high {
		breaks << g.range_iteration(node, key, element, array, body,
			'(_ bv${index} ${g.word_bits})', mut state)!
	}
	for exited in breaks {
		g.join_range_exit(node, exited, mut state)!
	}
}

fn (mut g Generator) symbolic_iterations(node &flat.Node, key string, element string, array Value, body []flat.NodeId, low Value, high Value, mut state State) ! {
	// A choice of short sequences need only expand up to the longest arm.
	// The final guard still proves that the expansion covers every iteration.
	// A checked slice cannot visit more elements than its source.
	bound := if array.term == g.loop_slice.term && g.loop_slice.records.items.len > 0 {
		g.loop_slice.records.items.len
	} else if records := g.iteration_records(array, state) {
		records.items.len
	} else {
		g.sequence_bound(array)
	}
	steps := if bound > 0 && bound < g.range_steps_left {
		bound
	} else {
		g.range_steps_left
	}
	loop := ArbitraryLoop{
		body:    body
		form:    .range
		key:     key
		element: element
		array:   array
		low:     low.term
		high:    high.term
	}
	if steps == 0 || g.prefers_arbitrary(body, true) {
		g.arbitrary_loop(node, loop, 'symbolic range loop expansion budget exceeded', mut state)!
		return
	}
	start := g.checkpoint(state)
	// Reserve these iterations before translating the body.
	g.range_steps_left -= steps
	mut index := low.term
	mut active := 'true'
	mut breaks := []State{}
	for _ in 0 .. steps {
		guard := g.define('(bvslt ${index} ${high.term})', .boolean).term
		active = g.path_and(active, guard)
		mut iteration := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, active)
		}
		skipped := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, negate(active))
		}
		breaks << g.range_iteration(node, key, element, array, body, index, mut iteration)!
		g.merge_states(node, active, iteration, skipped, mut state)!
		// On an active path, index < high guarantees a representable
		// increment. Inactive paths stay inactive even if this term wraps.
		index = g.define('(bvadd ${index} (_ bv1 ${g.word_bits}))', .integer).term
	}
	next_guard := g.define('(bvslt ${index} ${high.term})', .boolean).term
	remaining := g.path_and(active, next_guard)
	finished := negate(remaining)
	if g.translates_arbitrary(node, loop, start, negate(finished), mut state) { return }
	g.obligation(node, 'symbolic loop expansion is sufficient: ${g.source_text(node)}', finished, state.path)
	state.path = g.path_and(state.path, finished)
	for exited in breaks {
		g.join_range_exit(node, exited, mut state)!
	}
}

fn (mut g Generator) range_iteration(node &flat.Node, key string, element string, array Value, body []flat.NodeId, index string, mut state State) ![]State {
	// A nested expanded loop owns its own break and continue snapshots.
	g.loop_frames << g.loop_frame(node)
	defer { g.loop_frames.delete_last() }
	outer_names := state.bindings.keys()
	if g.in_arbitrary && array.typ == .text && array.term == g.loop_join.term {
		// An active index is either in the left string or, after subtracting
		// its length, in the right string. Expose this bound to the solver.
		left := g.loop_join.left.length
		right := g.loop_join.right.length
		state.path = g.path_and(state.path, '(or (bvult ${index} ${left}) (bvult (bvsub ${index} ${left}) ${right}))')
	}
	is_slice := array.term != '' && array.term == g.loop_slice.term
	if g.in_arbitrary && is_slice {
		// The checked bounds give 0 <= start <= end <= source.len. On an
		// active iteration i < end - start, so start + i is in the original
		// sequence. Expose this consequence without another bit-vector subtraction.
		position := '(bvadd ${g.loop_slice.start} ${index})'
		state.path = g.path_and(state.path, '(bvult ${position} ${g.loop_slice.source.length})')
	}
	// Each iteration binds new values to the loop variables, which can root
	// snapshot paths such as `x.buf`.
	g.memory_epoch++
	if key !in ['', '_'] {
		state.bindings[key] = Binding{ value: Value{ term: index, typ: .integer } }
	}
	owner := g.loop_array_owner
	bound_owner := g.loop_bound_owner
	bound_length := if bound_owner != '' {
		loop_bound_term(state.bindings[bound_owner] or { Binding{} }.value)
	} else {
		''
	}
	stepped := if key !in ['', '_'] { key } else { g.loop_step }
	g.loop_step = ''
	step := state.bindings[stepped] or { Binding{} }.value
	if element !in ['', '_'] {
		current := if owner != '' {
			state.bindings[owner] or { Binding{ value: array } }.value
		} else {
			array
		}
		if current.length != array.length {
			return g.failure(node, 'the iterated array can change its length in the loop')
		}
		value := if is_slice && g.loop_slice.source.typ == .array {
			position := '(bvadd ${g.loop_slice.start} ${index})'
			if g.loop_slice.records.items.len > 0 {
				g.indexed_record(g.loop_slice.records, position)
			} else {
				g.read_element(node, g.loop_slice.source, position)
			}
		} else if items := g.iteration_records(current, state) {
			g.indexed_record(items, index)
		} else {
			g.read_element(node, current, index)
		}
		state.bindings[element] = Binding{ value: value }
	}
	// Nested loops over other arrays name their own array.
	g.loop_array_owner = ''
	g.loop_bound_owner = ''
	g.statements(body, mut state)!
	g.loop_array_owner = owner
	g.loop_bound_owner = bound_owner
	// C steps the variable itself, which a pointer to it can have changed.
	if step.typ.is_integer() && step.term != '' {
		mut ends := g.loop_frames.last().continues.clone()
		ends << State{ bindings: state.bindings.clone(), path: state.path }
		for end in ends {
			last := end.bindings[stepped] or { continue }
			if end.path != 'false' && last.value.term != step.term {
				if last.value.typ != step.typ {
					return g.failure(node, 'the loop variable `${stepped}` can change in the loop')
				}
				mut ended := State{ bindings: end.bindings.clone(), path: end.path }
				g.safety(node, 'the loop variable `${stepped}` keeps its value', '(= ${last.value.term} ${step.term})', mut
					ended)
			}
		}
	}
	// A new scope is entered on every iteration; only outer assignments
	// survive. Continue snapshots rejoin the next iteration, while breaks
	// are kept separate until after the entire loop.
	for name in state.bindings.keys() {
		if name !in outer_names {
			state.bindings.delete(name)
		}
	}
	for exited in g.loop_frames.last().continues {
		g.join_range_exit(node, exited, mut state)!
	}
	// The next iteration also follows a `continue`, so its state counts here.
	if bound_owner != '' {
		if after := state.bindings[bound_owner] {
			if loop_bound_term(after.value) != bound_length {
				return g.failure(node, 'the array of a range bound can change its length in the loop')
			}
		}
	}
	if owner != '' {
		if after := state.bindings[owner] {
			if after.value.length != array.length {
				return g.failure(node, 'the iterated array can change its length in the loop')
			}
		}
	}
	return g.loop_frames.last().breaks.clone()
}

// loop_bound_term tells whether the bound of a range that names a local changes: the
// variable itself, or the length of the array.
fn loop_bound_term(value Value) string {
	return if value.typ.is_integer() { value.term } else { value.length }
}

fn (mut g Generator) join_range_exit(node &flat.Node, exited State, mut state State) ! {
	if exited.path == 'false' { return }
	fallthrough := State{ bindings: state.bindings.clone(), path: state.path }
	g.merge_states(node, exited.path, exited, fallthrough, mut state)!
}

// dynamic_iterations expands `for i in low .. high` whose `high` the body can
// change, such as a mutable local or a field: like V, every iteration reads
// `high` again before comparing.
fn (mut g Generator) dynamic_iterations(node &flat.Node, key string, body []flat.NodeId, low Value, high_id flat.NodeId, mut state State) ! {
	steps := g.range_steps_left
	loop := ArbitraryLoop{
		body:   body
		form:   .reread_range
		key:    key
		low:    low.term
		source: high_id
	}
	if steps == 0 || g.prefers_arbitrary(body, true) {
		g.arbitrary_loop(node, loop, 'symbolic range loop expansion budget exceeded', mut state)!
		return
	}
	start := g.checkpoint(state)
	g.range_steps_left = 0
	mut index := low.term
	mut active := 'true'
	mut breaks := []State{}
	for _ in 0 .. steps {
		high := g.expression(high_id, mut state)!
		if high.typ != .integer { return g.failure(node, 'range bounds must be ints') }
		guard := g.define('(bvslt ${index} ${high.term})', .boolean).term
		active = g.path_and(active, guard)
		mut iteration := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, active)
		}
		skipped := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, negate(active))
		}
		breaks << g.range_iteration(node, key, '', Value{}, body, index, mut iteration)!
		g.merge_states(node, active, iteration, skipped, mut state)!
		index = g.define('(bvadd ${index} (_ bv1 ${g.word_bits}))', .integer).term
	}
	high := g.expression(high_id, mut state)!
	next_guard := g.define('(bvslt ${index} ${high.term})', .boolean).term
	finished := negate(g.path_and(active, next_guard))
	if g.translates_arbitrary(node, loop, start, negate(finished), mut state) { return }
	g.obligation(node, 'symbolic loop expansion is sufficient: ${g.source_text(node)}', finished, state.path)
	state.path = g.path_and(state.path, finished)
	for exited in breaks {
		g.join_range_exit(node, exited, mut state)!
	}
}

// A mutable string can be rebound between iterations. Use the same value
// for the length test and the byte read, just as for an array field.
fn (mut g Generator) iteration_sequence(id flat.NodeId, state State) ?Value {
	owner := g.a.node(id)
	if owner.kind == .ident {
		binding := state.bindings[owner.value] or { return none }
		if binding.value.typ != .text { return none }
		return binding.value
	}
	return g.snapshot(id, state)
}

// snapshot_iterations reads the current string or array field on every step.
fn (mut g Generator) snapshot_iterations(node &flat.Node, key string, value_id flat.NodeId, owner_id flat.NodeId, body []flat.NodeId, mut state State) ! {
	mut index_name := ''
	mut element_name := key
	if value_id != flat.empty_node {
		index_name = key
		element_name = g.loop_binding(value_id, state)!
		if index_name == element_name && index_name != '_' {
			return g.failure(node, 'array iteration bindings must be distinct')
		}
	}
	owner := g.a.node(owner_id)
	steps := g.range_steps_left
	loop := ArbitraryLoop{
		body:    body
		form:    .snapshot
		key:     index_name
		element: element_name
		source:  owner_id
	}
	if steps == 0 || g.prefers_arbitrary(body, true) {
		g.arbitrary_loop(node, loop, 'symbolic range loop expansion budget exceeded', mut state)!
		return
	}
	start := g.checkpoint(state)
	g.range_steps_left = 0
	mut index := '(_ bv0 ${g.word_bits})'
	mut active := 'true'
	mut breaks := []State{}
	for _ in 0 .. steps {
		// A new epoch makes every read of the field a new snapshot.
		g.memory_epoch++
		current := g.iteration_sequence(owner_id, state) or {
			return g.failure(owner, 'array iteration requires an immutable array binding')
		}
		guard := g.define('(bvslt ${index} ${current.length})', .boolean).term
		active = g.path_and(active, guard)
		mut iteration := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, active)
		}
		skipped := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, negate(active))
		}
		breaks << g.range_iteration(node, index_name, element_name, current, body, index, mut
			iteration)!
		g.merge_states(node, active, iteration, skipped, mut state)!
		index = g.define('(bvadd ${index} (_ bv1 ${g.word_bits}))', .integer).term
	}
	g.memory_epoch++
	last := g.iteration_sequence(owner_id, state) or {
		return g.failure(owner, 'array iteration requires an immutable array binding')
	}
	next_guard := g.define('(bvslt ${index} ${last.length})', .boolean).term
	finished := negate(g.path_and(active, next_guard))
	if g.translates_arbitrary(node, loop, start, negate(finished), mut state) { return }
	g.obligation(node, 'symbolic loop expansion is sufficient: ${g.source_text(node)}', finished, state.path)
	state.path = g.path_and(state.path, finished)
	for exited in breaks {
		g.join_range_exit(node, exited, mut state)!
	}
}

// is_reread_bound reports whether V reads a range bound again before every
// iteration: an identifier, a field chain, or a cast or index of those.
fn (g &Generator) is_reread_bound(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return match node.kind {
		.ident, .int_literal { node.children_count == 0 }
		.selector, .cast_expr { node.children_count == 1 && g.is_reread_bound(g.a.child(node, 0)) }
		.index {
			node.children_count == 2 && node.value == '' && g.a.children_of(node).all(g.is_reread_bound(it))
		}
		else { false }
	}
}

// map_iterations expands `for k, v in m` over an unmodeled map. Every
// iteration binds a key and a value of unknown contents. A body that can
// write memory can add or remove entries, so every iteration then reads the
// map's length again.
fn (mut g Generator) map_iterations(node &flat.Node, key_name string, value_id flat.NodeId, owner_id flat.NodeId, owner Value, body []flat.NodeId, mut state State) ! {
	if value_id == flat.empty_node {
		return g.failure(node, 'a loop over a map needs key and value bindings')
	}
	value_name := g.loop_binding(value_id, state)!
	if key_name == value_name && key_name != '_' {
		return g.failure(node, 'map iteration bindings must be distinct')
	}
	key_type := map_key_type_name(owner.type_name)
	value_type := map_value_type_name(owner.type_name)
	if key_type == '' || value_type == '' {
		return g.failure(node, 'unsupported map type in a loop')
	}
	writes := body.any(g.may_write(it))
	steps := g.range_steps_left
	loop := ArbitraryLoop{
		body:    body
		form:    .dictionary
		key:     key_name
		element: value_name
		source:  owner_id
		owner:   owner
	}
	if steps == 0 || g.prefers_arbitrary(body, true) {
		g.arbitrary_loop(node, loop, 'symbolic range loop expansion budget exceeded', mut state)!
		return
	}
	start := g.checkpoint(state)
	g.range_steps_left = 0
	label := g.source_text(g.a.node(owner_id))
	mut length := g.fresh_length('${label}.len')
	mut index := '(_ bv0 ${g.word_bits})'
	mut active := 'true'
	mut breaks := []State{}
	for _ in 0 .. steps {
		if writes { length = g.fresh_length('${label}.len') }
		guard := g.define('(bvslt ${index} ${length})', .boolean).term
		active = g.path_and(active, guard)
		mut iteration := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, active)
		}
		skipped := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, negate(active))
		}
		if key_name !in ['', '_'] {
			iteration.bindings[key_name] = Binding{
				value: g.fresh_of_type(node, key_type, '${label} key')!
			}
		}
		if value_name !in ['', '_'] {
			iteration.bindings[value_name] = Binding{
				value: g.fresh_of_type(node, value_type, '${label} value')!
			}
		}
		breaks << g.range_iteration(node, '', '', Value{}, body, index, mut iteration)!
		g.merge_states(node, active, iteration, skipped, mut state)!
		index = g.define('(bvadd ${index} (_ bv1 ${g.word_bits}))', .integer).term
	}
	if writes { length = g.fresh_length('${label}.len') }
	next_guard := g.define('(bvslt ${index} ${length})', .boolean).term
	finished := negate(g.path_and(active, next_guard))
	if g.translates_arbitrary(node, loop, start, negate(finished), mut state) { return }
	g.obligation(node, 'symbolic loop expansion is sufficient: ${g.source_text(node)}', finished, state.path)
	state.path = g.path_and(state.path, finished)
	for exited in breaks {
		g.join_range_exit(node, exited, mut state)!
	}
}

// fresh_length is an unknown nonnegative `int`.
fn (mut g Generator) fresh_length(label string) string {
	// Counterexamples must display the length used by the proof, after
	// shifting the unconstrained bits into the nonnegative range.
	symbol := 'v${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${symbol} () ${g.sort(.integer)})'
	length := g.define('(bvlshr ${symbol} (_ bv1 ${g.word_bits}))', .integer).term
	g.inputs << Input{ name: label, symbol: length, type_name: 'int' }
	return length
}

// fresh_of_type gives an unknown value of a type named like a map key or
// value: a builtin scalar, a string, or an unmodeled value of that type.
fn (mut g Generator) fresh_of_type(node &flat.Node, type_name string, label string) !Value {
	if type_name == 'string' { return g.fresh_text(label) }
	if type_name in snapshot_element_names {
		typ := g.scalar(node, type_name)!
		return g.fresh_scalar(label, typ)
	}
	return Value{
		typ:       .opaque
		type_name: type_name
		pointer:   is_pointer_type(type_name)
		pointee:   scalar_pointee(type_name)
	}
}
