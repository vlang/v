module verify

import v.flat

// A loop that does not fit into the function's expansion budget is checked for
// one arbitrary iteration. Its head stands for every iteration: each local that
// an iteration can leave different has an unknown value there. A local that no
// iteration changes keeps its value, by induction. This proves partial
// correctness and, like an invariant loop, claims nothing about termination.

// Each pass adds changed locals; loops that need more passes are not modeled.
const max_loop_passes = 32

// Nested loops multiply the passes; this bounds the work for one function.
const max_loop_translations = 256

enum LoopForm {
	conditional
	range
	reread_range
	snapshot
	dictionary
	metadata
	unmodeled
	typed_range
	elements
}

struct ArbitraryLoop {
	form LoopForm
	body []flat.NodeId
	// The condition and post statement of a conditional loop.
	condition flat.NodeId = flat.empty_node
	post      flat.NodeId = flat.empty_node
	// The iteration variable, and the element variable of a loop over `array`.
	key     string
	element string
	array   Value
	low     string
	high    string
	// The bound, array field or map that every iteration reads again.
	source flat.NodeId = flat.empty_node
	owner  Value
	// The bindings of a loop over an unmodeled value.
	iterated IteratedKind
	// The element binding names the element: `for mut x in items`.
	writes_it bool
	// The bounds of a range that is not one of ints.
	first  Value
	last   Value
	lowest flat.NodeId = flat.empty_node
	bound  flat.NodeId = flat.empty_node
	// The expression that runs for every element, the names it has for the element, and
	// the condition under which there is one.
	result  flat.NodeId = flat.empty_node
	given   map[string]Binding
	reached string
	// The comparison whose distance must shrink, for a loop that may not end otherwise.
	measure flat.NodeId = flat.empty_node
}

// LoopChanges names what iterations change: `x` for a scalar or the contents of
// a sequence, `x#len` for its length, `x#nil_data` for a potentially missing
// array buffer and `x.field` for a leaf of a struct.
struct LoopChanges {
mut:
	keys map[string]bool
	// Arrays and strings that can share memory with escaped locals.
	shared map[string]bool
	// Unmodeled locals whose type is not known to be the same in all iterations. The
	// value says whether one of them is a pointer.
	vague map[string]bool
}

struct LoopFacts {
	escaped        int
	headers        int
	roots          int
	casts          int
	shares_locals  bool
	aliases_memory bool
	writes_shared  bool
	calls_unseen   bool
	shared_at_head []string
}

struct LoopOutcome {
mut:
	backs  []State
	breaks []State
	exit   State
	paces  []LoopPace
	guards []ExitGuard
	// The distance of `loop.measure` at the start of the iteration.
	distance ?LoopDistance
}

// LoopPace says that `name` grows by at most one in an iteration, and what grows by at
// least one: the index of the loop, or the local `driver`.
struct LoopPace {
	name   string
	entry  string
	index  string
	first  string
	driver string
}

// loop_within_budget translates a loop. Every step of an expansion translates the loops
// in the body again, also those of calls such as `items.any(it > 0)`. When that uses up
// the passes of the function, the loop is translated by one arbitrary iteration instead.
fn (mut g Generator) loop_within_budget(id flat.NodeId, mut state State) ! {
	start := g.checkpoint(state)
	err_scopes := g.err_scopes.clone()
	jump_scopes := g.jump_scopes.clone()
	g.translate_loop(id, mut state) or {
		if g.loop_passes_left > 0 || start.passes == 0 || g.in_arbitrary || g.avoids_expansion
			|| g.in_contract || g.describes_calls || 'total' in g.policies[g.function_name] {
			return err
		}
		g.restore(start, mut state)
		g.err_scopes = err_scopes
		g.jump_scopes = jump_scopes
		g.loop_passes_left = start.passes
		g.avoids_expansion = true
		defer { g.avoids_expansion = false }
		g.translate_loop(id, mut state)!
	}
}

fn (mut g Generator) translate_loop(id flat.NodeId, mut state State) ! {
	if g.a.node(id).kind == .for_stmt {
		g.invariant_loop(g.a.node(id), mut state)!
	} else {
		g.range_loop(id, mut state)!
	}
}

// prefers_arbitrary reports whether a loop with a symbolic number of iterations is
// not expanded although steps are left: a nested loop would find none, and
// inside an arbitrary iteration nothing bounds the number of iterations.
fn (g &Generator) prefers_arbitrary(body []flat.NodeId, literal bool) bool {
	return ((g.in_arbitrary || g.avoids_expansion) && !g.describes_calls && !g.in_defer)
		|| body.any(g.contains_expanded_loop(it, literal, true))
}

// contains_expanded_loop reports whether a statement contains a nested loop that
// is expanded. Literal ranges and conditional loops count only on request: they
// need few steps of the budget, while a symbolic number of iterations needs all.
fn (g &Generator) contains_expanded_loop(id flat.NodeId, literal bool, conditional bool) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] { return false }
	if node.kind == .for_in_stmt && (literal || !g.is_literal_range(node)) { return true }
	if node.kind == .for_stmt && conditional {
		children := g.a.children_of(node)
		if children.len < 4 { return true }
		first := g.a.node(children[3])
		if first.kind != .assert_stmt || first.children_count != 2
			|| g.a.child_node(first, 1).value != 'invariant' {
			return true
		}
	}
	return g.a.children_of(node).any(g.contains_expanded_loop(it, literal, conditional))
}

fn (g &Generator) is_literal_range(node &flat.Node) bool {
	children := g.a.children_of(node)
	if children.len < 3 { return false }
	if node.value == '4' && children.len >= 4 {
		return g.a.node(children[2]).kind == .int_literal
			&& g.a.node(children[3]).kind == .int_literal
	}
	bounds := g.a.node(children[2])
	return bounds.kind == .range && bounds.children_count == 2
		&& g.a.child_node(bounds, 0).kind == .int_literal
		&& g.a.child_node(bounds, 1).kind == .int_literal
}

// arbitrary_loop translates a loop by one arbitrary iteration. The first pass
// assumes that no local changes; each further pass forgets the locals that the
// previous one changed. In the last pass an iteration that starts in a state of
// the head ends in one, so the head covers every iteration by induction.
fn (mut g Generator) arbitrary_loop(node &flat.Node, loop ArbitraryLoop, budget string, mut state State) ! {
	// Arbitrary iteration proves safety, but says nothing about eventual exit.
	if loop.form != .elements && 'total' in g.policies[g.function_name] {
		return g.failure(node, 'total functions require a termination proof for every loop')
	}
	// A call that its signature can describe is not worth an approximated body.
	if g.in_contract || g.constant_stack.len > 0 || g.describes_calls {
		return g.failure(node, budget)
	}
	mut changes := LoopChanges{}
	for _ in 0 .. max_loop_passes {
		if g.loop_passes_left == 0 {
			return g.failure(node, 'loop translation budget exceeded')
		}
		g.loop_passes_left--
		inputs := g.inputs.len
		definitions := g.definitions.len
		obligations := g.obligations.len
		deferred := g.deferred.len
		steps := g.range_steps_left
		calls := g.inline_steps_left
		outer_exit := g.inline_exit
		constants := g.constant_values.clone()
		frames := g.loop_frames.clone()
		jumps := g.goto_frames.clone()
		// Memory that the proof does not model can change in every iteration.
		g.memory_epoch++
		mut head := g.loop_head(node, loop, changes, state)!
		before := g.loop_facts(head)
		outer := g.in_arbitrary
		g.in_arbitrary = true
		mut outcome := g.arbitrary_iteration(node, loop, changes, state, mut head) or {
			g.in_arbitrary = outer
			return err
		}
		g.in_arbitrary = outer
		if g.deferred.len != deferred {
			return g.failure(node, 'a defer in a loop beyond the expansion budget is unsupported')
		}
		reached := g.loop_facts(head)
		mut stable := reached == before
		// Arrays that an iteration shares are shared at the start of the next one.
		for name in reached.shared_at_head {
			if name !in before.shared_at_head { changes.shared[name] = true }
		}
		for back in outcome.backs {
			if back.path == 'false' { continue }
			if g.add_changes(node, head, back, mut changes)! { stable = false }
		}
		if !stable {
			// Only the last pass is part of the proof. Symbols are not reused, so
			// a stale term would be an error of the solver.
			g.inputs = g.inputs[..inputs].clone()
			g.definitions = g.definitions[..definitions].clone()
			g.obligations = g.obligations[..obligations].clone()
			g.range_steps_left = steps
			g.inline_steps_left = calls
			g.inline_exit = outer_exit
			g.constant_values = constants.clone()
			// Jumps of this pass to outer loops do not count.
			g.loop_frames = frames.clone()
			g.goto_frames = jumps.clone()
			continue
		}
		g.check_counters(node, loop, changes, state, outcome.backs)
		g.check_paces(node, outcome)
		g.check_exit_guards(node, state, outcome)
		g.check_narrowing(node, loop, changes, state, outcome.backs)
		g.check_measure(node, loop, changes, state, outcome)
		names := state.bindings.keys()
		for name in names {
			state.bindings[name] = outcome.exit.bindings[name] or {
				return g.failure(node, 'lost loop binding `${name}`')
			}
		}
		state.path = outcome.exit.path
		for exited in outcome.breaks {
			g.join_range_exit(node, exited, mut state)!
		}
		g.memory_epoch++
		return
	}
	return g.failure(node, 'a loop beyond the expansion budget changes too many locals')
}

// translates_arbitrary replaces an expansion that does not cover every execution by one
// arbitrary iteration, and reports whether it did. `unfinished` holds when another
// iteration would follow. The expansion stays when no values are found for which it does,
// when the loop has no other translation, or when it may never end: its goal says so.
// A chain of multiplications, as `n = n * 10 + digit` gives, is out of reach for solvers.
fn (mut g Generator) translates_arbitrary(node &flat.Node, loop ArbitraryLoop, start Checkpoint, unfinished string, mut state State) bool {
	if g.in_contract || g.constant_stack.len > 0 || g.describes_calls
		|| 'total' in g.policies[g.function_name] {
		return false
	}
	found := has_witness(g.definitions, g.path_and(state.path, unfinished))
	// Without a plain reason to end, every iteration has to prove that it gets closer.
	measure := if g.surely_ends(loop) {
		flat.empty_node
	} else {
		g.loop_measure(loop) or { return false }
	}
	if measure != flat.empty_node {
		if !found { return false }
	} else if !(found || loop.body.any(g.multiplies_itself(it))
		|| g.may_need_more(loop, start.path, unfinished)) {
		return false
	}
	expanded := g.checkpoint(state)
	inputs := g.inputs
	definitions := g.definitions
	obligations := g.obligations
	deferred := g.deferred
	passes := g.loop_passes_left
	g.restore(start, mut state)
	// Loops in the abandoned expansion do not count. Inside an arbitrary iteration no
	// other loop is expanded first, so this cannot repeat at every level of nesting.
	g.loop_passes_left = start.passes
	g.arbitrary_loop(node, ArbitraryLoop{ ...loop, measure: measure }, 'loop expansion budget exceeded', mut
		state) or {
		g.inputs = inputs
		g.definitions = definitions
		g.obligations = obligations
		g.deferred = deferred
		g.restore(expanded, mut state)
		g.loop_passes_left = passes
		return false
	}
	return true
}

// arbitrary_iteration translates the guard and the body in the state `head`.
// `head` keeps the state that the iteration starts in.
fn (mut g Generator) arbitrary_iteration(node &flat.Node, loop ArbitraryLoop, changes LoopChanges, entry State, mut head State) !LoopOutcome {
	mut current := State{ bindings: head.bindings.clone(), path: head.path }
	mut index := ''
	mut array := loop.array
	mut guard := 'true'
	mut distance := ?LoopDistance(none)
	mut typed_index := Value{}
	mut paces := []LoopPace{}
	guards := g.exit_guards(loop, changes, entry)
	for leaving in guards {
		if condition := g.exit_guard_condition(leaving, entry, current) {
			current.path = g.path_and(current.path, condition)
		}
	}
	outer_scope := g.comptime_scope
	defer {
		g.comptime_scope = outer_scope
	}
	if loop.form == .metadata {
		// Conditions such as `$if field.typ is int` differ between iterations.
		g.next_symbol++
		g.comptime_scope = g.next_symbol.str()
		index = '(_ bv0 ${g.word_bits})'
		guard = g.fresh_scalar('another member', .boolean).term
	} else if loop.form == .unmodeled {
		index = g.fresh_length('loop index')
		if loop.source != flat.empty_node { g.iterated_value(loop.source, mut current)! }
		if loop.iterated.runs_next { g.unseen_effect(node, true, mut current)! }
		guard = g.fresh_scalar('another iteration', .boolean).term
	} else if loop.form == .elements {
		guard = loop.reached
	} else if loop.form == .typed_range {
		typed_index, guard = g.typed_guard(node, loop, mut current)!
	} else if loop.form == .conditional {
		if range := g.narrowing(loop, changes, entry) {
			inside, ordered := g.narrowing_conditions(range, entry, current) or { 'true', 'true' }
			current.path = g.path_and(g.path_and(current.path, inside), ordered)
		}
		paces = g.loop_paces(loop, changes, entry, '')
		g.assume_paces(paces, mut current)
		if loop.measure != flat.empty_node {
			distance = g.loop_distance(loop.measure, current) or {
				return g.failure(node, 'the distance to the end of the loop is unknown')
			}
		}
		guard = g.loop_guard(node, loop.condition, mut current)!.term
	} else {
		index = g.fresh_scalar(if loop.key in ['', '_'] { 'loop index' } else { loop.key }, .integer).term
		low := if loop.low != '' { loop.low } else { '(_ bv0 ${g.word_bits})' }
		// Every increment follows a comparison with the bound, so the index
		// does not wrap and stays at or above the lower bound.
		current.path = g.path_and(current.path, '(bvsle ${low} ${index})')
		if low.starts_with('(_ bv') {
			paces = g.loop_paces(loop, changes, entry, index)
			g.assume_paces(paces, mut current)
		}
		mut high := loop.high
		match loop.form {
			.reread_range {
				value := g.expression(loop.source, mut current)!
				if value.typ != .integer {
					return g.failure(node, 'range bounds must be ints')
				}
				high = value.term
			}
			.snapshot {
				array = g.iteration_sequence(loop.source, current) or {
					return g.failure(node, 'array iteration requires an immutable array binding')
				}
				high = array.length
			}
			.dictionary {
				high = g.fresh_length('${g.source_text(g.a.node(loop.source))}.len')
			}
			else {}
		}
		if loop.form == .range {
			// The bound stays the same, and only an index below it is increased.
			current.path = g.path_and(current.path, '(or (= ${index} ${low}) (bvsle ${index} ${high}))')
		}
		guard = g.define('(bvslt ${index} ${high})', .boolean).term
	}
	mut outcome := LoopOutcome{
		paces:    paces
		guards:   guards
		distance: distance
		exit:     State{
			bindings: current.bindings.clone()
			path:     g.path_and(current.path, negate(guard))
		}
	}
	mut iteration := State{
		bindings: current.bindings.clone()
		path:     g.path_and(current.path, guard)
	}
	if loop.form == .elements {
		g.element_value = g.element_expression(loop.result, loop.given, mut iteration)!
	} else if loop.form == .conditional {
		names := head.bindings.keys()
		g.loop_frames << g.loop_frame(node)
		outer := g.narrowed
		g.narrowed = g.narrowing(loop, changes, entry) or { Narrowing{} }
		defer { g.narrowed = outer }
		g.statements(loop.body, mut iteration) or {
			g.loop_frames.delete_last()
			return err
		}
		frame := g.loop_frames.pop()
		outcome.breaks << frame.breaks
		for jumped in frame.continues {
			iteration = g.join_states(node, names, jumped, iteration)!
		}
		for name in iteration.bindings.keys() {
			if name !in names { iteration.bindings.delete(name) }
		}
		if loop.post != flat.empty_node && g.a.node(loop.post).kind != .empty {
			g.statement(loop.post, mut iteration)!
		}
	} else if loop.form == .metadata {
		if loop.element != '_' {
			iteration.bindings[loop.element] = Binding{
				value: loop.owner
			}
		}
		outcome.breaks << g.range_iteration(node, '', '', Value{}, loop.body, index, mut
			iteration)!
	} else if loop.form in [.unmodeled, .typed_range] {
		if loop.form == .unmodeled {
			g.bind_iterated(node, loop, index, mut iteration)!
		} else if loop.key !in ['', '_'] {
			iteration.bindings[loop.key] = Binding{ value: typed_index }
		}
		g.loop_step = loop.key
		outcome.breaks << g.range_iteration(node, '', '', Value{}, loop.body, index, mut
			iteration)!
	} else if loop.form == .dictionary {
		g.bind_map_entry(node, loop, mut iteration)!
		outcome.breaks << g.range_iteration(node, '', '', Value{}, loop.body, index, mut
			iteration)!
	} else {
		outcome.breaks << g.range_iteration(node, loop.key, loop.element, array, loop.body,
			index, mut iteration)!
	}
	outcome.backs << iteration
	return outcome
}

fn (mut g Generator) bind_map_entry(node &flat.Node, loop ArbitraryLoop, mut state State) ! {
	label := g.source_text(g.a.node(loop.source))
	if loop.key !in ['', '_'] {
		state.bindings[loop.key] = Binding{
			value: g.fresh_of_type(node, map_key_type_name(loop.owner.type_name), '${label} key')!
		}
	}
	if loop.element !in ['', '_'] {
		state.bindings[loop.element] = Binding{
			value: g.fresh_of_type(node, map_value_type_name(loop.owner.type_name), '${label} value')!
		}
	}
}

// each_element translates an expression that V runs once for every element, such as `f(it)`
// in `a.map(f(it))` or in `[]int{len: n, init: f(index)}`. `given` binds the names of the
// element, and `reached` holds if there is one. The result is that of any element.
fn (mut g Generator) each_element(node &flat.Node, id flat.NodeId, given map[string]Binding, reached string, mut state State) !Value {
	start := g.checkpoint(state)
	mark := g.order_mark(true, state)
	mut iteration := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, reached)
	}
	result := g.element_expression(id, given, mut iteration)!
	effects := g.effects_since(mark, iteration)
	if effects.changed.len == 0 && !effects.memory {
		// Every run starts in the same state. The facts it establishes, as after
		// `return`, only hold if it ran.
		skipped := State{
			bindings: state.bindings.clone()
			path:     g.path_and(state.path, negate(reached))
		}
		g.merge_states(node, reached, iteration, skipped, mut state)!
		return result
	}
	// Later elements see what the earlier ones changed.
	g.restore(start, mut state)
	g.arbitrary_loop(node, ArbitraryLoop{
		form:    .elements
		body:    [id]
		result:  id
		given:   given
		reached: reached
	}, 'an expression over elements with these effects is unsupported', mut state)!
	return g.element_value
}

fn (mut g Generator) element_expression(id flat.NodeId, given map[string]Binding, mut state State) !Value {
	mut hidden := map[string]Binding{}
	for name, binding in given {
		if name in state.bindings { hidden[name] = state.bindings[name] }
		state.bindings[name] = binding
	}
	saved_scope := g.it_scope
	saved_names := g.it_names
	g.next_symbol++
	g.it_scope = g.next_symbol.str()
	g.it_names = given.keys()
	g.it_names << saved_names
	defer {
		g.it_scope = saved_scope
		g.it_names = saved_names
	}
	result := g.expression(id, mut state)!
	for name, _ in given {
		if name in hidden {
			state.bindings[name] = hidden[name]
		} else {
			state.bindings.delete(name)
		}
	}
	return result
}

// loop_head returns `entry` with unknown values for all changes.
fn (mut g Generator) loop_head(node &flat.Node, loop ArbitraryLoop, changes LoopChanges, entry State) !State {
	mut head := State{ bindings: entry.bindings.clone(), path: entry.path }
	// Changed arrays with one term at entry can share a buffer or be copies: they
	// get separate contents, and any unseen write changes all of them.
	mut buffers := map[string]string{}
	for name, binding in entry.bindings {
		value := binding.value
		mut fresh := value
		if name in changes.vague {
			fresh = Value{
				typ:     .opaque
				pointer: changes.vague[name]
			}
		} else if value.typ == .record {
			mut fields := value.fields.clone()
			mut modeled := map[string]bool{}
			for leaf in g.record_leaves(value.record_name, '', 0) {
				key := '${name}.${leaf.key}'
				modeled[leaf.key] = true
				modeled['${leaf.key}#len'] = true
				if changes.keys[key] || changes.keys['${key}#len'] {
					g.store_fresh_leaf(mut fields, leaf, 'loop ${key}')
					if relation := g.field_direction(loop, key, leaf.field.typ) {
						head.path = g.path_and(head.path,
							'(${relation} ${fields[leaf.key]} ${value.fields[leaf.key]})')
					}
				}
				if changes.shared[key] { g.escaped_terms[fields[leaf.key]] = true }
			}
			for field, _ in fields {
				if changes.keys['${name}.${field}'] && !modeled[field] {
					return g.failure(node, 'a loop beyond the expansion budget changes `${name}.${field}`')
				}
			}
			fresh = Value{ ...value, fields: fields }
		} else if value.typ in [.array, .text] {
			if changes.keys[name] {
				fresh = g.loop_sequence(name, value, changes.keys['${name}#len'], mut head)
				if value.typ == .array && value.fixed_length < 0 {
					if other := buffers[value.term] {
						g.escaped_terms[other] = true
						g.escaped_terms[fresh.term] = true
					}
					buffers[value.term] = fresh.term
				}
			}
			if changes.keys['${name}#nil_data'] {
				fresh = Value{ ...fresh, nil_data_when: 'true' }
			}
			if changes.shared[name] { g.escaped_terms[fresh.term] = true }
		} else if changes.keys[name] {
			fresh = Value{
				...g.fresh_scalar('loop ${name}', value.typ)
				enum_name:  value.enum_name
				alias_name: value.alias_name
			}
			if g.counts_up(loop, name, value.typ) {
				head.path = g.path_and(head.path, '(bvsge ${fresh.term} ${value.term})')
			} else if g.counts_down(loop, name, value.typ) {
				head.path = g.path_and(head.path, '(bvsle ${fresh.term} ${value.term})')
			} else if g.accumulates(loop, name, value, entry) {
				head.path = g.path_and(head.path, g.sign_condition(fresh, value))
			}
		}
		head.bindings[name] = Binding{ ...binding, value: fresh }
	}
	return head
}

// add_changes records the locals whose value differs between the start and the
// end of an iteration, and reports whether any of them was not known.
fn (mut g Generator) add_changes(node &flat.Node, head State, back State, mut changes LoopChanges) !bool {
	known := changes.keys.len + changes.shared.len + changes.vague.len
	mut points := false
	for name, binding in head.bindings {
		before := binding.value
		after := back.bindings[name] or { return g.failure(node, 'lost loop binding `${name}`') }.value
		if can_be_vague(before) && can_be_vague(after)
			&& (name in changes.vague || changes_kind(before, after)) {
			pointer := before.pointer || after.pointer
			if name in changes.vague && pointer && !changes.vague[name] { points = true }
			changes.vague[name] = changes.vague[name] || pointer
			continue
		}
		if before.typ != after.typ || before.interface_name != after.interface_name
			|| before.record_name != after.record_name || before.element_type != after.element_type {
			return g.failure(node, 'a loop beyond the expansion budget changes the kind of `${name}`')
		}
		if before.typ == .record {
			for key, term in before.fields {
				changed := after.fields[key] or {
					return g.failure(node, 'lost field `${name}.${key}` in a loop')
				}
				if changed != term { changes.keys['${name}.${key}'] = true }
				if g.escaped_terms[changed] && !g.escaped_terms[term] {
					changes.shared['${name}.${key}'] = true
				}
			}
			if before.fields.len != after.fields.len {
				return g.failure(node, 'a loop beyond the expansion budget changes the kind of `${name}`')
			}
		} else if before.typ in [.array, .text] {
			if before.typ == .array && before.fixed_length != after.fixed_length {
				return g.failure(node, 'a loop beyond the expansion budget changes the kind of `${name}`')
			}
			if before.term != after.term { changes.keys[name] = true }
			if before.length != after.length {
				changes.keys[name] = true
				changes.keys['${name}#len'] = true
			}
			if after.nil_data_when != 'false' && after.nil_data_when != before.nil_data_when {
				changes.keys['${name}#nil_data'] = true
			}
			if g.escaped_terms[after.term] && !g.escaped_terms[before.term] {
				changes.shared[name] = true
			}
		} else if before.typ == .opaque {
			if changes_kind(before, after) {
				return g.failure(node, 'a loop beyond the expansion budget changes the kind of `${name}`')
			}
		} else if before.typ.is_scalar() || before.typ.is_float() {
			if before.term != after.term { changes.keys[name] = true }
		} else if !same_term(before, after) || before.entries != after.entries {
			if before.typ == .dictionary { g.map_overflow = true }
			return g.failure(node, 'a loop beyond the expansion budget changes `${name}`')
		}
	}
	// Later writes find the arrays that share a buffer by their terms, which an
	// iteration can make equal.
	arrays := head.bindings.keys().filter(head.bindings[it].value.typ == .array
		&& head.bindings[it].value.fixed_length < 0)
	for position, left in arrays {
		for right in arrays[position + 1..] {
			if head.bindings[left].value.term != head.bindings[right].value.term
				&& back.bindings[left].value.term == back.bindings[right].value.term {
				changes.shared[left] = true
				changes.shared[right] = true
			}
		}
	}
	return points
		|| changes.keys.len + changes.shared.len + changes.vague.len != known
}

// changes_kind reports whether the unmodeled value `after` does not fit what is known
// about `before`.
fn changes_kind(before Value, after Value) bool {
	return before.pointer != after.pointer || before.pointee != after.pointee
		|| before.term != after.term || before.present != after.present
		|| before.fn_type != after.fn_type
		|| (before.type_name != '' && after.type_name !in ['', before.type_name])
}

// can_be_vague reports whether a value of an unknown type can stand for a value.
fn can_be_vague(value Value) bool {
	return value.typ == .opaque && value.interface_name == '' && value.present == ''
}

// is_loop_object reports whether a hidden name is the one of an object that an iteration
// allocated. The next iteration, and the next pass, allocate another one.
fn is_loop_object(name string, head State) bool {
	return name.starts_with('@heap') && name !in head.bindings
}

fn lasting_names(names map[string]bool, head State) int {
	mut count := 0
	for name, _ in names {
		if !is_loop_object(name, head) { count++ }
	}
	return count
}

// loop_facts collects what translating an iteration can establish for all of
// the function, such as escaped locals. An iteration starts with these facts.
fn (g &Generator) loop_facts(head State) LoopFacts {
	mut shared := []string{}
	for name, binding in head.bindings {
		if g.escaped_terms[binding.value.term] { shared << name }
		for key, term in binding.value.fields {
			if g.escaped_terms[term] { shared << '${name}.${key}' }
		}
	}
	return LoopFacts{
		escaped:        lasting_names(g.escaped, head)
		headers:        lasting_names(g.escaped_headers, head)
		roots:          g.snapshot_roots.keys().filter(!is_loop_object(it, head)).len
		casts:          g.smart_cast_roots.len
		shares_locals:  g.shares_locals
		aliases_memory: g.aliases_memory
		writes_shared:  g.current_writes_shared
		calls_unseen:   g.current_calls_unseen
		shared_at_head: shared
	}
}

// counts_up reports whether a loop changes the signed integer `name` by adding
// to it only. The head then assumes that it is at least its value at entry, and
// `check_counters` has every iteration prove that: this is only a guess.
fn (g &Generator) counts_up(loop ArbitraryLoop, name string, typ Scalar) bool {
	if !typ.is_integer() || typ.is_unsigned() || g.hands_out_owner(loop, name) { return false }
	mut ids := loop.body.clone()
	if loop.post != flat.empty_node { ids << loop.post }
	return ids.any(g.adds_to(it, name)) && !ids.any(g.lowers(it, name))
}

fn (g &Generator) adds_to(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.children_count > 0 && g.names(g.a.child(node, 0), name)
		&& ((node.kind == .postfix && node.op == .inc)
			|| (node.kind in [.assign, .selector_assign] && node.op == .plus_assign)) {
		return true
	}
	return g.a.children_of(node).any(g.adds_to(it, name))
}

// lowers reports whether a statement can write `name` in another way than
// adding a literal to it.
fn (g &Generator) lowers(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.is_mut && g.names(id, name) { return true }
	if node.kind in [.assign, .selector_assign] && node.children_count >= 2 {
		if node.children_count > 2 {
			if g.a.children_of(node).any(g.names(it, name)) { return true }
		} else if g.names(g.a.child(node, 0), name) && (node.op != .plus_assign
			|| g.a.child_node(node, 1).kind != .int_literal) {
			return true
		}
	}
	if node.children_count == 1 && g.names(g.a.child(node, 0), name)
		&& ((node.kind == .postfix && node.op == .dec)
			|| (node.kind == .prefix && node.op == .amp)) {
		return true
	}
	return g.a.children_of(node).any(g.lowers(it, name))
}

// counts_down is counts_up for a loop that only subtracts from `name`.
fn (g &Generator) counts_down(loop ArbitraryLoop, name string, typ Scalar) bool {
	if !typ.is_integer() || typ.is_unsigned() || g.hands_out_owner(loop, name) { return false }
	mut ids := loop.body.clone()
	if loop.post != flat.empty_node { ids << loop.post }
	return ids.any(g.steps_down(it, name)) && !ids.any(g.moves_back(it, name, false))
}

fn (g &Generator) steps_down(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return g.step_direction(node, name) < 0 || g.a.children_of(node).any(g.steps_down(it, name))
}

// check_counters proves that no iteration takes a counter below its value at
// entry, or above it for one that counts down, which the head of the loop assumes.
fn (mut g Generator) check_counters(node &flat.Node, loop ArbitraryLoop, changes LoopChanges, entry State, backs []State) {
	g.check_field_counters(node, loop, changes, entry, backs)
	for name, binding in entry.bindings {
		if !changes.keys[name] { continue }
		up := g.counts_up(loop, name, binding.value.typ)
		if !up && !g.counts_down(loop, name, binding.value.typ) {
			if !g.accumulates(loop, name, binding.value, entry) { continue }
			for back in backs {
				if back.path == 'false' { continue }
				after := back.bindings[name] or { continue }
				g.obligation(node, 'the loop keeps `${name}` at or above zero',
					g.sign_condition(after.value, binding.value), back.path)
			}
			continue
		}
		for back in backs {
			if back.path == 'false' { continue }
			after := back.bindings[name] or { continue }
			side := if up { 'above' } else { 'below' }
			relation := if up { 'bvsge' } else { 'bvsle' }
			g.obligation(node, 'the loop keeps `${name}` at or ${side} its first value',
				'(${relation} ${after.value.term} ${binding.value.term})', back.path)
		}
	}
}

// loop_paces finds the counters that an iteration increases at most once, such as `n` in
// `for x in items { if x > 0 { n++ } }`. This too is a guess, which `check_paces` proves.
fn (g &Generator) loop_paces(loop ArbitraryLoop, changes LoopChanges, entry State, index string) []LoopPace {
	mut pace := LoopPace{
		index: index
		first: if loop.low != '' { loop.low } else { '(_ bv0 ${g.word_bits})' }
	}
	if index == '' {
		for name, binding in entry.bindings {
			if changes.keys[name] && binding.value.term.starts_with('(_ bv')
				&& g.width(binding.value.typ) == g.word_bits
				&& g.counts_up(loop, name, binding.value.typ) && g.steps_always(loop, name) {
				pace = LoopPace{ driver: name, first: binding.value.term }
				break
			}
		}
		if pace.driver == '' { return [] }
	}
	mut paces := []LoopPace{}
	for name, binding in entry.bindings {
		// Without a constant first value, the counter can pass any bound.
		if !binding.value.term.starts_with('(_ bv') { continue }
		typ := binding.value.typ
		if name == pace.driver || !changes.keys[name] || !g.counts_up(loop, name, typ)
			|| g.width(typ) != g.word_bits {
			continue
		}
		mut ids := loop.body.clone()
		if loop.post != flat.empty_node { ids << loop.post }
		mut most := 0
		for id in ids { most += g.most_steps(id, name) }
		if most == 1 { paces << LoopPace{ ...pace, name: name, entry: binding.value.term } }
	}
	return paces
}

// steps_always reports whether every iteration that ends normally adds to `name`.
fn (g &Generator) steps_always(loop ArbitraryLoop, name string) bool {
	if loop.post != flat.empty_node && g.adds_directly(loop.post, name) { return true }
	return loop.body.any(g.adds_directly(it, name)) && !loop.body.any(g.contains_continue(it))
}

fn (g &Generator) contains_continue(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return node.kind in [.continue_stmt, .goto_stmt] || g.a.children_of(node).any(g.contains_continue(it))
}

fn (g &Generator) adds_directly(id flat.NodeId, name string) bool {
	node := g.a.node(id)
	if node.kind == .expr_stmt && node.children_count == 1 {
		return g.adds_directly(g.a.child(node, 0), name)
	}
	return node.kind in [.postfix, .assign] && g.adds_to(id, name)
}

// most_steps counts the statements that add one to `name`. A statement that adds more, or
// that can run more than once in an iteration, counts as two.
fn (g &Generator) most_steps(id flat.NodeId, name string) int {
	if int(id) < 0 || int(id) >= g.a.nodes.len || !g.adds_to(id, name) { return 0 }
	node := g.a.node(id)
	if node.kind == .postfix { return 1 }
	if node.kind == .assign {
		return if g.a.child_node(node, 1).value == '1' { 1 } else { 2 }
	}
	if node.kind !in [.expr_stmt, .if_expr, .block, .match_stmt, .match_branch] { return 2 }
	mut most := 0
	for child in g.a.children_of(node) { most += g.most_steps(child, name) }
	return most
}

fn (g &Generator) pace_condition(pace LoopPace, value string, index string) string {
	return '(bvsle (bvsub ${value} ${pace.entry}) (bvsub ${index} ${pace.first}))'
}

fn (mut g Generator) assume_paces(paces []LoopPace, mut head State) {
	for pace in paces {
		index := if pace.driver == '' {
			pace.index
		} else {
			head.bindings[pace.driver] or { continue }.value.term
		}
		value := head.bindings[pace.name] or { continue }.value.term
		head.path = g.path_and(head.path, g.pace_condition(pace, value, index))
	}
}

// check_paces proves what the head of the loop assumed with assume_paces.
fn (mut g Generator) check_paces(node &flat.Node, outcome LoopOutcome) {
	for pace in outcome.paces {
		for back in outcome.backs {
			if back.path == 'false' { continue }
			value := back.bindings[pace.name] or { continue }.value.term
			index := if pace.driver == '' {
				'(bvadd ${pace.index} (_ bv1 ${g.word_bits}))'
			} else {
				back.bindings[pace.driver] or { continue }.value.term
			}
			g.obligation(node, 'the loop increases `${pace.name}` at most once in an iteration',
				g.pace_condition(pace, value, index), back.path)
		}
	}
}

// surely_ends reports whether it is plain to see that a loop stops: a range whose bound the
// body does not write, or a condition on a local that every iteration steps towards it.
fn (g &Generator) surely_ends(loop ArbitraryLoop) bool {
	if loop.form == .reread_range || (loop.form == .snapshot && g.a.node(loop.source).kind == .ident) {
		return !g.writes_operand(loop, loop.source)
	}
	return loop.form != .conditional || g.steps_to_exit(loop, loop.condition)
}

fn (g &Generator) steps_to_exit(loop ArbitraryLoop, id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .paren && node.children_count == 1 {
		return g.steps_to_exit(loop, g.a.child(node, 0))
	}
	if node.kind != .infix || node.children_count != 2 { return false }
	left := g.a.child(node, 0)
	right := g.a.child(node, 1)
	return match node.op {
		.logical_and { g.steps_to_exit(loop, left) || g.steps_to_exit(loop, right) }
		.lt, .le { g.approaches(loop, left, right, true) || g.approaches(loop, right, left, false) }
		.gt, .ge { g.approaches(loop, left, right, false) || g.approaches(loop, right, left, true) }
		else { false }
	}
}

// approaches reports whether every iteration moves the local `id` up, or down, to a bound
// that stays the same.
fn (g &Generator) approaches(loop ArbitraryLoop, id flat.NodeId, bound flat.NodeId, up bool) bool {
	node := g.a.node(id)
	if node.kind != .ident || node.children_count != 0 || g.writes_operand(loop, bound) {
		return false
	}
	mut ids := loop.body.clone()
	if loop.post != flat.empty_node {
		ids << loop.post
		if g.moves_directly(loop.post, node.value, up) {
			return ids.all(!g.moves_back(it, node.value, up))
		}
	}
	return loop.body.any(g.moves_directly(it, node.value, up))
		&& !loop.body.any(g.contains_continue(it)) && ids.all(!g.moves_back(it, node.value, up))
}

// writes_operand reports whether a loop writes a local that an expression names.
fn (g &Generator) writes_operand(loop ArbitraryLoop, id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .ident && g.body_writes_whole(loop.body, node.value) { return true }
	return g.a.children_of(node).any(g.writes_operand(loop, it))
}

// step_direction tells how a statement moves the local `name` by a literal: 1 for up, -1
// for down and 0 for anything else.
fn (g &Generator) step_direction(node &flat.Node, name string) int {
	if node.children_count == 0 || !g.names(g.a.child(node, 0), name) { return 0 }
	if node.kind == .postfix {
		return if node.op == .inc { 1 } else { -1 }
	}
	if node.kind in [.assign, .selector_assign] && node.children_count == 2
		&& g.a.child_node(node, 1).kind == .int_literal && g.a.child_node(node, 1).value != '0' {
		if node.op == .plus_assign { return 1 }
		if node.op == .minus_assign { return -1 }
	}
	return 0
}

fn (g &Generator) moves_directly(id flat.NodeId, name string, up bool) bool {
	node := g.a.node(id)
	if node.kind == .expr_stmt && node.children_count == 1 {
		return g.moves_directly(g.a.child(node, 0), name, up)
	}
	return g.step_direction(node, name) == if up { 1 } else { -1 }
}

// moves_back reports whether a statement can write `name` other than by a step in the given
// direction.
fn (g &Generator) moves_back(id flat.NodeId, name string, up bool) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	step := g.step_direction(node, name)
	if step != 0 { return (step > 0) != up }
	if node.kind in [.assign, .selector_assign] && g.a.children_of(node).any(g.names(it, name))
		&& (node.children_count > 2 || g.names(g.a.child(node, 0), name)) {
		return true
	}
	if node.is_mut && g.names(id, name) { return true }
	if node.kind == .prefix && node.op == .amp && g.names(g.a.child(node, 0), name) {
		return true
	}
	return g.a.children_of(node).any(g.moves_back(it, name, up))
}
