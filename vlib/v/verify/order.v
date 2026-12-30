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
	if node.kind in [.assign, .index_assign, .selector_assign, .postfix, .asm_stmt, .spawn_expr,
		.lock_expr, .sql_expr]
		|| (is_append(node) && !g.is_plain_number(g.a.child(node, 0))) {
		return true
	}
	// Other threads run while the program waits for a value.
	if node.kind == .prefix && node.op == .arrow { return true }
	// An operator overload is a call. The operand types are not known here, so
	// every operator that some type of the program overloads can be one.
	if node.kind == .index && node.value == '' && g.overloads['[]'] { return true }
	if node.kind == .in_expr && g.overloads['=='] { return true }
	if node.kind == .infix && g.overloads.len > 0 {
		symbol := operator_symbol(node.op)
		if symbol != '' && g.overloads[symbol]
			&& !g.a.children_of(node).all(g.is_plain_number(it)) {
			return true
		}
	}
	return g.a.children_of(node).any(g.can_change(it))
}

// is_plain_number reports whether an operand is a number of a builtin type, whose
// operators nothing overloads.
fn (g &Generator) is_plain_number(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return match node.kind {
		.int_literal, .float_literal, .sizeof_expr { true }
		.selector { node.value in ['len', 'cap'] && !g.redefines_length }
		.cast_expr { scalar_cast_name(node.value_text()) }
		.paren, .prefix, .infix {
			node.children_count > 0 && g.a.children_of(node).all(g.is_plain_number(it))
		}
		else { false }
	}
}

// is_known_number reports whether an operand is a number of a builtin type, also one that
// a local holds.
fn (g &Generator) is_known_number(id flat.NodeId, state State) bool {
	if g.is_plain_number(id) { return true }
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return match node.kind {
		.ident {
			node.children_count == 0 && node.value in state.bindings
				&& (state.bindings[node.value].value.typ.is_integer()
					|| state.bindings[node.value].value.typ.is_float())
				&& state.bindings[node.value].value.enum_name == ''
		}
		.index {
			node.children_count == 2 && node.value == '' && node.op == .none && !g.overloads['[]']
				&& g.a.child_node(node, 0).kind == .ident
				&& g.a.child_node(node, 0).value in state.bindings
				&& state.bindings[g.a.child_node(node, 0).value].value.typ == .array
				&& state.bindings[g.a.child_node(node, 0).value].value.element_type.is_integer()
				&& g.is_known_number(g.a.child(node, 1), state)
		}
		.paren, .prefix, .infix {
			node.op != .arrow && node.children_count > 0 && !g.numbers_overload(node.op)
				&& g.a.children_of(node).all(g.is_known_number(it, state))
		}
		else {
			false
		}
	}
}

// numbers_overload reports whether an alias, which can be one of a number, overloads `op`.
fn (g &Generator) numbers_overload(op flat.Op) bool {
	symbol := operator_symbol(op)
	if symbol == '' || !g.overloads[symbol] { return false }
	return g.signatures.keys().any(it.ends_with('.${symbol}')
		&& it.all_before_last('.') in g.aliases)
}

// An unrelated overload can make can_change flag integer arithmetic.
// A numeric operand can still contain a call, as in load().len + 1.
fn (g &Generator) is_stable_operand(id flat.NodeId, state State) bool {
	if !g.can_change(id) { return true }
	node := g.a.node(id)
	return node.kind in [.infix, .paren] && g.is_known_number(id, state)
		&& g.a.children_of(node).all(g.is_stable_operand(it, state))
}

// is_steady_place reports whether evaluating the place `s.rows[i + 1]` runs no code. The
// types of the locals tell that its operators are the builtin ones.
fn (g &Generator) is_steady_place(id flat.NodeId, state State) bool {
	if !g.can_change(id) || g.is_known_number(id, state) { return true }
	node := g.a.node(id)
	if node.kind == .index && node.value == '' && g.overloads['[]'] { return false }
	return node.kind in [.index, .selector, .paren] && node.children_count > 0
		&& g.a.children_of(node).all(g.is_steady_place(it, state))
}

// OrderMark records the locals and the unseen effects at one point.
struct OrderMark {
	bindings map[string]Binding
	effects  int
	// What was known at this point, as the path condition.
	path string
	// The number of goals so far.
	goals int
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
		goals:    g.obligations.len
	}
}

// OperandGoals are the goals recorded while one operand was evaluated, between the
// marks `before` and `after`. `start` is the mark before every operand.
struct OperandGoals {
	start  OrderMark
	before OrderMark
	after  OrderMark
}

// checked_operand reports whether an operand has goals that depend on what `effects`
// changed. They hold only for the values it read: `needs(p.x)` has the precondition
// of `needs` for the value `p.x` had then. A goal about a number that is not known
// is one for every value, and `n / 2` does not read what a call does to `p`.
fn (g &Generator) checked_operand(id flat.NodeId, goals OperandGoals, effects OrderEffects, state State) bool {
	for goal in g.obligations[goals.before.goals..goals.after.goals] {
		// Under other facts, such as the condition of a branch, a goal depends on them.
		if goal.safety_path == '' || goal.safety_path != goals.start.path { return true }
		if !goal.for_all && !g.is_independent_goal(id, goal.safety_node, effects, state) {
			return true
		}
	}
	return false
}

// is_independent_goal reports whether `goal` is an expression inside an operand
// that reads locals of the caller only, and nothing in `effects`.
fn (g &Generator) is_independent_goal(id flat.NodeId, goal voidptr, effects OrderEffects, state State) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if voidptr(node) == goal {
		return g.reads_only_locals(id, state) && !g.reads_inside(id, effects, state)
	}
	return g.a.children_of(node).any(g.is_independent_goal(it, goal, effects, state))
}

// reads_only_locals reports whether every name in an expression without calls and
// branches is a local, not `it` or a name that the expression itself declares.
fn (g &Generator) reads_only_locals(id flat.NodeId, state State) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return match node.kind {
		.int_literal { true }
		.ident { node.children_count == 0 && node.value in state.bindings }
		.selector, .paren, .infix, .prefix, .index, .cast_expr {
			g.a.children_of(node).all(g.reads_only_locals(it, state))
		}
		else { false }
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
		.call {
			if node.children_count == 1 {
				callee := g.a.child_node(node, 0)
				if callee.kind == .selector && callee.value in ['first', 'last', 'pop', 'pop_left'] {
					return true
				}
			}
		}
		.ident, .selector, .paren, .int_literal, .bool_literal, .string_literal,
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
fn (mut g Generator) settle_operand(id flat.NodeId, value Value, goals OperandGoals, effects OrderEffects, state State) !Value {
	checked := g.checked_operand(id, goals, effects, state)
		&& !(g.reads_changed(id, effects, state) && g.recheck_operand(id, goals, state))
	return g.settle_value(id, value, checked, effects, state)!
}

// recheck_operand repeats the goals of an operand for the values it can read once
// other operands changed them: each of those can be any value. It reports whether
// the goals so far and these cover every order. A goal of the code that receives the
// operand, such as a range of a parameter, is not repeated.
fn (mut g Generator) recheck_operand(id flat.NodeId, goals OperandGoals, state State) bool {
	if g.in_contract || g.constant_stack.len > 0 { return false }
	// An operand with calls runs once more, which must neither leave the function nor
	// a loop a second time. Operands nest, and so do their repetitions.
	repeats_calls := g.can_change(id)
	if repeats_calls && (g.rechecks >= 2 || g.can_leave(id)) { return false }
	first_goals := g.obligations[goals.before.goals..goals.after.goals].clone()
	if !repeats_calls {
		for goal in first_goals {
			if goal.safety_path == '' || !g.contains_node(id, goal.safety_node) { return false }
		}
	}
	mut after := State{
		bindings: state.bindings.clone()
		path:     goals.start.path
	}
	for name, _ in g.effects_since(goals.start, state).changed {
		binding := after.bindings[name]
		if binding.value.typ !in [.record, .array, .text] && !binding.value.typ.is_scalar()
			&& !binding.value.typ.is_float() {
			return false
		}
		after.bindings[name] = Binding{
			...binding
			value: g.havoc_value(name, binding.value, mut after)
		}
	}
	g.memory_write()
	return g.repeat_goals(id, if repeats_calls { first_goals } else { []&Obligation{} }, mut after)
}

// repeat_goals evaluates an operand again in another state, for its goals only. Each
// of the goals in `first` has to come up again: others belong to the receiver.
fn (mut g Generator) repeat_goals(id flat.NodeId, first []&Obligation, mut after State) bool {
	count := g.obligations.len
	effects := g.memory_effects
	present := g.abstract_present
	unseen := g.current_calls_unseen
	g.rechecks++
	defer {
		g.rechecks--
		g.memory_effects = effects
		g.abstract_present = present
		g.current_calls_unseen = unseen
	}
	g.forgotten_value(id, mut after) or {
		g.obligations = g.obligations[..count].clone()
		return false
	}
	mut repeated := map[string]bool{}
	for goal in g.obligations[count..] { repeated[goal_key(goal)] = true }
	if first.any(!repeated[goal_key(it)]) {
		g.obligations = g.obligations[..count].clone()
		return false
	}
	return true
}

fn goal_key(goal &Obligation) string {
	return '${goal.kind} ${goal.file}:${goal.line}:${goal.column} ${goal.description}'
}

// can_leave reports whether evaluating an expression can leave the function or a loop
// around it, or starts a thread.
fn (g &Generator) can_leave(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.break_stmt, .continue_stmt, .return_stmt, .or_expr, .spawn_expr, .fn_literal] {
		return true
	}
	return g.a.children_of(node).any(g.can_leave(it))
}

// contains_node reports whether `goal` is an expression inside another one.
fn (g &Generator) contains_node(id flat.NodeId, goal voidptr) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return voidptr(node) == goal || g.a.children_of(node).any(g.contains_node(it, goal))
}

// settle_value is `settle_operand` for a value whose goals the caller knows: `checked`
// tells whether they depend on what `effects` changed.
fn (mut g Generator) settle_value(id flat.NodeId, value Value, checked bool, effects OrderEffects, state State) !Value {
	if (effects.changed.len == 0 && !effects.memory) || !g.reads_changed(id, effects, state) {
		return value
	}
	node := g.a.node(id)
	if checked && !(value.typ == .text && g.is_plain_concatenation(id)) {
		g.order_goal(node, state)!
	}
	// Nothing about an unmodeled value is known.
	if value.typ in [.opaque, .void] { return value }
	if current := g.reread_sequence(id, value, state) { return current }
	// The length goal of a concatenation is repeated by the next one.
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
	if value.typ == .record && value.interface_name == '' && value.record_name !in g.interfaces
		&& !g.has_invariant(value.record_name) {
		return g.symbolic_record(value.record_name, g.source_text(node))
	}
	g.order_goal(node, state)!
	return value
}

const order_message = 'the value depends on the evaluation order of a call that changes it'

// order_goal records that an expression has to give the same value in every evaluation
// order. Nothing proves it: the caller found that a call changes what the expression
// reads, and the C compiler chooses which of them runs first. As after any other goal
// that fails, the code that follows is checked as if it held.
fn (mut g Generator) order_goal(node &flat.Node, state State) ! {
	if g.in_contract || g.constant_stack.len > 0 || g.assume_safety {
		return g.failure(node, order_message)
	}
	holds := g.fresh_scalar('the evaluation order of ${g.source_text(node)}', .boolean)
	g.obligation(node, 'value does not depend on the evaluation order: ${g.source_text(node)}',
		holds.term, state.path)
	g.obligations[g.obligations.len - 1].safety_path = state.path
	g.obligations[g.obligations.len - 1].safety_node = voidptr(node)
	g.obligations[g.obligations.len - 1].for_all = true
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

// check_order records a goal that fails for an expression, already evaluated, that
// reads something a later operand changed.
fn (mut g Generator) check_order(id flat.NodeId, effects OrderEffects, state State) ! {
	if (effects.changed.len > 0 || effects.memory) && g.reads_changed(id, effects, state) {
		g.order_goal(g.a.node(id), state)!
	}
}

// check_operand_order checks the operands of one expression when one of them reads
// what another one changes. `marks` has the state before the first operand and
// after each one; operands without a mark cannot change anything.
fn (mut g Generator) check_operand_order(operands []flat.NodeId, marks []OrderMark, state State) ! {
	for changer in 0 .. marks.len - 1 {
		effects := g.order_effects(marks[changer], marks[changer + 1])
		if effects.changed.len == 0 && !effects.memory { continue }
		for index, id in operands {
			if index != changer { g.check_order(id, effects, state)! }
		}
	}
}

// check_operand_goals is `check_operand_order` for operands whose values are not
// used: only an operand with goals of its own must not read what another one
// changes.
fn (mut g Generator) check_operand_goals(operands []flat.NodeId, marks []OrderMark, state State) ! {
	for changer in 0 .. marks.len - 1 {
		effects := g.order_effects(marks[changer], marks[changer + 1])
		if effects.changed.len == 0 && !effects.memory { continue }
		for index, id in operands {
			if index == changer { continue }
			if index + 1 >= marks.len {
				g.check_order(id, effects, state)!
				continue
			}
			goals := OperandGoals{marks[0], marks[index], marks[index + 1]}
			if g.checked_operand(id, goals, effects, state) && g.reads_changed(id, effects, state)
				&& !g.recheck_operand(id, goals, state) {
				g.check_order(id, effects, state)!
			}
		}
	}
}

// settle_operands returns the values of operands whatever the order in which they
// run.
fn (mut g Generator) settle_operands(operands []flat.NodeId, values []Value, marks []OrderMark, state State) ![]Value {
	mut settled := values.clone()
	for changer in 0 .. marks.len - 1 {
		effects := g.order_effects(marks[changer], marks[changer + 1])
		if effects.changed.len == 0 && !effects.memory { continue }
		for index, id in operands {
			if index == changer { continue }
			settled[index] = g.settle_operand(id, settled[index], OperandGoals{marks[0], marks[index], marks[index + 1]}, effects, state)!
		}
	}
	return settled
}

// writes_fields_in_order reports whether a struct literal lists its fields in
// the order of their declaration, in which every C compiler evaluates them. V builds
// the arrays and maps in them first.
fn (g &Generator) writes_fields_in_order(record string, names []string, fields []flat.NodeId) bool {
	if fields.any(g.builds_container(it)) { return false }
	decl_id := g.struct_nodes[record] or { return false }
	mut next := 0
	for field_id in g.a.children_of(g.a.node(decl_id)) {
		field := g.a.node(field_id)
		if field.kind == .field_decl && next < names.len && field.value == names[next] { next++ }
	}
	return next == names.len
}

// builds_container reports whether V evaluates a part of an expression in a statement
// before it: an array or map literal, or a method that runs code for every element.
fn (g &Generator) builds_container(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.array_literal, .array_init, .map_init] { return true }
	if node.kind == .call && node.children_count > 0 {
		callee := g.a.child_node(node, 0)
		if callee.kind == .selector
			&& callee.value in ['map', 'filter', 'any', 'all', 'count', 'sorted', 'sort'] {
			return true
		}
	}
	return g.a.children_of(node).any(g.builds_container(it))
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

// join_operands assumes what the operands established, once all of them ran. A fact
// about a value that another operand changes holds in one order only: after
// `check(p.x) + bump(mut p)`, nothing is known about what `check` accepted.
fn (mut g Generator) join_operands(operands []flat.NodeId, marks []OrderMark, mut state State) {
	mut path := ''
	for index in 0 .. marks.len - 1 {
		if marks[index + 1].path == marks[0].path
			|| (index < operands.len && g.is_changed_operand(operands[index], index, marks, state)) {
			continue
		}
		path = if path == '' {
			marks[index + 1].path
		} else {
			g.path_and(path, marks[index + 1].path)
		}
	}
	state.path = if path == '' { marks[0].path } else { path }
}

// is_changed_operand reports whether operand `index` reads what another one changes.
fn (g &Generator) is_changed_operand(id flat.NodeId, index int, marks []OrderMark, state State) bool {
	for changer in 0 .. marks.len - 1 {
		if changer == index { continue }
		effects := g.order_effects(marks[changer], marks[changer + 1])
		if (effects.changed.len > 0 || effects.memory) && g.reads_changed(id, effects, state) {
			return true
		}
	}
	return false
}

// recheck_before checks the goals of an operand that is evaluated later also in the
// state `before` the operand that has `effects`.
fn (mut g Generator) recheck_before(id flat.NodeId, before OrderMark, effects OrderEffects, state State) bool {
	if g.in_contract || g.constant_stack.len > 0 || g.rechecks >= 2 || g.can_leave(id)
		|| !g.reads_changed(id, effects, state) {
		return false
	}
	mut earlier := State{
		bindings: before.bindings.clone()
		path:     before.path
	}
	g.memory_epoch++
	repeated := g.repeat_goals(id, [], mut earlier)
	g.memory_epoch++
	return repeated
}
