module verify

import v.flat

struct MatchArm {
	node  flat.NodeId
	guard string
	body  []flat.NodeId
	// A sum type arm binds the subject to its variant while the arm runs.
	rebind_name  string
	rebind_value Value
	saved_value  Value
	saved_mut    bool
	// Stands for a subject that no arm of an exhaustive enum match names.
	uncovered bool
}

// The largest number of arms of a `match` that is translated.
const max_match_arms = 512

fn (mut g Generator) scalar_match(node &flat.Node, wants_value bool, mut state State) !Value {
	if g.constant_stack.len > 0 {
		return g.failure(node, 'match inside constant initializers is unsupported')
	}
	if g.in_contract || node.is_mut || node.children_count < 2 || node.children_count > max_match_arms + 1 {
		return g.failure(node, 'unsupported scalar match (requires at most ${max_match_arms} arms)')
	}
	subject_node := g.a.child_node(node, 0)
	if subject_node.kind == .ident && subject_node.children_count == 0 {
		if binding := state.bindings[subject_node.value] {
			if binding.value.typ == .opaque {
				return g.sum_type_match(node, subject_node.value, binding, wants_value, mut state)
			}
		}
	}
	if g.compares_conditions(node) { return g.condition_match(node, 1, wants_value, mut state) }
	subject := g.stored_value(g.expression(g.a.child(node, 0), mut state)!)
	if subject.typ == .text {
		return g.string_match(node, subject, wants_value, mut state)
	}
	children := g.a.children_of(node)
	unmodeled := subject.typ == .opaque && children[1..].all(g.has_constant_patterns(it))
	if subject.typ == .opaque && !unmodeled && !subject.pointer {
		// A field, as `match value.kind`, that V smart-casts in the arms.
		if root := g.address_root(g.a.child(node, 0)) { g.smart_cast_roots[root] = true }
		return g.sum_type_match(node, '', Binding{ value: subject }, wants_value, mut state)
	}
	if subject.typ != .boolean && !subject.typ.is_integer() && !unmodeled {
		return g.failure(node, 'match subject must be an integer or bool')
	}
	mut arms := []MatchArm{}
	for i in 1 .. children.len {
		branch := g.a.node(children[i])
		if branch.kind != .match_branch {
			return g.failure(branch, 'unsupported match arm')
		}
		parts := g.a.children_of(branch)
		if branch.value == 'else' {
			if i != children.len - 1 {
				return g.failure(branch, 'match else arm must be last')
			}
			arms << MatchArm{
				node:  children[i]
				guard: 'true'
				body:  parts
			}
			continue
		}
		count := branch.value.int()
		// A statement match over an enum may list members without `else`. A
		// value outside them, from a cast, runs no arm, as in the C backend.
		prove_coverage := subject.typ == .integer && subject.enum_name == ''
		implicit_else := i == children.len - 1 && !prove_coverage
		if count <= 0 || count > parts.len {
			return g.failure(branch, 'unsupported match arm')
		}
		mut guard := 'false'
		for pattern_id in parts[..count] {
			pattern := g.a.node(pattern_id)
			if unmodeled {
				// Which arm runs for an unmodeled value is not known.
				unknown := g.fresh_scalar(g.source_text(pattern), .boolean)
				guard = g.path_or(guard, unknown.term)
				continue
			}
			if pattern.kind == .range {
				if !subject.typ.is_integer() || subject.enum_name != '' || pattern.children_count != 2
					|| pattern.value !in ['', '...'] {
					return g.failure(pattern, 'expected an inclusive integer match range')
				}
				low := g.match_literal(g.a.child_node(pattern, 0), subject.typ)!
				high := g.match_literal(g.a.child_node(pattern, 1), subject.typ)!
				le := if subject.typ.is_unsigned() { 'bvule' } else { 'bvsle' }
				inside := g.define('(and (${le} ${low.term} ${subject.term}) (${le} ${subject.term} ${high.term}))', .boolean)
				guard = g.path_or(guard, inside.term)
				continue
			}
			if (pattern.kind in [.index, .prefix, .infix] || g.is_wide_literal(pattern_id)
				|| g.exceeds_type(pattern, subject.typ))
				&& subject.typ.is_integer() && subject.enum_name == '' && !g.in_contract
				&& !(pattern.kind == .prefix && g.a.child_node(pattern, 0).kind == .int_literal) {
				// `ids['x']` and the like: whether the arm runs is not known.
				if g.can_change(pattern_id) {
					return g.failure(pattern, 'match pattern must be an integer literal atom')
				}
				if pattern.kind != .int_literal { g.forget_value(pattern_id, mut state)! }
				guard = g.path_or(guard, g.fresh_scalar(g.source_text(pattern), .boolean).term)
				continue
			}
			if pattern.kind in [.ident, .selector, .cast_expr] && subject.typ.is_integer()
				&& subject.enum_name == '' {
				// A constant, as `fc_read_coils`, or a cast such as `u8(34)`.
				if g.can_change(pattern_id) && !g.is_c_flags(pattern_id, state) {
					return g.failure(pattern, 'match pattern must be an integer literal atom')
				}
				constant := g.expression(pattern_id, mut state)!
				if !constant.typ.is_integer() && constant.typ != .opaque {
					return g.failure(pattern, 'match pattern must be an integer literal atom')
				}
				equal := if constant.typ == .opaque || constant.typ != subject.typ
					&& !(constant.is_literal || constant.typ.is_unsigned() == subject.typ.is_unsigned()) {
					g.fresh_scalar(g.source_text(pattern), .boolean)
				} else {
					g.binary(pattern, .eq, subject, constant, mut state)!
				}
				guard = g.path_or(guard, equal.term)
				continue
			}
			if subject.typ == .boolean && pattern.kind != .bool_literal && !g.contains_call(pattern_id)
				&& !g.can_panic(pattern_id) {
				// `match true { a < b { ... } }`
				before := g.order_mark(true, state)
				condition := g.known_condition(pattern, g.expression(pattern_id, mut state)!)
				effects := g.effects_since(before, state)
				if condition.typ != .boolean || effects.memory || effects.changed.len > 0 {
					return g.failure(pattern, 'match pattern must be a literal of the subject type')
				}
				guard = g.path_or(guard, g.define('(= ${subject.term} ${condition.term})', .boolean).term)
				continue
			}
			value := if pattern.kind == .enum_val {
				g.enum_member(pattern, subject.enum_name)!
			} else if pattern.kind == .selector && pattern.children_count == 1
				&& g.a.child_node(pattern, 0).kind == .ident
				&& g.enum_key(pattern, g.a.child_node(pattern, 0).value) == subject.enum_name
				&& subject.enum_name != '' {
				g.enum_member(pattern, subject.enum_name)!
			} else {
				g.match_literal(pattern, subject.typ)!
			}
			if value.typ == .opaque {
				// A member of an enum that is not modeled.
				unknown := g.fresh_scalar(g.source_text(pattern), .boolean)
				guard = g.path_or(guard, unknown.term)
				continue
			}
			equal := g.define('(= ${subject.term} ${value.term})', .boolean)
			guard = g.path_or(guard, equal.term)
		}
		arms << MatchArm{
			node:  children[i]
			guard: guard
			body:  parts[count..]
		}
		if implicit_else {
			arms << MatchArm{
				node:      children[i]
				guard:     'true'
				body:      []flat.NodeId{}
				uncovered: wants_value
			}
		}
	}
	return g.match_chain(node, arms, wants_value, mut state)
}

// has_constant_patterns reports whether the patterns of a match arm are literals or
// enum members, which are compared without running code. Other patterns, such as
// types, give the subject another type in the arm.
fn (g &Generator) has_constant_patterns(id flat.NodeId) bool {
	branch := g.a.node(id)
	if branch.kind != .match_branch { return false }
	if branch.value == 'else' { return true }
	parts := g.a.children_of(branch)
	count := branch.value.int()
	if count <= 0 || count > parts.len { return false }
	return parts[..count].all(g.a.node(it).kind in [.enum_val, .int_literal, .string_literal,
		.char_literal, .bool_literal] || g.is_constant_pattern(it))
}

// is_constant_pattern reports whether a pattern names a constant.
fn (g &Generator) is_constant_pattern(id flat.NodeId) bool {
	node := g.a.node(id)
	if node.kind == .selector && node.children_count == 1
		&& g.a.child_node(node, 0).kind == .ident && g.a.child_node(node, 0).value == 'C' {
		return true
	}
	if node.kind != .ident || node.children_count != 0 { return false }
	return node.value in g.module_constants[g.modules[g.node_source_file(node)]]
}

// exceeds_type reports whether a pattern is a literal above the values of the subject, as
// `0xfeff` for a `u8`, which V accepts.
fn (g &Generator) exceeds_type(pattern &flat.Node, typ Scalar) bool {
	if pattern.kind != .int_literal || !typ.is_integer() { return false }
	literal := g.integer_literal(pattern, false) or { return false }
	return u64(literal.literal_integer) > g.maximum(typ)
}

fn (g &Generator) match_literal(node &flat.Node, typ Scalar) !Value {
	if typ == .boolean && node.kind == .bool_literal && node.value in ['true', 'false'] {
		return Value{
			term: node.value
			typ:  .boolean
		}
	}
	if !typ.is_integer() {
		return g.failure(node, 'match pattern must be a literal of the subject type')
	}
	value := if node.kind == .char_literal {
		g.rune_literal(node)!
	} else if node.kind == .int_literal {
		g.integer_literal(node, false)!
	} else if node.kind == .prefix && node.op == .minus && node.children_count == 1
		&& g.a.child_node(node, 0).kind == .int_literal {
		g.integer_literal(g.a.child_node(node, 0), true)!
	} else {
		return g.failure(node, 'match pattern must be an integer literal atom')
	}
	if value.literal_integer < -2147483647 || value.literal_integer > 2147483647 {
		return g.failure(node, 'match literal is outside the supported signed range')
	}
	return g.coerce(node, value, typ, false)
}

fn (mut g Generator) match_chain(node &flat.Node, arms []MatchArm, wants_value bool, mut state State) !Value {
	if arms.len == 1 {
		// Without an explicit else, prove the remaining path reaches the last
		// pattern before using its result or effects.
		if arms[0].guard != 'true' {
			g.safety(node, 'match covers every reachable value', arms[0].guard, mut state)
			state.path = g.path_and(state.path, arms[0].guard)
		}
		return g.match_arm(arms[0], wants_value, mut state)
	}
	condition := arms[0].guard
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, condition)
	}
	mut no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(condition))
	}
	left := g.match_arm(arms[0], wants_value, mut yes)!
	right := if arms.len == 2 && arms[1].uncovered {
		// A value outside the members, from a cast, gives any value.
		g.any_value_like(node, left)!
	} else {
		g.match_chain(node, arms[1..], wants_value, mut no)!
	}
	if !wants_value {
		g.merge_states(node, condition, yes, no, mut state)!
		return Value{ typ: .void }
	}
	return g.join_branches(node, condition, left, right, yes, no, mut state)
}

// any_value_like returns an unknown value of the type of another one.
fn (mut g Generator) any_value_like(node &flat.Node, value Value) !Value {
	if value.slots.len > 0 {
		mut slots := []Value{cap: value.slots.len}
		for slot in value.slots { slots << g.any_value_like(node, slot)! }
		return Value{ typ: .opaque, slots: slots }
	}
	if value.typ == .text { return g.fresh_text(g.source_text(node)) }
	if value.typ == .record && value.interface_name == '' {
		return g.symbolic_record(value.record_name, g.source_text(node))
	}
	if value.typ.is_integer() || value.typ.is_float() || value.typ == .boolean {
		return Value{
			...g.fresh_scalar(g.source_text(node), value.typ)
			enum_name:  value.enum_name
			alias_name: value.alias_name
		}
	}
	return Value{ typ: .opaque }
}

fn (mut g Generator) match_arm(arm MatchArm, wants_value bool, mut state State) !Value {
	outer_names := state.bindings.keys()
	if arm.rebind_name != '' {
		state.bindings[arm.rebind_name] = Binding{
			value: arm.rebind_value
		}
		g.jump_scopes << JumpScope{
			name:  arm.rebind_name
			outer: Binding{
				value:  arm.saved_value
				is_mut: arm.saved_mut
			}
			loops: g.loop_frames.len
		}
	}
	defer {
		if arm.rebind_name != '' {
			g.jump_scopes.delete_last()
			state.bindings[arm.rebind_name] = Binding{
				value:  arm.saved_value
				is_mut: arm.saved_mut
			}
		}
	}
	mut value := Value{ typ: .void }
	if wants_value {
		value = g.value_statements(g.a.node(arm.node), arm.body, mut state)!
		// A loop consumes the array directly, so join its arms like an if expression.
		mut keep_array := value.typ == .array && arm.node in g.loop_match_arms
		if value.typ == .array && !keep_array && value.interface_name == '' && !g.in_contract
			&& g.constant_stack.len == 0 {
			g.escape_value(value, state)
			// The outer length is modeled even though individual rows are opaque.
			keep_array = g.is_dynamic_row_array(value)
			if !keep_array {
				value = Value{
					typ:       .opaque
					type_name: value.type_name
				}
			}
		}
		leaves := value.typ == .void && state.path == 'false'
		if !leaves && ((value.typ == .array && !keep_array)
			|| value.typ in [.dictionary, .channel, .worker, .reference, .void]
			|| value.interface_name != '') {
			return g.failure(g.a.node(arm.node), 'match arms must give a scalar, a string or a struct')
		}
		if value.typ.is_integer() && !value.is_literal { value = g.stored_value(value) }
	} else {
		g.statements(arm.body, mut state)!
	}
	for name in state.bindings.keys() {
		if name !in outer_names {
			state.bindings.delete(name)
		}
	}
	return value
}

// sum_type_match translates `match x { A { ... } B { ... } else { ... } }` for
// an immutable local `x` of an unmodeled type, such as a sum type. Which arm
// runs is unknown; V checks that the arms cover every variant. In an arm of
// one type, V smart-casts `x` to that variant: a builtin scalar or string is a
// fresh value of it, any other variant an unmodeled value of its type.
fn (mut g Generator) sum_type_match(node &flat.Node, name string, binding Binding, wants_value bool, mut state State) !Value {
	children := g.a.children_of(node)
	// V only smart-casts a mutable variable below `match mut x`.
	casts := name != '' && (!binding.is_mut || g.a.child_node(node, 0).is_mut)
	selector := g.fresh_scalar('arm of ${g.source_text(node)}', .integer)
	file, _ := g.node_source(node)
	mut arms := []MatchArm{}
	for i in 1 .. children.len {
		branch := g.a.node(children[i])
		if branch.kind != .match_branch {
			return g.failure(branch, 'unsupported match arm')
		}
		parts := g.a.children_of(branch)
		guard := '(= ${selector.term} (_ bv${i} ${g.word_bits}))'
		if branch.value == 'else' {
			if i != children.len - 1 {
				return g.failure(branch, 'match else arm must be last')
			}
			arms << MatchArm{
				node:  children[i]
				guard: 'true'
				body:  parts
			}
			continue
		}
		count := branch.value.int()
		if count <= 0 || count > parts.len {
			return g.failure(branch, 'unsupported match arm')
		}
		last := i == children.len - 1
		members := parts[..count].any(!g.is_type_pattern(it))
		mut arm := MatchArm{
			node:  children[i]
			// V checked that the arms cover every variant, but a cast can give an enum
			// a value without a member.
			guard: if last && !members { 'true' } else { guard }
			body:  parts[count..]
		}
		// A `.member` of an unmodeled enum does not change the subject's type.
		if casts && count == 1 && g.is_type_pattern(parts[0]) {
			text := g.type_pattern_text(g.a.node(parts[0])) or {
				return g.failure(branch, 'unsupported match type pattern')
			}
			variant := if text == 'string' {
				g.fresh_text(name)
			} else if text in builtin_type_names && text != 'rune' {
				g.fresh_scalar(name, g.scalar(g.a.node(parts[0]), text)!)
			} else {
				Value{
					typ:       .opaque
					type_name: g.type_name_in(g.modules[file], text)
					pointer:   is_pointer_type(text)
					pointee:   scalar_pointee(text)
				}
			}
			arm = MatchArm{
				...arm
				rebind_name:  name
				rebind_value: variant
				saved_value:  binding.value
				saved_mut:    binding.is_mut
			}
		}
		arms << arm
		if last && members {
			arms << MatchArm{
				node:      children[i]
				guard:     'true'
				body:      []flat.NodeId{}
				uncovered: wants_value
			}
		}
	}
	if arms.len == 0 { return g.failure(node, 'match has no arms') }
	return g.match_chain(node, arms, wants_value, mut state)
}

// is_type_pattern reports whether a match pattern names a type. Members of an enum, as
// `Color.red` or `ui.Color.red`, and constants start with a lowercase letter.
fn (g &Generator) is_type_pattern(id flat.NodeId) bool {
	node := g.a.node(id)
	if node.kind in [.enum_val, .int_literal, .string_literal, .char_literal, .bool_literal,
		.float_literal, .range] {
		return false
	}
	text := (g.type_pattern_text(node) or { return false }).trim_left('&?!')
	last := text.all_before('[').all_after_last('.')
	// `Kind.bool` is a member with the name of a type.
	plain := !text.contains('.')
		&& (last in builtin_type_names || last in ['voidptr', 'byteptr', 'charptr'])
	return plain || last == '' || last[0].is_capital() || text.starts_with('[') || text.starts_with('map[')
		|| text.starts_with('fn')
}

// type_pattern_text spells a match type pattern, as `int`, `Pt` or `json2.Null`.
fn (g &Generator) type_pattern_text(node &flat.Node) ?string {
	if node.kind == .ident && node.children_count == 0 && node.value_text() != '' {
		return node.value_text()
	}
	if node.kind == .selector && node.children_count == 1 {
		owner := g.a.child_node(node, 0)
		if owner.kind == .ident && owner.children_count == 0 && owner.value_text() != '' {
			return '${owner.value_text()}.${node.value_text()}'
		}
	}
	if node.kind in [.array_init, .map_init] && node.children_count == 0 {
		text := if node.typ_text() != '' { node.typ_text() } else { node.value_text() }
		if text.starts_with('[]') || text.starts_with('map[') { return text }
	}
	return none
}

// string_match translates `match s { 'a', 'b' { ... } else { ... } }`. Each
// pattern is a string literal, whose known length makes the comparison exact.
fn (mut g Generator) string_match(node &flat.Node, subject Value, wants_value bool, mut state State) !Value {
	children := g.a.children_of(node)
	mut arms := []MatchArm{}
	for i in 1 .. children.len {
		branch := g.a.node(children[i])
		if branch.kind != .match_branch {
			return g.failure(branch, 'unsupported match arm')
		}
		parts := g.a.children_of(branch)
		if branch.value == 'else' {
			if i != children.len - 1 {
				return g.failure(branch, 'match else arm must be last')
			}
			arms << MatchArm{
				node:  children[i]
				guard: 'true'
				body:  parts
			}
			continue
		}
		count := branch.value.int()
		if count <= 0 || count > parts.len || i == children.len - 1 {
			return g.failure(branch, 'a string match requires a final else arm')
		}
		mut guard := 'false'
		for pattern_id in parts[..count] {
			pattern := g.a.node(pattern_id)
			if pattern.kind != .string_literal && (g.in_contract || g.can_change(pattern_id)) {
				return g.failure(pattern, 'string match patterns must be string literals')
			}
			literal := if pattern.kind == .string_literal {
				g.string_literal(pattern)!
			} else {
				g.forgotten_value(pattern_id, mut state)!
			}
			if literal.typ == .opaque {
				unknown := g.fresh_scalar(g.source_text(pattern), .boolean)
				guard = g.path_or(guard, unknown.term)
				continue
			}
			if literal.typ != .text {
				return g.failure(pattern, 'string match patterns must be strings')
			}
			equal := g.string_operation(pattern, .eq, subject, literal, mut state)!
			guard = g.path_or(guard, equal.term)
		}
		arms << MatchArm{
			node:  children[i]
			guard: guard
			body:  parts[count..]
		}
	}
	if arms.len == 0 { return g.failure(node, 'match has no arms') }
	return g.match_chain(node, arms, wants_value, mut state)
}

// compares_conditions reports whether a match is one over `true` with conditions as
// its patterns, as `match true { a < b { ... } else { ... } }`.
fn (g &Generator) compares_conditions(node &flat.Node) bool {
	subject := g.a.child_node(node, 0)
	if subject.kind != .bool_literal || subject.value != 'true' || g.in_contract { return false }
	arms := g.a.children_of(node)[1..]
	for index, id in arms {
		branch := g.a.node(id)
		if branch.kind != .match_branch || (branch.value == 'else') != (index == arms.len - 1) {
			return false
		}
		if branch.value != 'else' && (branch.value != '1' || branch.children_count == 0) {
			return false
		}
	}
	return true
}

// condition_match translates such a match like a chain of `if` and `else if`: V
// evaluates a condition only when no earlier one holds.
fn (mut g Generator) condition_match(node &flat.Node, index int, wants_value bool, mut state State) !Value {
	id := g.a.child(node, index)
	branch := g.a.node(id)
	parts := g.a.children_of(branch)
	if branch.value == 'else' {
		return g.match_arm(MatchArm{ node: id, body: parts }, wants_value, mut state)
	}
	pattern := g.a.node(parts[0])
	condition := g.known_condition(pattern, g.expression(parts[0], mut state)!)
	if condition.typ != .boolean {
		return g.failure(pattern, 'match pattern must be a literal of the subject type')
	}
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, condition.term)
	}
	mut no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(condition.term))
	}
	left := g.match_arm(MatchArm{ node: id, body: parts[1..] }, wants_value, mut yes)!
	right := g.condition_match(node, index + 1, wants_value, mut no)!
	if !wants_value {
		g.merge_states(node, condition.term, yes, no, mut state)!
		return Value{ typ: .void }
	}
	return g.join_branches(node, condition.term, left, right, yes, no, mut state)
}
