module verify

import v.flat

struct MatchArm {
	node  flat.NodeId
	guard string
	body  []flat.NodeId
}

fn (mut g Generator) scalar_match(node &flat.Node, wants_value bool, mut state State) !Value {
	if g.constant_stack.len > 0 {
		return g.failure(node, 'match inside constant initializers is unsupported')
	}
	if g.in_contract || node.is_mut || node.children_count < 2 || node.children_count > 65 {
		return g.failure(node, 'unsupported scalar match (requires at most 64 arms)')
	}
	subject := g.stored_value(g.expression(g.a.child(node, 0), mut state)!)
	if subject.typ != .boolean && !subject.typ.is_integer() {
		return g.failure(node, 'match subject must be an integer or bool')
	}
	mut arms := []MatchArm{}
	children := g.a.children_of(node)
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
		implicit_else := i == children.len - 1 && subject.enum_name != '' && !wants_value
		prove_coverage := subject.typ == .integer && subject.enum_name == ''
		if count <= 0 || count > parts.len || (i == children.len - 1 && !implicit_else && !prove_coverage) {
			return g.failure(branch, 'scalar match requires a final else arm')
		}
		mut guard := 'false'
		for pattern_id in parts[..count] {
			pattern := g.a.node(pattern_id)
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
				node:  children[i]
				guard: 'true'
				body:  []flat.NodeId{}
			}
		}
	}
	return g.match_chain(node, arms, wants_value, mut state)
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
	right := g.match_chain(node, arms[1..], wants_value, mut no)!
	g.merge_states(node, condition, yes, no, mut state)!
	if !wants_value {
		return Value{ typ: .void }
	}
	if left.typ != right.typ || left.typ !in [.integer, .boolean] {
		return g.failure(node, 'match value arms must have the same int or bool type')
	}
	return g.define('(ite ${condition} ${left.term} ${right.term})', left.typ)
}

fn (mut g Generator) match_arm(arm MatchArm, wants_value bool, mut state State) !Value {
	outer_names := state.bindings.keys()
	mut value := Value{ typ: .void }
	if wants_value {
		value = g.value_statements(g.a.node(arm.node), arm.body, mut state)!
		if value.typ !in [.integer, .boolean] {
			return g.failure(g.a.node(arm.node), 'match value must be int or bool')
		}
		value = g.stored_value(value)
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
