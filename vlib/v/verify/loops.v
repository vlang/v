module verify

import v.flat

// Bound translation work as well as the size of emitted verification queries.
// This is an expansion limit, not a bound on the behavior being proved.
const max_range_steps = 64

fn (mut g Generator) range_loop(id flat.NodeId, mut state State) ! {
	node := g.a.node(id)
	// Project parsing uses formatter mode, which preserves inclusive syntax
	// instead of reporting the normal parser error.
	if g.a.formatter_sources[int(id)] == '...' {
		return g.failure(node, 'only exclusive range loops are supported')
	}
	if node.op != .none || node.is_mut || node.value !in ['3', '4'] {
		return g.failure(node, 'only immutable literal range loops are supported')
	}
	header := node.value.int()
	children := g.a.children_of(node)
	if children.len < header || children[1] != flat.empty_node {
		return g.failure(node, 'unsupported range loop header')
	}
	key := g.a.node(children[0])
	if key.kind != .ident || key.is_mut || key.children_count != 0
		|| key.value == '' || key.value in state.bindings {
		return g.failure(node, 'range loop requires a fresh immutable iteration variable')
	}
	mut low_id := children[2]
	mut high_id := flat.empty_node
	if header == 4 {
		high_id = children[3]
	} else {
		range_node := g.a.node(low_id)
		if range_node.kind != .range || range_node.children_count != 2 {
			return g.failure(node, 'only literal range loops are supported')
		}
		low_id = g.a.child(range_node, 0)
		high_id = g.a.child(range_node, 1)
	}
	if int(low_id) < 0 || int(high_id) < 0 || int(low_id) >= g.a.nodes.len
		|| int(high_id) >= g.a.nodes.len {
		return g.failure(node, 'missing range bounds')
	}
	low_node := g.a.node(low_id)
	high_node := g.a.node(high_id)
	if low_node.kind != .int_literal || high_node.kind != .int_literal {
		return g.failure(node, 'range bounds must be integer literal atoms')
	}
	low := g.integer_literal(low_node, false)!
	high := g.integer_literal(high_node, false)!
	// Restrict both C literal types and the implicit increment to an
	// unambiguous signed range on either supported int width.
	if low.literal_integer < 0 || high.literal_integer > 2147483647
		|| high.literal_integer < low.literal_integer {
		return g.failure(node, 'unsupported literal range bounds')
	}
	count := high.literal_integer - low.literal_integer
	cost := if count == 0 { 1 } else { count }
	if cost > i64(g.range_steps_left) {
		return g.failure(node, 'literal range loop expansion budget exceeded')
	}
	g.range_steps_left -= int(cost)
	body := children[header..]
	g.loop_frames << LoopFrame{}
	defer { g.loop_frames.delete_last() }
	if count == 0 {
		// Validate even unreachable bodies, without exporting their effects.
		mut unreachable := State{
			bindings: state.bindings.clone()
			path:     'false'
		}
		g.range_iteration(key, body, low.literal_integer, mut unreachable)!
		return
	}
	for index in low.literal_integer .. high.literal_integer {
		g.range_iteration(key, body, index, mut state)!
	}
}

fn (mut g Generator) range_iteration(key &flat.Node, body []flat.NodeId, index i64, mut state State) ! {
	outer_names := state.bindings.keys()
	if key.value != '_' {
		state.bindings[key.value] = Binding{
			value: Value{
				term: '(_ bv${index} ${g.word_bits})'
				typ:  .integer
			}
		}
	}
	g.statements(body, mut state)!
	// A new scope is entered on every iteration; only outer assignments
	// survive. The path retains assertions and early return guards.
	for name in state.bindings.keys() {
		if name !in outer_names {
			state.bindings.delete(name)
		}
	}
}
