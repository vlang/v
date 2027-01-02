module verify

import v.flat

// Counters that are fields of a local struct, such as `s.pos` in `for s.pos < s.text.len`.
// The head of a loop assumes the same about them as about a local, and every iteration
// proves it.

// place_name gives the path of a local or of a field inside one: `i` or `s.pos`.
fn (g &Generator) place_name(id flat.NodeId) ?string {
	node := g.a.node(id)
	if node.kind == .ident && node.children_count == 0 { return node.value }
	if node.kind != .selector || node.children_count != 1 { return none }
	return '${g.place_name(g.a.child(node, 0))?}.${node.value}'
}

// place_value gives the value of a local or of a field that the proof models.
fn (g &Generator) place_value(state State, path string) ?Value {
	if binding := state.bindings[path] { return binding.value }
	owner := (state.bindings[path.all_before('.')] or { return none }).value
	if owner.typ != .record || !path.contains('.') { return none }
	key := path.all_after_first('.')
	term := owner.fields[key] or { return none }
	for leaf in g.record_leaves(owner.record_name, '', 0) {
		if leaf.key == key {
			return Value{
				term:         term
				typ:          leaf.field.typ
				element_type: leaf.field.element_type
			}
		}
	}
	return none
}

// hands_out_owner reports whether a loop can change the field `path` without naming it: it
// writes the struct, passes it on or calls a method of it. `loop_writes` only notes the outer
// field of a write, so a field inside another one, as `p.scanner.pos`, always counts as that.
fn (g &Generator) hands_out_owner(loop ArbitraryLoop, path string) bool {
	if !path.contains('.') { return false }
	mut writes := map[string]bool{}
	for id in loop.body { g.loop_writes(id, mut writes) }
	g.loop_writes(loop.condition, mut writes)
	g.loop_writes(loop.post, mut writes)
	mut owner := path
	for owner.contains('.') {
		owner = owner.all_before_last('.')
		if writes[owner] { return true }
	}
	return false
}

// field_direction gives the relation of a field that a loop only increases, or only
// decreases, to its first value.
fn (g &Generator) field_direction(loop ArbitraryLoop, path string, typ Scalar) ?string {
	if g.counts_up(loop, path, typ) { return 'bvsge' }
	if g.counts_down(loop, path, typ) { return 'bvsle' }
	return none
}

fn (mut g Generator) check_field_counters(node &flat.Node, loop ArbitraryLoop, changes LoopChanges, entry State, backs []State) {
	for name, binding in entry.bindings {
		if binding.value.typ != .record { continue }
		for leaf in g.record_leaves(binding.value.record_name, '', 0) {
			path := '${name}.${leaf.key}'
			if !changes.keys[path] { continue }
			relation := g.field_direction(loop, path, leaf.field.typ) or { continue }
			first := binding.value.fields[leaf.key] or { continue }
			side := if relation == 'bvsge' { 'above' } else { 'below' }
			for back in backs {
				if back.path == 'false' { continue }
				after := g.place_value(back, path) or { continue }
				g.obligation(node, 'the loop keeps `${path}` at or ${side} its first value',
					'(${relation} ${after.term} ${first})', back.path)
			}
		}
	}
}
