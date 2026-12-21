module verify

import v.flat

struct WriteFrame {
mut:
	paths     []string
	snapshots []flat.NodeId
	checks    []flat.NodeId
}

fn (g &Generator) write_path(id flat.NodeId) !string {
	node := g.a.node(id)
	if node.kind == .ident { return node.value }
	if node.kind == .selector && node.children_count == 1 {
		return g.write_path(g.a.child(node, 0))! + '.' + node.value
	}
	return g.failure(node, 'unsupported write frame target')
}

// Only the parser-generated entry snapshots and postcondition defer form a
// summary. An ordinary user defer or assertion cannot become a caller assumption.
fn (g &Generator) collect_frame_checks(body []flat.NodeId, mut frame WriteFrame) {
	for i, id in body {
		node := g.a.node(id)
		if node.kind == .decl_assign && node.children_count == 2 { continue }
		if node.kind != .defer_stmt || node.children_count != 1 { return }
		block := g.a.child_node(node, 0)
		if block.value != flat.fn_contract_runtime_marker { return }
		frame.snapshots = body[..i].clone()
		frame.checks = g.a.children_of(block).clone()
		return
	}
}

fn (frame &WriteFrame) allows(path string) bool {
	return frame.paths.any(path == it || path.starts_with(it + '.'))
}

// Check preservation on each normal exit before exposing it to callers.
fn (mut g Generator) check_frame_exit(node &flat.Node, frame WriteFrame, param Parameter, updated Value, path string) {
	before := g.entry_bindings[param.name].value
	for leaf in g.record_leaves(param.record_name, '', 0) {
		key := param.name + '.' + leaf.key
		if !leaf.field.typ.is_scalar() || frame.allows(key) { continue }
		old_term := before.fields[leaf.key]
		new_term := updated.fields[leaf.key]
		if old_term != new_term {
			g.obligation(node, 'preserves ${key} outside modifies', '(= ${old_term} ${new_term})', path)
		}
	}
}

fn (mut g Generator) apply_write_frame(function Function, targets []string, mut contract State, mut state State) ! {
	for id in function.frame.snapshots {
		decl := g.a.node(id)
		name := g.a.child_node(decl, 0).value
		value := g.expression(g.a.child(decl, 1), mut contract)!
		if !value.typ.is_scalar() && !value.typ.is_float() {
			return g.failure(decl, 'old requires a scalar snapshot at a mutable call')
		}
		contract.bindings[name] = Binding{ value: value }
	}
	mut index := 0
	for param in function.parameters {
		if !param.is_mut { continue }
		name := targets[index]
		index++
		before := state.bindings[name].value
		updated := if param.typ == .record {
			mut fields := map[string]string{}
			for leaf in g.record_leaves(param.record_name, '', 0) {
				if leaf.field.typ.is_scalar() && !function.frame.allows(param.name + '.' + leaf.key) {
					fields[leaf.key] = before.fields[leaf.key]
				} else {
					g.store_fresh_leaf(mut fields, leaf, '${name} after call.${leaf.key}')
				}
			}
			Value{ typ: .record, record_name: before.record_name, fields: fields }
		} else {
			g.havoc_value(name, before, mut state)
		}
		binding := Binding{ is_mut: true, value: updated }
		contract.bindings[param.name] = binding
		state.bindings[name] = binding
	}
	for check in function.frame.checks {
		condition := g.contract_condition(check, mut contract, true)!
		state.path = g.path_and(state.path, condition.term)
	}
}
