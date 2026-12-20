module parser

import v.flat

// Immutable scalar parameters already denote their entry values.
fn (mut p Parser) entry_value_expr(id flat.NodeId, names map[string]bool) flat.NodeId {
	if int(id) < 0 { return id }
	mut n := *p.a.node(id)
	if n.kind == .call && n.children_count > 0 {
		callee := p.a.child_node(n, 0)
		if callee.kind == .ident && callee.value == 'old' {
			if n.children_count == 2 {
				arg := p.a.child_node(n, 1)
				if arg.kind == .ident && arg.value in names { return p.a.child(n, 1) }
			}
			p.record_diagnostic('old requires an immutable parameter', n.pos.offset)
			return id
		}
	}
	if n.children_count == 0 { return id }
	mut children := []flat.NodeId{}
	for i in 0 .. n.children_count { children << p.entry_value_expr(p.a.child(n, i), names) }
	n.children_start = p.add_children(children)
	return p.add_node(n)
}

fn (p &Parser) frame_path(n flat.Node) string {
	if n.kind == .ident { return n.value }
	if n.kind == .selector && n.children_count == 1 {
		return p.frame_path(p.a.child_node(n, 0)) + '.' + n.value
	}
	return ''
}

fn (mut p Parser) check_write_frame(contracts []flat.NodeId, params []flat.NodeId, body []flat.NodeId) {
	mut allowed := []string{}
	for id in contracts {
		clause := p.a.node(id)
		if clause.value != 'modifies' { continue }
		path := p.frame_path(p.a.child_node(clause, 0))
		root := path.all_before('.')
		if path == '' || params.any(!p.a.node(it).is_mut && p.a.node(it).value == root) {
			p.record_diagnostic('modifies requires a global, mutable parameter or field', clause.pos.offset)
			return
		}
		if !params.any(p.a.node(it).value == root) {
			// Resolve global frame targets after collecting the module's declarations.
			p.module_features |= frame_feature
			p.a.set_node_is_mut(id, true)
		}
		allowed << path
	}
	if allowed.len == 0 { return }
	for id in body { p.check_frame_stmt(id, allowed) }
}

fn (mut p Parser) check_frame_stmt(id flat.NodeId, allowed []string) {
	if int(id) < 0 { return }
	n := p.a.node(id)
	if n.kind in [.assign, .selector_assign, .postfix] && n.children_count > 0 {
		lhs := p.a.child_node(n, 0)
		path := p.frame_path(lhs)
		if !allowed.any(path == it || path.starts_with(it + '.')) {
			p.record_diagnostic('write to `${path}` outside modifies clause', lhs.pos.offset)
		}
	}
	if n.kind == .call || (n.kind == .block && n.value == 'unsafe') {
		p.record_diagnostic('calls and unsafe code are unsupported in modifies functions', n.pos.offset)
	}
	for i in 0 .. n.children_count { p.check_frame_stmt(p.a.child(n, i), allowed) }
}

// Snapshot each selected scalar field before the first user statement.
fn (mut p Parser) frame_snapshot(id flat.NodeId, mut snapshots []flat.NodeId, validate bool) flat.NodeId {
	if int(id) < 0 { return id }
	mut n := *p.a.node(id)
	if n.kind == .call && n.children_count == 2 && p.a.child_node(n, 0).value == 'old' {
		source := p.a.child(n, 1)
		if p.frame_path(p.a.node(source)) == '' {
			p.record_diagnostic('old expects a parameter or field', n.pos.offset)
		}
		if validate { return source }
		name := 'v_entry_value_${snapshots.len}'
		lhs := p.add_node(flat.Node{ kind: .ident, value: name, pos: n.pos })
		snapshots << p.add_node(flat.Node{ kind: .decl_assign, op: .assign, children_start: p.add_children2(lhs, source), children_count: 2, pos: n.pos })
		return p.add_node(flat.Node{ kind: .ident, value: name, pos: n.pos })
	}
	if n.children_count == 0 { return id }
	mut children := []flat.NodeId{}
	for i in 0 .. n.children_count {
		children << p.frame_snapshot(p.a.child(n, i), mut snapshots, validate)
	}
	n.children_start = p.add_children(children)
	return p.add_node(n)
}

fn (mut p Parser) lower_frame_checks(contracts []flat.NodeId) []flat.NodeId {
	mut snapshots := []flat.NodeId{}
	mut checks := []flat.NodeId{}
	for id in contracts {
		c := p.a.node(id)
		if c.value != 'ensures' { continue }
		expr := p.frame_snapshot(p.a.child(c, 0), mut snapshots, false)
		checks << p.add_node(flat.Node{ kind: .assert_stmt, children_start: p.add_child(expr), children_count: 1, pos: c.pos })
	}
	if checks.len > 0 {
		pos := p.a.node(checks[0]).pos
		block := p.add_node(flat.Node{ kind: .block, children_start: p.add_children(checks), children_count: flat.child_count(checks.len), pos: pos })
		snapshots << p.add_node(flat.Node{ kind: .defer_stmt, children_start: p.add_child(block), children_count: 1, pos: pos })
	}
	return snapshots
}
