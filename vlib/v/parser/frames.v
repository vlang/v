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
	mut locals := []string{}
	for id in body { p.check_frame_stmt(id, allowed, mut locals) }
}

fn (mut p Parser) check_frame_stmt(id flat.NodeId, allowed []string, mut locals []string) {
	if int(id) < 0 { return }
	n := p.a.node(id)
	if n.kind == .decl_assign && n.children_count == 2 {
		lhs := p.a.child_node(n, 0)
		if lhs.kind == .ident { locals << lhs.value }
	}
	if n.kind in [.assign, .selector_assign, .index_assign, .postfix] && n.children_count > 0 {
		// Multiple assignment stores alternating target/value pairs.
		for i := 0; i < n.children_count; i += 2 {
			p.check_frame_target(p.a.child_node(n, i), allowed, locals)
		}
	}
	if n.kind == .expr_stmt && n.children_count == 1 {
		expr := p.a.child_node(n, 0)
		if expr.kind == .infix && expr.op == .left_shift && expr.children_count == 2 {
			p.check_frame_target(p.a.child_node(expr, 0), allowed, [])
		}
	}
	if n.kind == .call || (n.kind == .block && n.value == 'unsafe') {
		p.record_diagnostic('calls and unsafe code are unsupported in modifies functions', n.pos.offset)
	}
	start := locals.len
	for i in 0 .. n.children_count { p.check_frame_stmt(p.a.child(n, i), allowed, mut locals) }
	locals.trim(start)
}

fn (mut p Parser) check_frame_target(lhs flat.Node, allowed []string, locals []string) {
	// Only a direct rebind is local. An indexed or field write can follow an alias.
	if lhs.kind == .ident && lhs.value in locals { return }
	mut target := lhs
	for target.kind == .index && target.children_count > 0 {
		target = *p.a.child_node(target, 0)
	}
	path := p.frame_path(target)
	if !allowed.any(path == it || path.starts_with(it + '.')) {
		p.record_diagnostic('write to `${path}` outside modifies clause', lhs.pos.offset)
	}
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
		mut children := [expr]
		if c.children_count == 2 { children << p.a.child(c, 1) }
		checks << p.add_node(flat.Node{ kind: .assert_stmt, children_start: p.add_children(children), children_count: flat.child_count(children.len), pos: c.pos })
	}
	if checks.len > 0 {
		pos := p.a.node(checks[0]).pos
		marker := if p.prefs.preserve_fn_contracts { flat.fn_contract_runtime_marker } else { '' }
		block := p.add_node(flat.Node{ kind: .block, value: marker, children_start: p.add_children(checks), children_count: flat.child_count(checks.len), pos: pos })
		snapshots << p.add_node(flat.Node{ kind: .defer_stmt, children_start: p.add_child(block), children_count: 1, pos: pos })
	}
	return snapshots
}
