module parser

import v.flat
import strconv

fn (mut p Parser) add_invariant_helpers(mut ids []flat.NodeId) {
	mut helpers := []flat.NodeId{}
	for id in ids {
		decl := *p.a.node(id)
		if decl.kind != .struct_decl || decl.children_count == 0 { continue }
		clause := p.a.child_node(decl, decl.children_count - 1)
		if clause.kind != .fn_contract { continue }
		condition := p.a.child(clause, 0)
		typ := flat.source_type_id(decl.value)
		param := p.add_node(flat.Node{ kind: .param, value: 'instance', typ: typ, pos: decl.pos })
		check := p.invariant_check(condition, 'instance')
		instance := p.add_node(flat.Node{ kind: .ident, value: 'instance', pos: decl.pos })
		ret := p.add_node(flat.Node{ kind: .return_stmt, children_start: p.add_child(instance), children_count: 1, pos: decl.pos })
		helpers << p.add_node(flat.Node{
			kind:           .fn_decl
			op:             decl.op
			value:          'v_invariant_' + decl.value.bytes().hex()
			typ:            typ
			children_start: p.add_children([
				param,
				check,
				ret,
			])
			children_count: 3
			pos:            decl.pos
		})
	}
	ids << helpers
}

fn (mut p Parser) invariant_check(expr flat.NodeId, receiver string) flat.NodeId {
	condition := p.bind_invariant(expr, receiver)
	pos := p.a.node(expr).pos
	message := p.add_node(flat.Node{ kind: .string_literal, value: 'type invariant failed', pos: pos })
	fail := p.add_node(flat.Node{ kind: .ident, value: 'panic', pos: pos })
	call := p.add_node(flat.Node{ kind: .call, children_start: p.add_children2(fail, message), children_count: 2, pos: pos })
	stmt := p.add_node(flat.Node{ kind: .expr_stmt, children_start: p.add_child(call), children_count: 1, pos: pos })
	block := p.add_node(flat.Node{ kind: .block, children_start: p.add_child(stmt), children_count: 1, pos: pos })
	negative := p.add_node(flat.Node{ kind: .prefix, op: .not, children_start: p.add_child(condition), children_count: 1, pos: pos })
	return p.add_node(flat.Node{ kind: .if_expr, children_start: p.add_children2(negative, block), children_count: 2, pos: pos })
}

fn (mut p Parser) bind_invariant(id flat.NodeId, receiver string) flat.NodeId {
	mut n := *p.a.node(id)
	if n.kind == .ident {
		base := p.add_node(flat.Node{ kind: .ident, value: receiver, pos: n.pos })
		return p.add_node(flat.Node{ kind: .selector, value: n.value, children_start: p.add_child(base), children_count: 1, pos: n.pos })
	}
	mut children := []flat.NodeId{}
	for i in 0 .. n.children_count { children << p.bind_invariant(p.a.child(n, i), receiver) }
	n.children_start = p.add_children(children)
	return p.add_node(n)
}

fn (mut p Parser) check_constructors(id flat.NodeId, invariants map[string]flat.NodeId) {
	if int(id) < 0 { return }
	n := *p.a.node(id)
	for i in 0 .. n.children_count { p.check_constructors(p.a.child(n, i), invariants) }
	if n.kind == .struct_init && n.value_text() in invariants {
		if !p.dynamic_predicates[invariants[n.value_text()]] && p.literal_invariant_fails(n, p.a.node(invariants[n.value_text()])) {
			p.module_error('literal violates invariant of `${n.value_text()}`', n.pos)
		}
		value := p.add_node(n)
		name := n.value_text()
		callee := p.invariant_callee(name, n)
		p.a.nodes[id] = flat.Node{ kind: .call, children_start: p.add_children2(callee, value), children_count: 2, pos: n.pos }
	}
	if n.kind != .fn_decl || n.children_count == 0 || n.value.starts_with('v_invariant_') { return }
	mut checks := []flat.NodeId{}
	mut index := 0
	for index < n.children_count {
		param := *p.a.child_node(n, index)
		if param.kind != .param { break }
		index++
		typ := param.typ_text().trim_left('&')
		if typ !in invariants || param.value in ['', '_'] { continue }
		if n.op == .arrow {
			checks << p.invariant_call(typ, param)
		}
		if !param.is_mut { continue }
		check := p.invariant_call(typ, param)
		body := p.add_node(flat.Node{ kind: .block, children_start: p.add_child(check), children_count: 1, pos: n.pos })
		checks << p.add_node(flat.Node{ kind: .defer_stmt, children_start: p.add_child(body), children_count: 1, pos: n.pos })
	}
	if checks.len == 0 { return }
	mut children := p.a.children_of(n).clone()
	children.insert(index, checks)
	p.a.nodes[id].children_start = p.add_children(children)
	p.a.nodes[id].children_count = flat.child_count(children.len)
}

fn (mut p Parser) invariant_call(name string, param flat.Node) flat.NodeId {
	callee := p.invariant_callee(name, param)
	value := p.add_node(flat.Node{ kind: .ident, value: param.value, pos: param.pos })
	call := p.add_node(flat.Node{ kind: .call, children_start: p.add_children2(callee, value), children_count: 2, pos: param.pos })
	return p.add_node(flat.Node{ kind: .expr_stmt, children_start: p.add_child(call), children_count: 1, pos: param.pos })
}

fn (mut p Parser) invariant_callee(name string, site flat.Node) flat.NodeId {
	helper := 'v_invariant_' + name.all_after_last('.').bytes().hex()
	callee := if name.contains('.') {
		base := p.add_node(flat.Node{ kind: .ident, value: name.all_before_last('.'), pos: site.pos })
		p.add_node(flat.Node{ kind: .selector, value: helper, children_start: p.add_child(base), children_count: 1, pos: site.pos })
	} else {
		p.add_node(flat.Node{ kind: .ident, value: helper, pos: site.pos })
	}
	return callee
}

// Fold direct comparisons only when both operands have explicit decimal values.
fn (p &Parser) literal_invariant_fails(init flat.Node, predicate flat.Node) bool {
	if predicate.kind != .infix || predicate.children_count != 2 { return false }
	mut values := []i64{}
	for i in 0 .. 2 {
		mut operand := *p.a.child_node(predicate, i)
		if operand.kind == .ident {
			for field_id in p.a.children_of(init) {
				field := p.a.node(field_id)
				if field.kind == .field_init && field.value == operand.value && field.children_count == 1 {
					operand = *p.a.child_node(field, 0)
					break
				}
			}
		}
		if operand.kind != .int_literal || !operand.value.bytes().all(it.is_digit()) {
			return false
		}
		values << (strconv.parse_int(operand.value, 10, 32) or { return false })
	}
	left, right := values[0], values[1]
	return match predicate.op {
		.le { left > right }
		.lt { left >= right }
		.ge { left < right }
		.gt { left <= right }
		.eq { left != right }
		.ne { left == right }
		else { false }
	}
}
