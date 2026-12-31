module ssa

import v.flat

// LiveSession retains the checked tree and function bindings for native reloads.
pub struct LiveSession {
mut:
	builder &Builder = unsafe { nil }
}

// tree returns the checked source snapshot used to construct this session.
pub fn (s &LiveSession) tree() &flat.FlatAst {
	return s.builder.a
}

// Copy only the new arithmetic tree. The surrounding checked bindings and
// source locations belong to the original module.
fn live_copy_expr(mut a flat.FlatAst, src &flat.FlatAst, id int, origin flat.Node) !flat.Node {
	mut n := src.nodes[id]
	if n.kind == .infix && n.op in [.plus, .minus, .mul] {
		left := live_copy_expr(mut a, src, int(src.child(&n, 0)), origin)!
		right := live_copy_expr(mut a, src, int(src.child(&n, 1)), origin)!
		l := a.add_node(left)
		r := a.add_node(right)
		n.children_start = a.children.len
		a.add_child(l)
		a.add_child(r)
	} else if n.kind != .int_literal {
		return error('unsupported arithmetic')
	}
	n.pos = origin.pos
	return n
}

// rebuild lowers an arithmetic or return edit in the checked context of its entire function.
pub fn (mut s LiveSession) rebuild(decl int, rhs int, src &flat.FlatAst, root int, return_block int) !int {
	mut b := s.builder
	name := b.a.nodes[decl].value_text()
	fi := b.fn_ids[name] or { return error('unknown function') }
	if return_block >= 0 && b.m.funcs[fi].typ != b.void_type {
		return error('return requires a value')
	}
	old := if rhs >= 0 { b.a.nodes[rhs] } else { flat.Node{} }
	count := b.a.nodes.len
	children := b.a.children.len
	block := if return_block >= 0 { b.a.nodes[return_block] } else { flat.Node{} }
	defer {
		if rhs >= 0 { b.a.nodes[rhs] = old }
		if return_block >= 0 { b.a.nodes[return_block] = block }
		b.a.nodes.trim(count)
		b.a.children.trim(children)
	}
	if rhs >= 0 {
		expr := live_copy_expr(mut b.a, src, root, old)!
		b.a.nodes[rhs] = expr
	}
	if rhs < 0 && block.children_count == 1 {
		b.a.nodes[return_block].children_count = 0
	} else if return_block >= 0 {
		ret := b.a.add_node(flat.Node{ kind: .return_stmt, pos: block.pos })
		b.a.nodes[return_block].children_start = b.a.children.len
		for i in 0 .. block.children_count {
			child := b.a.child(&block, i)
			b.a.add_child(child)
		}
		b.a.add_child(ret)
		b.a.nodes[return_block].children_count++
	}
	b.m.funcs[fi].blocks = []BlockID{}
	b.m.funcs[fi].params = []ValueID{}
	b.build_function(decl, 'main')
	b.materialize_function_string_literals(b.m.funcs[fi])
	if b.m.errors.len != 0 { return error('live lowering failed') }
	return fi
}
