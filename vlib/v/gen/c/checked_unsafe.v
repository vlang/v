module c

import v.flat
import v.types

// gen_cu_checked_index emits cu_checked_index(base, index, sizeof(elem)) when
// checked-unsafe mode is on and both operands are side-effect free (the base is
// repeated as the helper argument, and the index stays in the subscript), and
// the plain index otherwise. The helper returns the index unchanged, so the
// access stays an lvalue and stores are checked too.
fn (mut g FlatGen) gen_cu_checked_index(node flat.Node, base_id flat.NodeId, c_elem string) {
	index_id := g.a.child(node, 1)
	if g.checked_unsafe && g.cu_node_is_pure(base_id) && g.cu_node_is_pure(index_id) {
		g.write('cu_checked_index((voidptr)(')
		g.gen_expr(base_id)
		g.write('), (i64)(')
		g.gen_expr(index_id)
		g.write('), (i64)(sizeof(${c_elem})))')
		return
	}
	g.gen_expr(index_id)
}

// gen_checked_deref emits `p[cu_checked_index(p, 0, sizeof(T))]` for `*p` when
// checked-unsafe mode is on and `p` is side-effect free. The subscript form is
// exactly equivalent to `*p` and stays an lvalue, so stores are checked too.
// It returns false when the plain dereference should be emitted.
fn (mut g FlatGen) gen_checked_deref(child_id flat.NodeId) bool {
	if !g.checked_unsafe || !g.cu_node_is_pure(child_id) {
		return false
	}
	child_type := cgen_unalias_type(g.usable_expr_type(child_id))
	if child_type !is types.Pointer {
		return false
	}
	ptr_type := child_type as types.Pointer
	c_elem := if ptr_type.base_type is types.Void {
		'u8'
	} else {
		g.value_c_type(ptr_type.base_type)
	}
	g.write('(')
	g.gen_expr(child_id)
	g.write(')[cu_checked_index((voidptr)(')
	g.gen_expr(child_id)
	g.write('), (i64)(0), (i64)(sizeof(${c_elem})))]')
	return true
}

// cu_node_is_pure reports whether evaluating the node twice is harmless.
fn (g &FlatGen) cu_node_is_pure(id flat.NodeId) bool {
	node := g.a.nodes[int(id)]
	return match node.kind {
		.ident, .int_literal, .float_literal, .bool_literal, .char_literal { true }
		.paren, .infix, .selector { g.cu_children_are_pure(node) }
		.prefix {
			node.op == .minus && node.children_count > 0 && g.cu_node_is_pure(g.a.child(node, 0))
		}
		else { false }
	}
}

fn (g &FlatGen) cu_children_are_pure(node flat.Node) bool {
	for i in 0 .. node.children_count {
		if !g.cu_node_is_pure(g.a.child(node, i)) {
			return false
		}
	}
	return true
}
