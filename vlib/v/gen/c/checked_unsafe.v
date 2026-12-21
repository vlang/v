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

// in_checked_unsafe_runtime reports whether the current function is part of the
// checked allocator or registry. Their field accesses must stay plain: the
// registry lock is not recursive, so instrumenting them would deadlock.
fn (g &FlatGen) in_checked_unsafe_runtime() bool {
	return g.cur_fn_name.starts_with('cu_')
		|| g.cur_fn_source_file.ends_with('checked_unsafe_d_checked_unsafe.c.v')
		|| g.cur_fn_source_file.ends_with('checked_unsafe_registry_d_checked_unsafe.c.v')
}

// cu_field_base_is_repeatable reports whether evaluating the base of a field
// access twice has no side effect. It is stricter than cu_node_is_pure: an
// infix expression can call a user-defined operator, so only names, literals
// and field chains are accepted.
fn (g &FlatGen) cu_field_base_is_repeatable(id flat.NodeId) bool {
	node := g.a.nodes[int(id)]
	return match node.kind {
		.ident, .int_literal, .float_literal, .bool_literal, .char_literal { true }
		.paren, .selector { g.cu_field_children_are_repeatable(node) }
		else { false }
	}
}

fn (g &FlatGen) cu_field_children_are_repeatable(node flat.Node) bool {
	for i in 0 .. node.children_count {
		if !g.cu_field_base_is_repeatable(g.a.child(node, i)) {
			return false
		}
	}
	return true
}

// cu_field_access_is_checkable reports whether a pointer field access can be
// wrapped in the registry check without changing its evaluation.
fn (g &FlatGen) cu_field_access_is_checkable(base_id flat.NodeId, base_type types.Type, base_is_pointer bool) bool {
	if !g.checked_unsafe || !base_is_pointer || g.in_checked_unsafe_runtime() {
		return false
	}
	owner := types.unwrap_pointer(base_type)
	if owner is types.Struct && g.struct_decl_pack_for_name(owner.source_type_id()).len > 0 {
		// The address of a packed member is not a usable C pointer.
		return false
	}
	if g.cu_type_is_c_struct(owner) {
		// A `C.` struct member may be a bit-field, and C rejects both `&` and
		// `sizeof` on bit-fields. Such memory is not tracked by the registry anyway.
		return false
	}
	return g.cu_field_base_is_repeatable(base_id)
}

// cu_type_is_c_struct reports whether `typ` (after aliases and pointers) is a
// struct declared in C, whose layout V does not know.
fn (g &FlatGen) cu_type_is_c_struct(typ types.Type) bool {
	base := cgen_unalias_unwrap_all_pointers(typ)
	return base is types.Struct && (flat.source_type_query(base.source_type_id()).has(.c_prefix)
		|| (g.c_anon_struct_ids.len > 0 && base.source_type_id() in g.c_anon_struct_ids))
}

// cu_wrap_field_access rewrites the field access generated since `start` into
// `(&access)[cu_checked_index(&access, 0, sizeof(access))]`. The subscript keeps
// the expression an lvalue, so reads, stores, compound assignments, `&` and
// `++`/`--` all stay checked.
fn (mut g FlatGen) cu_wrap_field_access(start int, saved_line_start bool) {
	access := g.sb.after(start).clone()
	g.sb.go_back_to(start)
	g.line_start = saved_line_start
	g.write('(&(${access}))[cu_checked_index((voidptr)&(${access}), (i64)(0), (i64)(sizeof(${access})))]')
}
