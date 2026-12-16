module transform

import v.flat { NodeId, Node }
import v.types

// Supply the exact specialization and its concrete result type to the checker.
// Only walk expression wrappers here; the ownership checker proves independence.
fn (mut t Transformer) autofree_generic_return_spec(id flat.NodeId, projection bool) types.OwnershipTemporaryCallSpec {
	mut source := id
	for int(source) >= 0 && int(source) < t.a.nodes.len {
		node := t.a.node(source)
		if node.children_count > 0 && (node.kind in [.paren, .expr_stmt, .cast_expr, .or_expr]
			|| (projection && node.kind == .selector && node.children_count == 1)) {
			source = t.a.child(node, 0)
			continue
		}
		if node.kind != .call { break }
		result_type := t.concrete_generic_call_return_type(source, *node)
		if result_type == 0 { break }
		spec := t.generic_call_spec_cache[int(source)] or { break }
		decls := t.cached_generic_fn_decls()
		decl := decls[spec.decl_key] or { break }
		if int(decl.id) < 0 { break }
		return types.OwnershipTemporaryCallSpec{
			call:            source
			name:            spec.decl_key
			template:        decl.id
			result_type:     result_type
			template_intact: int(decl.id) >= t.transformed_fns.len || !t.transformed_fns[int(decl.id)]
		}
	}
	return types.OwnershipTemporaryCallSpec{}
}
