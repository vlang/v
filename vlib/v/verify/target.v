module verify

import v.flat

// V exposes sizeof as u32, while an uncast C sizeof produces size_t. Only
// admit direct comparisons and storage/cast boundaries so a wider intermediate
// cannot change the result of a shift or bitwise complement.
fn (mut g Generator) size_or_value(id flat.NodeId, mut state State) !Value {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return g.expression(id, mut state) }
	node := g.a.node(id)
	if node.kind != .sizeof_expr {
		return g.expression(id, mut state)
	}
	name := node.value_text()
	if node.children_count != 0 || name in state.bindings {
		return g.failure(node, 'sizeof requires a builtin scalar type')
	}
	typ := g.scalar(node, name)!
	if typ != .boolean && !typ.is_integer() {
		return g.failure(node, 'unsupported sizeof operand')
	}
	size := if typ == .boolean { 1 } else { g.width(typ) / 8 }
	return Value{ typ: .unsigned, term: '(_ bv${size} 32)' }
}

// Only the explicit standard C signature is trusted. No headers are read.
// Count conditional declarations too, since a conflicting prototype may
// otherwise be hidden from the unconditional declaration table.
fn (g &Generator) standard_abs_decl() flat.NodeId {
	mut decl := flat.empty_node
	for i, node in g.a.nodes {
		if node.kind != .c_fn_decl || node.value !in ['C:abs', 'abs'] { continue }
		if decl != flat.empty_node { return flat.empty_node }
		decl = flat.NodeId(i)
	}
	if decl == flat.empty_node { return decl }
	node := g.a.node(decl)
	file, source := g.node_source(node)
	// The non-formatter parser drops the interop prefix. Require its exact
	// spelling at the declaration rather than trusting a bare or JS name.
	offset := int(node.pos.offset)
	if node.value == 'abs' && (offset < 2 || offset > source.len || source[offset - 2..offset] != 'C.') {
		return flat.empty_node
	}
	if node.typ_text() != 'i32' || node.is_mut
		|| node.children_count != 1 || node.generic_params().len != 0 || node.op != .none
		|| !file.ends_with('.c.v') {
		return flat.empty_node
	}
	param := g.a.child_node(node, 0)
	if param.kind != .param || param.typ_text() != 'i32' || param.is_mut || param.op != .none
		|| param.children_count != 0 {
		return flat.empty_node
	}
	return decl
}

fn (g &Generator) is_abs_call(callee &flat.Node) bool {
	if callee.kind != .selector || callee.value != 'abs' || callee.children_count != 1 {
		return false
	}
	owner := g.a.child_node(callee, 0)
	file, _ := g.node_source(callee)
	return owner.kind == .ident && owner.value == 'C' && owner.children_count == 0
		&& g.abs_modules[g.modules[file]]
}

fn (mut g Generator) c_abs(node &flat.Node, mut state State) !Value {
	if node.children_count != 2 || g.in_contract || g.constant_stack.len != 0 || 'C' in state.bindings {
		return g.failure(node, 'expected a direct C.abs call with one i32 argument')
	}
	arg := g.expression(g.a.child(node, 1), mut state)!
	value := g.convert_value(node, arg, .signed32, '')!
	in_range := '(not (= ${value.term} ${g.minimum_bits(.signed32)}))'
	g.safety(node, 'C.abs argument is not INT_MIN', in_range, mut state)
	state.path = g.path_and(state.path, in_range)
	negative := '(bvslt ${value.term} (_ bv0 32))'
	return g.define('(ite ${negative} (bvneg ${value.term}) ${value.term})', .signed32)
}
