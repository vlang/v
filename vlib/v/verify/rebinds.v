module verify

import v.flat

// can_share_target reports whether a call of `name` can give one of its `mut`
// parameters the buffer of another array, as `b = unsafe { a }` or
// `s.items = a` does. The caller then has two names for that buffer. It only looks
// at the spelling of assignments, and an unknown callee counts as true.
fn (mut g Generator) can_share_target(name string) bool {
	if known := g.shares_targets[name] { return known }
	// A recursive call adds nothing to the other statements of the body.
	g.shares_targets[name] = false
	names := g.override_groups[name] or { [name] }
	result := names.any(g.body_shares_target(it))
	g.shares_targets[name] = result
	return result
}

fn (mut g Generator) body_shares_target(name string) bool {
	signature := g.signatures[name] or { return true }
	if signature.ambiguous || is_c_type(name) { return true }
	targets := signature.parameters.filter(it.is_mut)
	if targets.len == 0 { return false }
	if signature.decl == flat.empty_node {
		// Methods of `builtin` arrays store elements, never another header.
		return !trusts_strings(name, signature)
	}
	declaration := g.a.node(signature.decl)
	if declaration.kind != .fn_decl { return true }
	mut names := map[string]string{}
	for parameter in targets {
		typ := g.resolved_type_text(signature.module_name, parameter.typ)
		if typ !in g.structs { names[parameter.name] = typ }
	}
	for id in g.a.children_of(declaration) {
		if g.shares_target_inside(id, names) { return true }
	}
	return false
}

fn (mut g Generator) shares_target_inside(id flat.NodeId, targets map[string]string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	match node.kind {
		.assign, .selector_assign, .index_assign, .decl_assign {
			if node.op in [.assign, .none] && g.assigns_target(node, targets) { return true }
		}
		.prefix {
			// `p := &b` can be written through.
			if node.op == .amp && node.children_count == 1 {
				if _ := g.target_root(g.a.child(node, 0), targets) { return true }
			}
		}
		.asm_stmt, .sql_expr {
			return true
		}
		.call {
			if g.call_shares_target(node, targets) { return true }
		}
		else {}
	}
	for child in g.a.children_of(node) {
		if g.shares_target_inside(child, targets) { return true }
	}
	return false
}

fn (g &Generator) target_root(id flat.NodeId, targets map[string]string) ?string {
	root := g.address_root(g.unwrap_value(id))?
	return if root in targets { root } else { none }
}

// assigns_target reports whether an assignment stores a value that can hold
// another array in a `mut` parameter or a field of it.
fn (g &Generator) assigns_target(node &flat.Node, targets map[string]string) bool {
	children := g.a.children_of(node)
	mut roots := []string{}
	for child in children {
		if root := g.target_root(child, targets) { roots << root }
	}
	if roots.len == 0 { return false }
	if children.len != 2 { return true }
	root := g.target_root(children[0], targets) or { return false }
	place := g.a.node(g.unwrap_value(children[0]))
	typ := targets[root]
	if place.kind == .index && place.children_count == 2
		&& g.a.child_node(place, 0).kind == .ident && typ.starts_with('[]')
		&& typ[2..] in builtin_type_names {
		return false
	}
	return !g.is_unshared_value(children[1], root)
}

// is_unshared_value reports whether an expression holds no array, or only one
// that nothing else names. A slice of the assigned array itself adds no name.
fn (g &Generator) is_unshared_value(id flat.NodeId, root string) bool {
	node := g.a.node(g.unwrap_value(id))
	match node.kind {
		.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.string_interp,
		.nil_literal, .enum_val, .sizeof_expr {
			return true
		}
		.array_literal, .array_init {
			return g.a.children_of(node).all(g.is_unshared_value(it, root))
		}
		.infix {
			return true
		}
		.index {
			owner := g.a.child_node(node, 0)
			return owner.kind == .ident && owner.value == root && node.children_count == 2
				&& g.a.child_node(node, 1).kind == .range
		}
		.call {
			callee := g.a.child_node(node, 0)
			return callee.kind == .selector && callee.value == 'clone'
		}
		else {
			return false
		}
	}
}

// call_shares_target follows a `mut` parameter that is passed on.
fn (mut g Generator) call_shares_target(node &flat.Node, targets map[string]string) bool {
	if node.children_count == 0 { return false }
	callee := g.a.child_node(node, 0)
	arguments := g.a.children_of(node)[1..]
	mut passed := false
	for argument in arguments {
		if _ := g.target_root(argument, targets) { passed = true }
	}
	if callee.kind == .selector && callee.children_count == 1 {
		if root := g.target_root(g.a.child(callee, 0), targets) {
			if targets[root].starts_with('[]') && callee.value in array_method_names
				&& g.a.child_node(callee, 0).kind == .ident {
				return false
			}
			passed = true
		}
	}
	if !passed { return false }
	if callee.kind == .ident {
		return if callee.value in g.signatures { g.can_share_target(callee.value) } else { true }
	}
	if callee.kind != .selector { return true }
	// The receiver's type is not known here: any method of that name can run.
	mut found := false
	for name in g.signatures.keys() {
		if name.ends_with('.${callee.value}') && !is_c_type(name) {
			found = true
			if g.can_share_target(name) { return true }
		}
	}
	return !found
}

const array_method_names = ['clear', 'trim', 'drop', 'delete', 'delete_last', 'delete_many', 'pop',
	'reverse_in_place', 'sort', 'grow_cap', 'grow_len', 'ensure_cap', 'reset', 'len', 'cap', 'clone',
	'contains', 'index', 'bytestr', 'str', 'first', 'last', 'hex', 'write_u8', 'write_string',
	'push_many', 'free']

// share_targets records, after a call, that the arrays behind its `mut`
// arguments can have the buffer of another argument or of an escaped array.
fn (mut g Generator) share_targets(node &flat.Node, name string, known bool, targets []string, others bool, state State) ! {
	if !others && g.escaped.len == 0 { return }
	for target in targets {
		binding := state.bindings[target] or { continue }
		value := binding.value
		if value.typ != .array || value.fixed_length >= 0 || (known && !g.can_share_target(name)) {
			continue
		}
		if g.aliases_memory && g.escaped[target] { continue }
		g.alias_array(node, value, state)!
	}
}
