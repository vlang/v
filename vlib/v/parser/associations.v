module parser

import v.flat

struct AssociationScope {
mut:
	functions map[string]flat.Node
	enums     map[string]flat.Node
	records   map[string]flat.Node
	fields    map[string]string
}

// Resolve associations after the last declaration, including forward references.
fn (mut p Parser) lower_associations(ids []flat.NodeId, files []int) {
	mut scope := AssociationScope{}
	for id in ids {
		n := *p.a.node(id)
		if n.kind == .fn_decl && !n.is_static_type_method() {
			scope.functions[n.value] = n
		}
		if n.kind == .enum_decl { scope.enums[n.value] = n }
		if n.kind == .struct_decl { scope.records[n.value] = n }
	}
	mut exports_enum_arrays := false
	for _, decl in scope.functions {
		if scope.binding(decl.typ_text()).starts_with('[]') {
			exports_enum_arrays = true
			break
		}
	}
	for name, record in scope.records {
		for field in p.a.children_of(record) {
			node := p.a.node(field)
			if node.kind != .field_decl { continue }
			typ := node.typ_text()
			if typ.starts_with('[') && typ.all_after('[').all_before(']') in scope.enums {
				scope.fields[name + '.' + node.value] = typ
				exports_enum_arrays = true
			}
		}
	}
	for raw in files {
		file := p.a.nodes[raw]
		if !exports_enum_arrays && file.flags & association_feature == 0 { continue }
		for i in 0 .. file.children_count {
			id := p.a.child(file, i)
			if !exports_enum_arrays && !p.association_may_apply(id, scope) { continue }
			mut arrays := map[string]string{}
			p.associate_expr(id, scope, mut arrays)
		}
	}
}

// type_text_may_bind_enum_array tells whether AssociationScope.binding can return an
// enum array (`[]Enum`) for `typ`: only for a fixed array spelling, behind its `&`s.
@[direct_array_access]
fn type_text_may_bind_enum_array(typ string) bool {
	mut i := 0
	for i < typ.len && typ[i] == `&` {
		i++
	}
	return i < typ.len && typ[i] == `[`
}

// returns_fixed_arrays tells whether a function of the scope returns a fixed array,
// which a call of it can bind as an enum array.
fn (scope &AssociationScope) returns_fixed_arrays() bool {
	for _, decl in scope.functions {
		if type_text_may_bind_enum_array(decl.typ_text()) { return true }
	}
	return false
}

// association_may_apply tells whether associate_expr can change or reject anything in
// the tree of `id`, for a scope whose functions and fields bind no enum array. It only
// rewrites and reports at nodes that bind an enum array, at indexes of one, and at calls
// with a named argument; without an enum array from the scope, the first kind is a
// node of this tree whose own type or value spells one. Every other node only passes
// bindings on, so the walk of a tree without such nodes does nothing, and most trees
// have none: this reads each node once, with no scope lookup and no allocation.
@[direct_array_access]
fn (p &Parser) association_may_apply(id flat.NodeId, scope &AssociationScope) bool {
	if u64(int(id)) >= u64(p.a.nodes.len) { return false }
	// A read-only walk: the node array does not grow under this pointer.
	n := unsafe { &p.a.nodes[int(id)] }
	match n.kind {
		.call {
			if n.children_count > 1 && p.a.child_node(n, 1).kind == .field_init { return true }
		}
		.param, .field_decl, .fn_decl, .fn_literal, .array_init, .array_literal {
			if n.typ != 0 {
				typ := n.typ_text()
				if type_text_may_bind_enum_array(typ) && scope.binding(typ).starts_with('[]') {
					return true
				}
			}
		}
		.struct_init {
			value := if n.value.len > 0 { n.value } else { flat.source_type_name(n.source_value) }
			if type_text_may_bind_enum_array(value) && scope.binding(value).starts_with('[]') {
				return true
			}
		}
		else {}
	}
	for i in 0 .. n.children_count {
		if p.association_may_apply(p.a.child(n, i), scope) { return true }
	}
	return false
}

// Preserve the enum identity while lowering the physical array length.
fn (scope &AssociationScope) binding(typ string) string {
	name := typ.trim_left('&')
	if name in scope.records || name in scope.enums { return name }
	if name.starts_with('[') {
		key := name.all_after('[').all_before(']')
		if key in scope.enums { return '[]' + key }
	}
	return ''
}

fn (mut p Parser) associate_expr(id flat.NodeId, scope &AssociationScope, mut arrays map[string]string) string {
	if int(id) < 0 { return '' }
	n := *p.a.node(id)
	if n.kind == .ident { return arrays[n.value] }
	if n.kind == .fn_literal {
		mut inner := arrays.clone()
		for i in 0 .. n.children_count {
			p.associate_expr(p.a.child(n, i), scope, mut inner)
		}
	}
	mut binding := ''
	if n.kind in [.param, .field_decl, .fn_decl, .fn_literal, .array_init, .array_literal] {
		binding = scope.binding(n.typ_text())
		if n.kind == .param { arrays[n.value] = binding }
		if binding.starts_with('[]') {
			decl := scope.enums[binding[2..]]
			for field in p.a.children_of(decl) {
				if p.a.node(field).kind != .enum_field || p.a.node(field).children_count != 0 || decl.typ_text() == 'flag' {
					p.module_error('enum array indices require a dense enum with implicit values', n.pos)
					return ''
				}
			}
			typ := flat.source_type_id(n.typ_text().all_before('[') + '[${decl.children_count}]' + n.typ_text().all_after(']'))
			p.a.nodes[id].typ = typ
			if n.kind == .array_init { p.a.nodes[id].source_value = typ }
		}
	}
	if n.kind == .selector && n.children_count == 1 {
		base := p.frame_path(p.a.child_node(n, 0))
		if base in scope.enums { return base }
	}
	if n.kind == .fn_literal { return '' }
	mut array_type := ''
	mut key_type := ''
	for i in 0 .. n.children_count {
		child := p.a.child(n, i)
		typ := p.associate_expr(child, scope, mut arrays)
		if i == 0 { array_type = typ }
		if i == 1 { key_type = typ }
		if n.kind == .decl_assign && i == 1 { arrays[p.a.child_node(n, 0).value] = typ }
	}
	if n.kind == .index && array_type.starts_with('[]') && n.children_count == 2 {
		index_enum := array_type[2..]
		idx := p.a.child_node(n, 1)
		if idx.kind in [.ident, .call] && key_type == index_enum {
			operand := p.a.child(n, 1)
			cast := p.add_node(flat.Node{ kind: .cast_expr, value: 'int', children_start: p.add_child(operand), children_count: 1, pos: idx.pos })
			p.a.children[n.children_start + 1] = cast
			return ''
		}
		mut member := idx.value
		if idx.kind == .selector && idx.children_count == 1 && p.frame_path(p.a.child_node(idx, 0)) == index_enum {
			member = idx.value
		} else if idx.kind != .enum_val {
			p.module_error('expected a member of `${index_enum}`', idx.pos)
			return ''
		}
		decl := scope.enums[index_enum]
		for i in 0 .. decl.children_count {
			if p.a.child_node(decl, i).value == member {
				p.a.nodes[p.a.child(n, 1)] = flat.Node{ kind: .int_literal, value: i.str(), pos: idx.pos }
				return ''
			}
		}
		p.module_error('unknown member `${member}` of `${index_enum}`', idx.pos)
	}
	if n.kind in [.array_init, .array_literal] { return binding }
	if n.kind == .struct_init { return scope.binding(n.value_text()) }
	if n.kind == .selector && array_type in scope.records {
		key := array_type + '.' + n.value
		if key in scope.functions { return key }
		return scope.binding(scope.fields[key])
	}
	if n.kind == .call && n.children_count > 0 {
		target := if array_type in scope.functions {
			array_type
		} else {
			p.frame_path(p.a.child_node(n, 0))
		}
		if decl := scope.functions[target] {
			prefix := if target.contains('.') && target.all_before('.') !in scope.records {
				target.all_before('.') + '.'
			} else {
				''
			}
			if n.children_count > 1 && p.a.child_node(n, 1).kind == .field_init {
				p.associate_args(n, decl, scope, prefix)
			}
			return scope.binding(prefix + decl.typ_text())
		}
	}
	return ''
}

fn (mut p Parser) associate_args(call flat.Node, decl flat.Node, scope &AssociationScope, prefix string) {
	mut params := []string{}
	mut leading := ''
	mut trailing := ''
	mut optional_prefix := true
	for id in p.a.children_of(decl) {
		param := p.a.node(id)
		if param.kind != .param { break }
		if param.op == .dot { continue }
		if trailing != '' && !trailing.starts_with('?') { optional_prefix = false }
		trailing = param.typ_text()
		if params.len == 0 { leading = trailing }
		params << param.value
	}
	if params.len == 0 { return }
	first := p.a.child_node(call, 1).value
	if params.len == 1 && params[0] != first { return }
	// A short struct can precede positional arguments or follow omitted options.
	// Leave field initializers intact for the checker to infer the concrete type.
	if first !in params {
		if p.association_has_field(scope, prefix, leading, first) { return }
		if p.association_has_field(scope, prefix, trailing, first) { return }
	} else if optional_prefix && p.association_has_field(scope, prefix, trailing, first) {
		return
	}
	mut values := []flat.NodeId{len: params.len, init: flat.empty_node}
	for i in 1 .. call.children_count {
		arg := p.a.child_node(call, i)
		index := params.index(arg.value)
		if arg.kind != .field_init || arg.children_count != 1 || index < 0 || values[index] != flat.empty_node {
			p.module_error('unknown or repeated named argument `${arg.value}`', arg.pos)
			return
		}
		values[index] = p.a.child(arg, 0)
	}
	for i, value in values {
		if value == flat.empty_node {
			p.module_error('missing named argument `${params[i]}`', call.pos)
			return
		}
	}
	for i, value in values { p.a.children[call.children_start + i + 1] = value }
}

fn (p &Parser) association_has_field(scope &AssociationScope, prefix string, typ string, name string) bool {
	record := scope.records[prefix + typ.trim_left('&').all_before('[')] or { return false }
	for child in p.a.children_of(record) {
		field := p.a.node(child)
		if field.kind == .field_decl && field.value == name { return true }
	}
	return false
}
