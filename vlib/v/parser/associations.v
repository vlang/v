module parser

import v.flat

struct AssociationScope {
mut:
	functions map[string]flat.Node
	enums     map[string]flat.Node
	records   map[string]flat.Node
}

// Resolve associations after the last declaration, including forward references.
fn (mut p Parser) lower_associations(ids []flat.NodeId, files []int) {
	mut scope := AssociationScope{}
	for id in ids {
		n := *p.a.node(id)
		if n.kind == .fn_decl && !n.value.contains('.') && !n.is_static_type_method() {
			scope.functions[n.value] = n
		}
		if n.kind == .enum_decl { scope.enums[n.value] = n }
		if n.kind == .struct_decl { scope.records[n.value] = n }
	}
	for raw in files {
		file := p.a.nodes[raw]
		if file.flags & association_feature == 0 { continue }
		for i in 0 .. file.children_count {
			mut arrays := map[string]string{}
			p.associate_expr(p.a.child(file, i), scope, mut arrays)
		}
	}
}

fn (mut p Parser) associate_expr(id flat.NodeId, scope &AssociationScope, mut arrays map[string]string) string {
	if int(id) < 0 { return '' }
	n := *p.a.node(id)
	if n.kind == .ident { return arrays[n.value] }
	if n.kind == .param && n.typ_text() in scope.enums {
		arrays[n.value] = n.typ_text()
	}
	if n.kind == .selector && n.children_count == 1 {
		base := p.frame_path(p.a.child_node(n, 0))
		if base in scope.enums { return base }
	}
	if n.kind == .array_init && n.typ_text().starts_with('[') {
		name := n.typ_text().all_after('[').all_before(']')
		if decl := scope.enums[name] {
			for field in p.a.children_of(decl) {
				if p.a.node(field).kind != .enum_field || p.a.node(field).children_count != 0 || decl.typ_text() == 'flag' {
					p.module_error('enum array indices require a dense enum with implicit values', n.pos)
					return ''
				}
			}
			typ := flat.source_type_id('[${decl.children_count}]' + n.typ_text().all_after(']'))
			p.a.nodes[id].typ = typ
			p.a.nodes[id].source_value = typ
			return '[]' + name
		}
	}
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
		if idx.kind == .ident && key_type == index_enum {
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
	if n.kind == .call && n.children_count > 1 && p.a.child_node(n, 1).kind == .field_init {
		target := p.frame_path(p.a.child_node(n, 0))
		if target in scope.functions {
			prefix := if target.contains('.') { target.all_before_last('.') + '.' } else { '' }
			p.associate_args(n, scope.functions[target], scope, prefix)
		}
	}
	return ''
}

fn (mut p Parser) associate_args(call flat.Node, decl flat.Node, scope &AssociationScope, prefix string) {
	mut params := []string{}
	mut trailing := ''
	mut optional_prefix := true
	for id in p.a.children_of(decl) {
		param := p.a.node(id)
		if param.kind != .param { break }
		if trailing != '' && !trailing.starts_with('?') { optional_prefix = false }
		trailing = param.typ_text()
		params << param.value
	}
	if params.len == 0 { return }
	if params.len == 1 && params[0] != p.a.child_node(call, 1).value { return }
	// A short struct argument can follow omitted option parameters. Preserve
	// field syntax even when a field shares the final parameter's name.
	if optional_prefix {
		if record := scope.records[prefix + trailing] {
			first := p.a.child_node(call, 1).value
			for child in p.a.children_of(record) {
				field := p.a.node(child)
				if field.kind == .field_decl && field.value == first { return }
			}
		}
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
