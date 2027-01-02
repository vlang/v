module parser

import os
import v.flat

// TypeConstantScope lists what type constants can refer to in one module.
struct TypeConstantScope {
mut:
	names     map[string]bool        // `User.max_age`
	constants []flat.NodeId          // their declarations, in source order
	types     map[string]flat.NodeId // the types that the module declares
	aliases   map[string]string      // alias -> the name of the type it is declared as
	members   map[string]string      // `User.new` -> what the type already has under that name
}

// type_constant_name parses the rest of `const User.max_age` after the type name.
// The constant is stored as a module constant with an encoded name, so that every later
// stage handles it like any other one; lower_type_constants resolves its uses.
fn (mut p Parser) type_constant_name(owner string) string {
	p.next() // skip .
	name := p.expect_name_or_keyword()
	if p.prefs.is_fmt {
		return '${owner}.${name}'
	}
	p.module_features |= type_constant_feature
	return flat.encode_type_constant_name(owner, name)
}

// lower_type_constants replaces `User.max_age` and `mod.User.max_age` with the module
// constants that hold them. It runs after import discovery, when the declarations of every
// module are known, and does nothing in a program without type constants.
fn (mut p Parser) lower_type_constants() {
	mut declares := false
	for raw in p.a.file_node_ids {
		if p.a.nodes[raw].flags & type_constant_feature != 0 {
			declares = true
			break
		}
	}
	if !declares {
		return
	}
	mut scopes := map[string]TypeConstantScope{}
	mut file_modules := map[int]string{}
	mut dir_modules := map[string]string{}
	for raw in p.a.file_node_ids {
		file := p.a.nodes[raw]
		if file.kind != .file || file.children_count == 0 {
			continue
		}
		dir := os.dir(p.a.real_source_path(file.value))
		module_name := p.file_module_name(file)
		// The files of `main` can come from several directories.
		key := if module_name == 'main' { 'main' } else { '${dir}\n${module_name}' }
		file_modules[int(raw)] = key
		if module_name != 'main' {
			dir_modules[dir] = key
		}
		if module_name == 'builtin' {
			dir_modules['builtin'] = key
		}
		mut scope := scopes[key]
		for id in p.a.children_of(file) {
			p.collect_type_constants(id, mut scope)
		}
		scopes[key] = scope
	}
	for _, scope in scopes {
		p.check_type_constants(scope)
	}
	// The types that each file selects from an import over those of its own module.
	mut selected := map[int]map[string]bool{}
	for raw in p.a.file_node_ids {
		if key := file_modules[int(raw)] {
			names := p.selected_over_own_types(p.a.nodes[raw], scopes[key], scopes, dir_modules)
			if names.len > 0 {
				selected[p.a.nodes[raw].pos.id] = names.clone()
			}
		}
	}
	builtin_names := if key := dir_modules['builtin'] {
		visible_type_constants(scopes[key], '')
	} else {
		map[string]string{}
	}
	for raw in p.a.file_node_ids {
		key := file_modules[int(raw)] or { continue }
		file := p.a.nodes[raw]
		mut uses := visible_type_constants(scopes[key], '')
		if names := selected[file.pos.id] {
			p.remove_hidden_type_constants(names, scopes[key], selected, mut uses)
		}
		for name, target in builtin_names {
			if name !in uses {
				uses[name] = target
			}
		}
		for child in p.a.children_of(file) {
			p.collect_imported_type_constants(child, scopes, dir_modules, mut uses)
		}
		if uses.len == 0 {
			continue
		}
		for child in p.a.children_of(file) {
			p.lower_type_constant_uses(child, uses)
		}
	}
}

// selected_over_own_types returns the types that `file` selects with `import mod { User }` while
// another file of its module declares a type of that name.
fn (p &Parser) selected_over_own_types(file flat.Node, own &TypeConstantScope, scopes map[string]TypeConstantScope, dir_modules map[string]string) map[string]bool {
	mut names := map[string]bool{}
	mut pending := p.a.children_of(file).clone()
	for pending.len > 0 {
		id := pending.pop()
		if int(id) < 0 {
			continue
		}
		node := p.a.node(id)
		if node.kind in [.block, .comptime_if] {
			pending << p.a.children_of(node)
			continue
		}
		if node.kind != .import_decl || node.children_count == 0 {
			continue
		}
		dir := p.a.resolved_module_dirs[node.value] or { continue }
		imported := scopes[dir_modules[dir] or { continue }] or { continue }
		for child in p.a.children_of(node) {
			name := p.a.node(child).value
			own_id := own.types[name] or { continue }
			imported_id := imported.types[name] or { continue }
			if p.a.node(own_id).pos.id != file.pos.id && p.a.node(imported_id).op == .arrow {
				names[name] = true
			}
		}
	}
	return names
}

// remove_hidden_type_constants removes the constants of the module's own types `names` from the
// uses of a file that selects other types of those names. The constants that such a file declares
// stay.
fn (p &Parser) remove_hidden_type_constants(names map[string]bool, own &TypeConstantScope, selected map[int]map[string]bool, mut uses map[string]string) {
	mut kept := map[string]bool{}
	for id in own.constants {
		constant := p.a.node(id)
		owner, name := flat.decode_type_constant_name(constant.value) or { continue }
		if selecting := selected[constant.pos.id] {
			if owner in selecting {
				kept['${owner}.${name}'] = true
			}
		}
	}
	for name in uses.keys() {
		if name.all_before('.') in names && name !in kept {
			uses.delete(name)
		}
	}
}

fn (p &Parser) file_module_name(file flat.Node) string {
	for id in p.a.children_of(file) {
		if int(id) >= 0 && p.a.node(id).kind == .module_decl {
			return p.a.node(id).value
		}
	}
	return 'main'
}

// collect_type_constants also reads the declarations of selected `$if` branches.
fn (p &Parser) collect_type_constants(id flat.NodeId, mut scope TypeConstantScope) {
	if int(id) < 0 {
		return
	}
	node := p.a.node(id)
	match node.kind {
		.block, .comptime_if {
			for child in p.a.children_of(node) {
				p.collect_type_constants(child, mut scope)
			}
		}
		.const_decl {
			for child in p.a.children_of(node) {
				if owner, name := flat.decode_type_constant_name(p.a.node(child).value) {
					scope.names['${owner}.${name}'] = true
					scope.constants << child
				}
			}
		}
		.struct_decl, .interface_decl {
			scope.types[node.value] = id
		}
		.enum_decl {
			scope.types[node.value] = id
			for child in p.a.children_of(node) {
				scope.members['${node.value}.${p.a.node(child).value}'] = 'an enum value'
			}
		}
		.type_decl {
			scope.types[node.value] = id
			if node.integer_range() != '' {
				for member in ['min', 'max', 'range'] {
					scope.members['${node.value}.${member}'] = 'a range member'
				}
			} else if node.children_count == 0 && node.typ != 0 {
				scope.aliases[node.value] = node.typ_text()
			}
		}
		.fn_decl, .c_fn_decl {
			if receiver, method := flat.decode_static_type_method_name(node.value) {
				scope.members['${receiver.all_before('[')}.${method}'] = 'a static method'
			} else if node.value.contains('.') {
				receiver := node.value.all_before_last('.').all_before('[')
				scope.members['${receiver}.${node.value.all_after_last('.')}'] = 'a method'
			}
		}
		else {}
	}
}

fn (mut p Parser) check_type_constants(scope &TypeConstantScope) {
	for id in scope.constants {
		field := p.a.node(id)
		owner, name := flat.decode_type_constant_name(field.value) or { continue }
		if owner !in scope.types {
			p.module_error('unknown type `${owner}` of the constant `${owner}.${name}`: a type constant is declared in the module of its type',
				field.pos)
		} else if name in flat.type_metadata_members {
			p.module_error('`${owner}.${name}` cannot be a constant: `.${name}` is compile-time metadata of every type',
				field.pos)
		} else if member := scope.members['${owner}.${name}'] {
			p.module_error('`${owner}.${name}` is already ${member}', field.pos)
		}
	}
}

// visible_type_constants maps the spellings of the constants of a module, after `prefix`,
// to the names that hold them. An alias also has the constants of the type it names.
fn visible_type_constants(scope &TypeConstantScope, prefix string) map[string]string {
	mut uses := map[string]string{}
	if scope.names.len == 0 {
		return uses
	}
	for name, _ in scope.names {
		owner := name.all_before('.')
		uses[prefix + name] = prefix + flat.encode_type_constant_name(owner, name.all_after('.'))
	}
	for alias, _ in scope.aliases {
		mut target := alias
		for _ in 0 .. scope.aliases.len {
			target = scope.aliases[target] or { break }
			for name, _ in scope.names {
				if name.all_before('.') != target.all_before('[') {
					continue
				}
				member := name.all_after('.')
				if '${prefix}${alias}.${member}' !in uses {
					uses['${prefix}${alias}.${member}'] = prefix +
						flat.encode_type_constant_name(name.all_before('.'), member)
				}
			}
		}
	}
	return uses
}

fn (p &Parser) collect_imported_type_constants(id flat.NodeId, scopes map[string]TypeConstantScope, dir_modules map[string]string, mut uses map[string]string) {
	if int(id) < 0 {
		return
	}
	node := p.a.node(id)
	if node.kind in [.block, .comptime_if] {
		for child in p.a.children_of(node) {
			p.collect_imported_type_constants(child, scopes, dir_modules, mut uses)
		}
		return
	}
	if node.kind != .import_decl {
		return
	}
	dir := p.a.resolved_module_dirs[node.value] or { return }
	key := dir_modules[dir] or { return }
	alias := if node.typ == 0 { node.value.all_after_last('.') } else { node.typ_text() }
	imported := visible_type_constants(scopes[key], alias + '.')
	for name, target in imported {
		uses[name] = target
	}
	for child in p.a.children_of(node) {
		symbol := p.a.node(child).value
		for name, target in imported {
			bare := name.all_after('.')
			if bare.all_before('.') == symbol {
				uses[bare] = target
			}
		}
	}
}

fn (mut p Parser) lower_type_constant_uses(id flat.NodeId, uses map[string]string) {
	if int(id) < 0 {
		return
	}
	node := p.a.nodes[int(id)]
	// A fixed array type spells its length: `[Matrix.size]f64`.
	if node.typ != 0 {
		p.a.nodes[int(id)].typ = lower_type_constant_lengths(node.typ, uses)
	}
	if node.source_value != 0 {
		p.a.nodes[int(id)].source_value = lower_type_constant_lengths(node.source_value, uses)
	}
	if node.kind == .selector && node.children_count == 1 {
		if target := uses[p.type_constant_path(node)] {
			mut use := flat.Node{
				...node
				kind:           .ident
				value:          target.all_after('.')
				source_value:   0
				children_count: 0
			}
			if target.contains('.') {
				use.kind = .selector
				use.children_start = p.add_child(p.add_node(flat.Node{
					kind:  .ident
					value: target.all_before('.')
					pos:   node.pos
				}))
				use.children_count = 1
			}
			p.a.nodes[int(id)] = use
			return
		}
	}
	for i in 0 .. node.children_count {
		p.lower_type_constant_uses(p.a.child(&node, i), uses)
	}
}

// type_constant_path spells `User.max_age`, `mod.User.max_age` or `Box[int].capacity`,
// where the type arguments do not matter, as in the keys of `uses`.
fn (p &Parser) type_constant_path(node flat.Node) string {
	return match node.kind {
		.ident { node.value_text().all_before('[') }
		.index { p.type_constant_base_path(node) }
		.selector { '${p.type_constant_base_path(node)}.${node.value}' }
		else { '' }
	}
}

fn (p &Parser) type_constant_base_path(node flat.Node) string {
	if node.children_count == 0 || int(p.a.child(&node, 0)) < 0 {
		return ''
	}
	return p.type_constant_path(*p.a.child_node(&node, 0))
}

fn lower_type_constant_lengths(typ u32, uses map[string]string) u32 {
	if !flat.source_type_shape(typ).has(.bracketed) {
		return typ
	}
	text := flat.source_type_name(typ)
	mut out := ''
	mut start := 0
	mut i := 0
	for i < text.len {
		if !is_name_char(text[i]) {
			i++
			continue
		}
		name_start := i
		for i < text.len && (is_name_char(text[i]) || text[i] == `.`) {
			i++
		}
		if target := uses[text[name_start..i]] {
			out += text[start..name_start] + target
			start = i
		}
	}
	if start == 0 {
		return typ
	}
	return flat.source_type_id(out + text[start..])
}
