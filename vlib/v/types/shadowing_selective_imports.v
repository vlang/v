module types

import v.flat

// SelectedType is a type that an import selects while another file of the importing module
// declares a type of the same name.
struct SelectedType {
	module_name   string // the name of its module in an expression, see flat.import_marker_name
	declared_name string // its name with the module that declares it
	full_name     string // the name that means this type in every file
}

// DeclaredType is what the top-level declarations of a program say about the types of one name.
struct DeclaredType {
mut:
	files  []int // the indexes of the files that declare it
	is_pub bool
	// An attribute, `@[attribute] struct Skip {}`.
	is_attribute bool
}

// qualify_shadowing_selective_imports writes the types that `import mod { Item }` selects with the
// name of their module, `mod.Item`, in each file that does so while another file of its own module
// declares a type `Item`, and takes `Item` out of the import. The import wins in its file, and the
// other files keep the type of the module. Every later stage, and every other file that reads the
// text of a type of this one, then sees a name that means one type only.
//
// The result is the tree that the parser builds for the qualified names, but for the few constructs
// in which only the unqualified name works, see QualifiedFile.
//
// `declarations` has the top-level declarations of each file of `file_ids`, and `selecting` the
// indexes of those with an import that selects a name.
fn qualify_shadowing_selective_imports(mut a flat.FlatAst, file_ids []int, declarations [][]flat.NodeId, selecting []int) {
	mut wanted := map[string]bool{}
	for index in selecting {
		for id in declarations[index] {
			node := a.node(id)
			if node.kind != .import_decl {
				continue
			}
			for child in a.children_of(node) {
				name := a.node(child).value
				if name.len > 0 && name[0].is_capital() {
					wanted[name] = true
				}
			}
		}
	}
	if wanted.len == 0 {
		return
	}
	mut declared := map[string]DeclaredType{}
	mut modules := []string{len: declarations.len, init: 'main'}
	for index, ids in declarations {
		for id in ids {
			node := a.node(id)
			if node.kind == .module_decl {
				modules[index] = node.value
			} else if node.kind in [.struct_decl, .enum_decl, .type_decl, .interface_decl]
				&& wanted[node.value] {
				name := '${modules[index]}.${node.value}'
				mut typ := declared[name] or { DeclaredType{} }
				typ.files << index
				typ.is_pub = typ.is_pub || node.op == .arrow
				// The attributes of a declaration are in a node of their own, which follows it.
				attributes := a.node(flat.NodeId(int(id) + 1))
				if attributes.value == '@attributes:${int(id)}'
					&& 'attribute' in attributes.generic_params() {
					typ.is_attribute = true
				}
				declared[name] = typ
			}
		}
	}
	mut files := []QualifiedFile{}
	// Read the imports of every file before they lose the names of the selected types.
	imported_statics := if selecting.any(declares_static_method_of(a, declarations[it], wanted)) {
		static_methods(a, declarations, modules)
	} else {
		StaticMethods{}
	}
	// The static methods that the files declare for the types that they select, which are methods
	// of the module: `other.Item.parse`. A method of the selected type itself comes first.
	mut own_statics := map[string]bool{}
	for index in selecting {
		selected := take_shadowing_selections(mut a, declarations[index], modules[index], index, declared)
		if selected.len == 0 {
			continue
		}
		for id in declarations[index] {
			node := a.node(id)
			if node.kind == .fn_decl && node.is_static_type_method() {
				receiver, _ := flat.decode_static_type_method_name(node.value) or { continue }
				if receiver in selected {
					own_statics['${modules[index]}.${node.value}'] = true
				}
			}
		}
		// A file is its marker, its nodes and its own node. The anonymous types among the nodes
		// are not in the tree of the file.
		files << QualifiedFile{
			first:       file_ids[index - 1] + 1
			last:        file_ids[index]
			roots:       declarations[index]
			module_name: modules[index]
			selected:    selected
		}
	}
	for file in files {
		file.qualify(mut a, own_statics, imported_statics)
	}
}

fn declares_static_method_of(a &flat.FlatAst, ids []flat.NodeId, types map[string]bool) bool {
	for id in ids {
		node := a.node(id)
		if node.kind == .fn_decl && node.is_static_type_method() {
			receiver, _ := flat.decode_static_type_method_name(node.value) or { continue }
			if receiver in types {
				return true
			}
		}
	}
	return false
}

// StaticMethods has the static methods of a program, and its aliases, which have those of their
// targets too. All names are full.
struct StaticMethods {
mut:
	methods map[string]bool
	aliases map[string]string
}

fn static_methods(a &flat.FlatAst, declarations [][]flat.NodeId, modules []string) StaticMethods {
	mut found := StaticMethods{}
	for index, ids in declarations {
		mut imports := map[string]string{}
		mut selected := map[string]string{}
		for id in ids {
			node := a.node(id)
			match node.kind {
				.import_decl {
					imports[node.typ_text()] = node.value
					for child in a.children_of(node) {
						selected[a.node(child).value] = '${node.value}.${a.node(child).value}'
					}
				}
				.fn_decl {
					if node.is_static_type_method() {
						found.methods['${modules[index]}.${node.value}'] = true
					}
				}
				.type_decl {
					// Sum types have children. An alias of an instance of a generic type does not
					// have the methods of that type.
					target := node.typ_text()
					if node.children_count == 0 && target.len > 0 && !target.contains('[') {
						alias, name := target.split_once('.') or { '', target }
						found.aliases['${modules[index]}.${node.value}'] = if alias.len > 0 {
							'${imports[alias] or { alias }}.${name}'
						} else {
							selected[name] or { '${modules[index]}.${name}' }
						}
					}
				}
				else {}
			}
		}
	}
	return found
}

fn (statics &StaticMethods) has(type_name string, method string) bool {
	mut name := type_name
	// An alias of itself is an error that the checker reports.
	for _ in 0 .. 64 {
		if flat.encode_static_type_method_name(name, method) in statics.methods {
			return true
		}
		name = statics.aliases[name] or { return false }
	}
	return false
}

// QualifiedFile is a file with types to qualify.
struct QualifiedFile {
	first       int           // its first node
	last        int           // the node after its last one
	roots       []flat.NodeId // its declarations
	module_name string
	selected    map[string]SelectedType
}

fn (file &QualifiedFile) qualify(mut a flat.FlatAst, own_statics map[string]bool, imported_statics StaticMethods) {
	mut names := map[string]string{}
	for name, typ in file.selected {
		names[name] = typ.full_name
	}
	ids := file.node_ids(a)
	mut kept := map[int]bool{}
	mut operands := map[int]bool{}
	mut patterns := map[int]bool{}
	for id in ids {
		node := a.nodes[id]
		match node.kind {
			.import_decl {
				for child in a.children_of(&node) {
					kept[int(child)] = true
				}
			}
			.selector {
				base := int(a.child(&node, 0))
				if own_statics.len > 0 && base >= 0 && a.nodes[base].kind == .ident {
					name := a.nodes[base].value
					typ := file.selected[name] or { continue }
					if own_statics['${file.module_name}.${flat.encode_static_type_method_name(name, node.value)}']
						&& !imported_statics.has(typ.declared_name, node.value) {
						kept[base] = true
					}
				}
			}
			.string_literal {
				// `$zero(Item)` and `$new(Item)` have a type operand, not an expression.
				if node.children_count == 1 && node.value in ['__v_comptime_zero', '__v_comptime_new'] {
					operands[int(a.child(&node, 0))] = true
				}
			}
			.match_branch {
				for i in 0 .. node.value.int() {
					patterns[int(a.child(&node, i))] = true
				}
			}
			else {}
		}
	}
	for id in ids {
		node := a.nodes[id]
		if id in kept || node.kind in [.import_decl, .module_decl, .directive] {
			continue
		}
		if node.kind == .ident && id in operands && node.value in names {
			a.nodes[id].set_source_value_id(flat.source_type_id(names[node.value]))
			continue
		}
		if id in patterns && file.qualify_pattern(mut a, id, names) {
			continue
		}
		file.qualify_node(mut a, id, names)
	}
}

// node_ids returns the nodes of the file, with those that the parser added for it after the nodes of
// all the files, such as the checks of invariants and ranges.
fn (file &QualifiedFile) node_ids(a &flat.FlatAst) []int {
	mut ids := []int{len: file.last - file.first, init: file.first + index}
	mut added := map[int]bool{}
	mut pending := file.roots.clone()
	for pending.len > 0 {
		id := int(pending.pop())
		if id < 0 || id in added {
			continue
		}
		if id < file.first || id >= file.last {
			added[id] = true
			ids << id
		}
		pending << a.children_of(a.node(flat.NodeId(id)))
	}
	return ids
}

// qualify_pattern writes the type of a match branch, `Item` or `Box[int]`, as the parser does for a
// qualified one: as a member of the module.
fn (file &QualifiedFile) qualify_pattern(mut a flat.FlatAst, id int, names map[string]string) bool {
	node := a.nodes[id]
	if node.kind != .ident || node.source_value == 0 {
		return false
	}
	mut member := node.value_text()
	typ := file.selected[member.all_before('[')] or { return false }
	if bracket := member.index('[') {
		member = member[..bracket] + qualified_selected_types_text(member[bracket..], names, '.')
	}
	_, canonical := a.intern_text(member)
	make_module_member(mut a, id, typ.module_name, canonical)
	return true
}

// make_module_member makes the node `id` what `mod.Item` is in an expression. A local variable can
// have the name `mod`, so the module has a name that the source cannot spell.
fn make_module_member(mut a flat.FlatAst, id int, module_name string, member string) {
	base := a.add_node(flat.Node{
		kind:  .ident
		value: module_name
		pos:   a.nodes[id].pos
	})
	a.nodes[id].kind = .selector
	a.nodes[id].source_value = 0
	a.nodes[id].value = member
	a.nodes[id].children_start = flat.child_count(a.children.len)
	a.nodes[id].children_count = 1
	a.children << base
}

// take_shadowing_selections removes the types that hide one of another file of the module from the
// imports of the file `index`, and returns them. An import keeps the name of an attribute too:
// `@[Skip]` and the reflection on it have the name as written.
fn take_shadowing_selections(mut a flat.FlatAst, ids []flat.NodeId, module_name string, index int, declared map[string]DeclaredType) map[string]SelectedType {
	imports := ids.filter(a.node(it).kind == .import_decl)
	file := if source := a.source_files[a.node(imports[0]).pos.id] { source.name } else { '' }
	mut selections := map[string]int{}
	for id in imports {
		for child in a.children_of(a.node(id)) {
			selections[a.node(child).value]++
		}
	}
	mut selected := map[string]SelectedType{}
	for id in imports {
		node := a.nodes[int(id)]
		alias := node.typ_text()
		// Another import of the file can have the full name of the module.
		other := imports.any(a.node(it).typ_text() == node.value.all_before('.')
			&& a.node(it).value != node.value)
		mut kept := 0
		for i in 0 .. node.children_count {
			child := a.child(&node, i)
			name := a.node(child).value
			own := declared['${module_name}.${name}'] or { DeclaredType{} }
			imported := declared['${node.value}.${name}'] or { DeclaredType{} }
			// The checker reports a type of the same file, a name that is selected twice, and a
			// private type.
			if own.files.len > 0 && index !in own.files && selections[name] == 1 && imported.is_pub
				&& !(alias == '_' && other) {
				a.full_import_types['${file}\x00${node.value}'] = true
				selected[name] = SelectedType{
					module_name:   flat.import_marker_name(alias)
					declared_name: '${node.value}.${name}'
					full_name:     if other {
						'${alias}.${name}'
					} else {
						'${node.value}.${name}'
					}
				}
				a.selected_type_names['${file}\x00${name}'] = selected[name].full_name
				if !imported.is_attribute {
					continue
				}
			}
			a.children[node.children_start + kept] = child
			kept++
		}
		a.nodes[int(id)].children_count = flat.child_count(kept)
	}
	return selected
}

// qualify_node writes the full names of the types that the node `id` names. Its texts can be read
// in the context of another file, which has no such import.
fn (file &QualifiedFile) qualify_node(mut a flat.FlatAst, id int, names map[string]string) {
	node := a.nodes[id]
	typ := qualified_selected_type(node.typ, names)
	if typ != node.typ {
		a.nodes[id].typ = typ
	}
	source_value := qualified_selected_type(node.source_value, names)
	if source_value != node.source_value {
		a.nodes[id].set_source_value_id(source_value)
	}
	if node.kind == .ident {
		if found := file.selected[node.value] {
			make_module_member(mut a, id, found.module_name, node.value)
		}
		return
	}
	// An embedded interface has no type but its name, and the name of a method starts with its
	// receiver. An embedded field keeps the name of its type without the module.
	if node.kind in [.comptime_if, .sql_expr]
		|| (node.kind == .interface_field && node.op != .dot && node.typ == 0)
		|| (node.kind == .fn_decl && !node.is_static_type_method()) {
		separator := if node.kind == .sql_expr { ' . ' } else { '.' }
		value := qualified_selected_types_text(node.value, names, separator)
		if value != node.value {
			_, canonical := a.intern_text(value)
			a.nodes[id].value = canonical
		}
	}
	if node.payload == 0 {
		return
	}
	params := node.generic_params()
	if node.kind == .comptime_if && params.len > 2 && params[0] == '__v_comptime_match' {
		// The patterns of a `$match`, after its operand.
		mut full_params := params[..2].clone()
		full_params << params[2..].map(qualified_selected_types_text(it, names, '.'))
		a.nodes[id].set_generic_params(full_params)
	}
	args := a.nodes[id].call_type_args()
	full_args := args.map(qualified_selected_type(it, names))
	if full_args != args {
		a.nodes[id].set_call_type_args(full_args)
	}
	constraints := node.generic_constraint_ids()
	full_constraints := constraints.map(qualified_selected_type(it, names))
	if full_constraints != constraints {
		a.nodes[id].set_generic_params_and_constraint_ids(node.generic_params(), full_constraints)
	}
	backing_type := node.enum_backing_type_id()
	full_backing_type := qualified_selected_type(backing_type, names)
	if full_backing_type != backing_type {
		a.nodes[id].set_enum_backing_type_id(full_backing_type)
	}
}

fn qualified_selected_type(type_id u32, names map[string]string) u32 {
	if type_id == 0 {
		return 0
	}
	text := flat.source_type_name(type_id)
	full := qualified_selected_types_text(text, names, '.')
	return if full == text { type_id } else { flat.source_type_id(full) }
}

// qualified_selected_types_text returns `text` with the full names of the types of `names`. A name
// after a dot belongs to another module, one in quotes is not a type, and one after `@` is a part of
// the name of a type constant, `max@of@Item`.
fn qualified_selected_types_text(text string, names map[string]string, separator string) string {
	mut full := ''
	mut done := 0
	mut quote := u8(0)
	mut i := 0
	for i < text.len {
		start := i
		for i < text.len && (text[i].is_alnum() || text[i] == `_`) {
			i++
		}
		if i == start {
			if quote != 0 {
				if text[i] == quote {
					quote = 0
				} else if text[i] == `\\` {
					i++
				}
			} else if text[i] in [`'`, `"`, `\``] {
				quote = text[i]
			}
			i++
			continue
		}
		if quote != 0 {
			continue
		}
		if name := names[text[start..i]] {
			before := text[..start].trim_right(' ')
			if before.ends_with('@') || (before.ends_with('.') && !before.ends_with('...')) {
				continue
			}
			full += text[done..start] + name.replace('.', separator)
			done = i
		}
	}
	return if done == 0 { text } else { full + text[done..] }
}
