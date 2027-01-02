module types

import v.flat

// SelectedType is a type that an import selects while another file of the importing module
// declares a type of the same name.
struct SelectedType {
	alias     string // the name of its module in the importing file
	full_name string // the name that means this type in every file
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
// `declarations` has the top-level declarations of each file, and `selecting` the indexes of those
// with an import that selects a name.
fn qualify_shadowing_selective_imports(mut a flat.FlatAst, declarations [][]flat.NodeId, selecting []int) {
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
	for index in selecting {
		selected := take_shadowing_selections(mut a, declarations[index], modules[index], index, declared)
		if selected.len == 0 {
			continue
		}
		mut names := map[string]string{}
		for name, typ in selected {
			names[name] = typ.full_name
		}
		mut pending := declarations[index].filter(a.node(it).kind !in [.import_decl, .directive])
		for pending.len > 0 {
			id := pending.pop()
			if int(id) < 0 {
				continue
			}
			pending << a.children_of(a.node(id))
			qualify_selected_types_of_node(mut a, int(id), selected, names)
		}
	}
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
		mut kept := 0
		for i in 0 .. node.children_count {
			child := a.child(&node, i)
			name := a.node(child).value
			own := declared['${module_name}.${name}'] or { DeclaredType{} }
			imported := declared['${node.value}.${name}'] or { DeclaredType{} }
			// The checker reports a type of the same file, a name that is selected twice, and a
			// private type. An expression cannot use a module that is imported as `_`.
			if own.files.len > 0 && index !in own.files && selections[name] == 1 && imported.is_pub
				&& alias != '_' {
				// Another import of the file can have the full name of the module.
				other := imports.any(a.node(it).typ_text() == node.value.all_before('.')
					&& a.node(it).value != node.value)
				if !other && alias != node.value {
					a.full_import_types['${file}\x00${node.value}'] = true
				}
				selected[name] = SelectedType{
					alias:     alias
					full_name: if other { '${alias}.${name}' } else { '${node.value}.${name}' }
				}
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

// qualify_selected_types_of_node writes the full names of the types that the node `id` names. Its
// texts can be read in the context of another file, which has no such import.
fn qualify_selected_types_of_node(mut a flat.FlatAst, id int, selected map[string]SelectedType, names map[string]string) {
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
		if found := selected[node.value] {
			base := a.add_node(flat.Node{
				kind:  .ident
				value: found.alias
				pos:   node.pos
			})
			a.nodes[id].kind = .selector
			a.nodes[id].children_start = flat.child_count(a.children.len)
			a.nodes[id].children_count = 1
			a.children << base
		}
		return
	}
	// The value of an embedded field is its type, and that of a method starts with its receiver.
	if node.kind in [.comptime_if, .sql_expr]
		|| (node.kind == .field_decl && node.value == flat.source_type_name(node.typ))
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
	args := node.call_type_args()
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
// after a dot belongs to another module, and one in quotes is not a type.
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
			if before.ends_with('.') && !before.ends_with('...') {
				continue
			}
			full += text[done..start] + name.replace('.', separator)
			done = i
		}
	}
	return if done == 0 { text } else { full + text[done..] }
}
