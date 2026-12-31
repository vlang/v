module types

import v.flat

// name_shared_imports_in_full writes the full path of a module in each type of the program that
// uses a constant or an enum value of it as an array length, `[zone.limit]u8`, through a name
// that means different modules in the program. The text of a type is also read in other files,
// where the imports give such a name another meaning. A name that stays in a type is then the
// full path of the module, as in `[zone.limit]u8` for a module at the top of the project.
pub fn name_shared_imports_in_full(mut a flat.FlatAst) {
	file_ids := if a.file_node_ids.len > 0 && !a.file_index_incomplete {
		a.file_node_ids.map(int(it))
	} else {
		[]int{len: a.nodes.len, init: index}.filter(a.nodes[it].kind == .file)
	}
	mut modules := []string{}
	mut meanings := map[string]string{}
	a.shared_import_names.clear()
	for file_id in file_ids {
		for i in 0 .. a.nodes[file_id].children_count {
			node := a.child_node(&a.nodes[file_id], i)
			if node.kind == .module_decl {
				modules << node.value
			} else if node.kind == .import_decl {
				alias := node.typ_text()
				if meanings[alias] or { node.value } != node.value {
					a.shared_import_names[alias] = true
				}
				meanings[alias] = node.value
			}
		}
	}
	// The files of a module can also use its last name without an import.
	for module_name in modules {
		alias := module_name.all_after_last('.')
		if meanings[alias] or { module_name } != module_name {
			a.shared_import_names[alias] = true
		}
	}
	if a.shared_import_names.len == 0 {
		return
	}
	for file_id in file_ids {
		mut names := map[string]string{}
		mut own_name := map[string]string{}
		mut roots := []flat.NodeId{}
		for i in 0 .. a.nodes[file_id].children_count {
			id := a.child(&a.nodes[file_id], i)
			node := a.node(id)
			if node.kind == .import_decl {
				alias := node.typ_text()
				if a.shared_import_names[alias] {
					names[alias] = node.value
				}
			} else if node.kind == .module_decl {
				// An import comes before the name of the own module.
				short := node.value.all_after_last('.')
				if a.shared_import_names[short] {
					own_name[short] = node.value
				}
			} else {
				roots << id
			}
		}
		for alias, _ in names {
			own_name.delete(alias)
		}
		if names.len == 0 && own_name.len == 0 {
			continue
		}
		mut known := map[u32]u32{}
		for roots.len > 0 {
			id := roots.pop()
			if int(id) < 0 {
				continue
			}
			node := a.nodes[int(id)]
			for i in 0 .. node.children_count {
				child_id := a.child(&node, i)
				if node.kind == .index && i > 0 {
					name_own_type_argument_in_full(mut a, child_id, own_name)
				}
				roots << child_id
			}
			typ := type_with_full_module_names(node.typ, names, own_name, mut known)
			if typ != node.typ {
				a.nodes[int(id)].typ = typ
			}
			value := type_with_full_module_names(node.source_value, names, own_name, mut known)
			if value != node.source_value {
				a.nodes[int(id)].set_source_value_id(value)
			}
			args := node.call_type_args()
			full_args := args.map(type_with_full_module_names(it, names, own_name, mut known))
			if full_args != args {
				a.nodes[int(id)].set_call_type_args(full_args)
			}
		}
	}
}

// name_own_type_argument_in_full makes `zone.State` in the brackets of `f[zone.State]()` a type with
// the full path of the own module of the file.
fn name_own_type_argument_in_full(mut a flat.FlatAst, id flat.NodeId, own_name map[string]string) {
	if int(id) < 0 {
		return
	}
	node := a.nodes[int(id)]
	if node.kind != .selector || node.children_count != 1 || node.value.len == 0
		|| !node.value[0].is_capital() {
		return
	}
	base := a.child_node(&node, 0)
	if base.kind != .ident {
		return
	}
	module_name := own_name[base.value] or { return }
	a.nodes[int(id)] = flat.Node{
		kind:         .ident
		source_value: flat.source_type_id('${module_name}.${node.value}')
		pos:          node.pos
	}
}

// type_with_full_module_names returns the type `type_id` with the full path of the modules of
// `names` in the array lengths, and of the own module of the file, `own_name`, everywhere.
fn type_with_full_module_names(type_id u32, names map[string]string, own_name map[string]string, mut known map[u32]u32) u32 {
	if type_id == 0 {
		return 0
	}
	shape := flat.source_type_shape(type_id)
	if !shape.has(.dotted) || (own_name.len == 0 && !shape.has(.bracketed)) {
		return type_id
	}
	if full_id := known[type_id] {
		return full_id
	}
	full_id := type_with_full_modules(type_with_full_modules(type_id, names, false), own_name, true)
	known[type_id] = full_id
	return full_id
}

// type_with_full_modules returns the type `type_id` with the full path of the modules of `names`:
// in the array lengths, and `with_types` also in the names of types.
pub fn type_with_full_modules(type_id u32, names map[string]string, with_types bool) u32 {
	text := flat.source_type_name(type_id)
	mut full := ''
	mut done := 0
	mut i := 0
	for i < text.len {
		start := i
		for i < text.len && (text[i].is_alnum() || text[i] in [`_`, `.`]) {
			i++
		}
		if i == start {
			i++
			continue
		}
		alias, name := text[start..i].split_once('.') or { continue }
		// Types have a capital: `alias.limit` is a constant, and `alias.Level.low` an enum value.
		if !with_types && (name.len == 0 || name[0].is_capital() != name.contains('.')) {
			continue
		}
		module_name := names[alias] or { continue }
		full += text[done..start] + module_name
		done = start + alias.len
	}
	return if done == 0 { type_id } else { flat.source_type_id(full + text[done..]) }
}
