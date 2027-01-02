module types

import v.flat

// name_shared_imports_in_full writes the full path of a module in each type of the program that
// uses a constant or an enum value of it as an array length, `[zone.limit]u8`, through a name
// that means different modules in the program. The text of a type is also read in other files,
// where the imports give such a name another meaning. A name that stays in a type is then the
// full path of the module, as in `[zone.limit]u8` for a module at the top of the project.
// It also writes the full names of the types that an import selects and another file of the
// importing module hides, see qualify_shadowing_selective_imports.
pub fn name_shared_imports_in_full(mut a flat.FlatAst) {
	file_ids := if a.file_node_ids.len > 0 && !a.file_index_incomplete {
		a.file_node_ids.map(int(it))
	} else {
		[]int{len: a.nodes.len, init: index}.filter(a.nodes[it].kind == .file)
	}
	mut modules := []string{}
	mut meanings := map[string]string{}
	mut declarations := [][]flat.NodeId{cap: file_ids.len}
	mut selecting := []int{}
	mut inactive := []bool{}
	a.shared_import_names.clear()
	for file_index, file_id in file_ids {
		ids := top_level_declarations(a, a.nodes[file_id], mut inactive)
		declarations << ids
		for id in ids {
			node := a.node(id)
			if node.kind == .module_decl {
				modules << node.value
			} else if node.kind == .import_decl {
				alias := node.typ_text()
				if meanings[alias] or { node.value } != node.value {
					a.shared_import_names[alias] = true
				}
				meanings[alias] = node.value
				if node.children_count > 0 && (selecting.len == 0 || selecting.last() != file_index) {
					selecting << file_index
				}
			}
		}
	}
	qualify_shadowing_selective_imports(mut a, file_ids, declarations, selecting)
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
	for ids in declarations {
		mut names := map[string]string{}
		mut roots := []flat.NodeId{}
		for id in ids {
			node := a.node(id)
			if node.kind == .import_decl {
				alias := node.typ_text()
				if a.shared_import_names[alias] {
					names[alias] = node.value
				}
			} else if node.kind == .module_decl {
				// An import, which comes later, replaces the name of the own module.
				short := node.value.all_after_last('.')
				if a.shared_import_names[short] {
					names[short] = node.value
				}
			} else {
				roots << id
			}
		}
		if names.len == 0 {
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
				roots << a.child(&node, i)
			}
			typ := type_with_full_module_names(node.typ, names, mut known)
			if typ != node.typ {
				a.nodes[int(id)].typ = typ
			}
			value := type_with_full_module_names(node.source_value, names, mut known)
			if value != node.source_value {
				a.nodes[int(id)].set_source_value_id(value)
			}
			args := node.call_type_args()
			full_args := args.map(type_with_full_module_names(it, names, mut known))
			if full_args != args {
				a.nodes[int(id)].set_call_type_args(full_args)
			}
		}
	}
}

// top_level_declarations returns the declarations of a file node, also those of the `$if` branches
// that this build uses. `inactive` is filled for the first `$if` that the parser left undecided.
fn top_level_declarations(a &flat.FlatAst, node &flat.Node, mut inactive []bool) []flat.NodeId {
	mut ids := []flat.NodeId{cap: int(node.children_count)}
	for id in a.children_of(node) {
		if int(id) < 0 || (inactive.len > 0 && inactive[int(id)]) {
			continue
		}
		child := a.node(id)
		if child.kind == .comptime_if && inactive.len == 0 {
			inactive = TypeChecker.new(a).inactive_top_level_comptime_nodes()
			if inactive.len == 0 {
				inactive = []bool{len: a.nodes.len}
			}
		}
		if child.kind in [.comptime_if, .block] {
			ids << top_level_declarations(a, child, mut inactive)
		} else {
			ids << id
		}
	}
	return ids
}

// type_with_full_module_names returns the type `type_id` with the full path of the modules of
// `names` in the array lengths.
fn type_with_full_module_names(type_id u32, names map[string]string, mut known map[u32]u32) u32 {
	if type_id == 0 {
		return 0
	}
	shape := flat.source_type_shape(type_id)
	if !shape.has(.dotted) || !shape.has(.bracketed) {
		return type_id
	}
	if full_id := known[type_id] {
		return full_id
	}
	full_id := type_with_full_modules(type_id, names, false)
	known[type_id] = full_id
	return full_id
}

// type_with_full_modules returns the type `type_id` with the full path of the modules of `names`:
// in the array lengths, and `with_types` also in the names of types.
pub fn type_with_full_modules(type_id u32, names map[string]string, with_types bool) u32 {
	if names.len == 0 {
		return type_id
	}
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

// register_own_names_as_imports lets the later stages find the module that a file means by its own
// last name, when an import of other files has that name too: the file does not have the import.
fn (mut tc TypeChecker) register_own_names_as_imports() {
	if tc.a.shared_import_names.len == 0 {
		return
	}
	for file, module_name in tc.file_modules {
		short := module_name.all_after_last('.')
		key := file_import_key(file, short)
		own := '${module_name}.${short}'
		if tc.a.shared_import_names[short] && key !in tc.file_imports && own !in tc.const_types
			&& own !in tc.global_names {
			tc.file_imports[key] = module_name
		}
	}
}
