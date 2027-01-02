module types

import v.flat

// FieldOwnerScan proves which struct fields are the only owner of their value, for a field type
// that a FieldDropScan blocks. It only needs to know the uses of one field, and not each use of
// its type: the field owns its value if every write stores a copy or a new value, and every read
// copies the value or only takes a number from it. A use that the scan does not know blocks the
// field.
struct FieldOwnerScan {
mut:
	fields []FieldOwner
	// structs has the types of `fields`: bit `i` of its masks is for fields[i].
	structs FieldDropScan
	blocked u64
	// foreign has the fields that a generic function of a module that cannot name the struct can
	// reach by name.
	foreign u64
	// foreign_fns has the names of these generic functions, and of the ones that pass a parameter
	// on to them.
	foreign_fns map[string]bool
	// foreign_args has the fields that a call passes to such a function.
	foreign_args  u64
	is_manualfree bool
	// locals has the fields that the variables of the current function lead to.
	locals       u64
	has_template bool
	walked       map[int]bool
	// names has the names of the structs, and of the fields, functions and constants whose type
	// leads directly to one. Code that uses none of them only has the structs that it is given.
	names map[string]u64
}

struct FieldOwner {
	name   string
	typ    Type
	assign []int
}

// ownership_prepare_field_owners records in field_drop_owned the assignments to such a field.
fn (mut tc TypeChecker) ownership_prepare_field_owners() {
	tc.ownership.field_drop_owned = map[int]bool{}
	mut scan := FieldOwnerScan{}
	mut assigns := map[string][]int{}
	for id, name in tc.ownership.field_drop_assigns {
		node := tc.a.node(flat.NodeId(id))
		if tc.ownership.field_drop_types[name] || node.kind !in [.assign, .selector_assign]
			|| node.children_count != 2 {
			continue
		}
		lhs := tc.a.child_node(node, 0)
		if lhs.kind != .selector || lhs.children_count != 1 { continue }
		owner := unalias_type(unwrap_all_pointers(tc.field_drop_type(tc.a.child(lhs, 0))))
		if owner !is Struct { continue }
		owner_id := owner.source_type_id()
		if owner_id in tc.unions || ownership_generic_base_type_name(owner_id) != owner_id {
			continue
		}
		key := '${owner_id}.${lhs.value}'
		if key !in assigns {
			field := tc.struct_fields_for_type(owner_id).filter(it.name == lhs.value)
			if scan.fields.len == 64 || field.len != 1 || field[0].is_embed
				|| unalias_type(field[0].typ) !is Struct {
				continue
			}
			scan.fields << FieldOwner{
				name: lhs.value
				typ:  field[0].typ
			}
			scan.structs.types << owner_id
		}
		assigns[key] << id
	}
	if scan.fields.len == 0 { return }
	tc.field_drop_note_declarations(mut scan.structs)
	for i, name in scan.structs.types {
		scan.names[flat.source_type_name(name).all_after_last('.')] |= u64(1) << u32(i)
	}
	for _, fields in tc.structs {
		for field in fields {
			mask := tc.field_owner_direct(mut scan, field.typ)
			if mask != 0 { scan.names[field.name] |= mask }
		}
	}
	for name, typ in tc.fn_ret_types {
		mask := tc.field_owner_direct(mut scan, typ)
		if mask != 0 { scan.names[name.all_after_last('.')] |= mask }
	}
	for i, field in scan.fields {
		mask := u64(1) << u32(i)
		for name, fields in tc.structs {
			for other in fields {
				// A struct that holds the struct of the field can be copied as a whole.
				if tc.field_drop_held(mut scan.structs, other.typ) & mask != 0 {
					scan.blocked |= mask
				}
				if other.has_default && name == scan.structs.types[i] && other.name == field.name {
					scan.blocked |= mask
				}
			}
		}
		// Two values can hold the same raw pointer, unless a copy of the type copies its target.
		if !tc.field_drop_zero_is_new(field.typ, 0) || !tc.field_drop_clone_is_deep(field.typ, 0) {
			scan.blocked |= mask
		}
	}
	for _, typ in tc.const_types {
		scan.blocked |= tc.field_drop_held(mut scan.structs, typ)
	}
	saved_file := tc.cur_file
	saved_module := tc.cur_module
	for {
		known := scan.foreign_fns.len
		for idx in tc.top_level_idx {
			node := tc.a.node(flat.NodeId(idx))
			if node.kind == .fn_decl && tc.field_owner_is_generic(node)
				&& (!tc.field_drop_module_sees(scan.structs, node)
					|| tc.field_owner_calls_foreign(scan, flat.NodeId(idx), tc.field_owner_params(node), true)) {
				scan.foreign_fns[node.value.all_after_last('.')] = true
			}
		}
		if scan.foreign_fns.len == known { break }
	}
	for idx in tc.top_level_idx {
		node := tc.a.node(flat.NodeId(idx))
		if file := tc.a.source_files[node.pos.id] { tc.enter_file(file.name) }
		tc.field_owner_walk_declaration(mut scan, flat.NodeId(idx), node)
	}
	tc.cur_file = saved_file
	tc.cur_module = saved_module
	scan.blocked |= scan.foreign & scan.foreign_args
	for i, field in scan.fields {
		if scan.blocked & (u64(1) << u32(i)) == 0 {
			for id in assigns['${scan.structs.types[i]}.${field.name}'] {
				tc.ownership.field_drop_owned[id] = true
			}
		}
	}
}

// field_owner_calls_foreign reports a call of `module.name()` in a generic body, where `name` is a
// generic function that can reach the fields by name. With `of_params` it is a call that only gets
// parameters, and else a call that gets another value.
fn (tc &TypeChecker) field_owner_calls_foreign(scan &FieldOwnerScan, id flat.NodeId, params []string, of_params bool) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind == .call && node.children_count > 0 {
		mut callee := tc.a.child_node(node, 0)
		for callee.kind == .index && callee.children_count > 0 {
			callee = tc.a.child_node(callee, 0)
		}
		if scan.foreign_fns[callee.value.all_after_last('.')] {
			mut only_params := callee.kind != .selector || callee.children_count == 0
				|| tc.field_owner_is_param(tc.a.child(callee, 0), params)
			for i in 1 .. node.children_count {
				only_params = only_params
					&& tc.field_owner_is_param(tc.call_arg_value(tc.a.child(node, i)), params)
			}
			if only_params == of_params { return true }
		}
	}
	return tc.a.children_of(node).any(tc.field_owner_calls_foreign(scan, it, params, of_params))
}

fn (tc &TypeChecker) field_owner_params(node &flat.Node) []string {
	return tc.a.children_of(node).filter(tc.a.node(it).kind == .param).map(tc.a.node(it).value)
}

// field_owner_is_param reports whether `id` is a parameter or a part of one.
fn (tc &TypeChecker) field_owner_is_param(id flat.NodeId, params []string) bool {
	mut value := tc.ownership_unwrap_expr(id)
	for tc.valid_node_id(value) {
		node := tc.a.node(value)
		if node.kind == .ident { return node.value in params }
		if node.children_count == 0 || !(node.kind in [.selector, .index, .paren]
			|| (node.kind == .block && node.children_count == 1)
			|| (node.kind == .prefix && node.op in [.amp, .mul])) {
			return false
		}
		value = tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	return false
}

fn (mut tc TypeChecker) field_owner_walk_declaration(mut scan FieldOwnerScan, id flat.NodeId, node &flat.Node) {
	if scan.walked[int(id)] { return }
	scan.walked[int(id)] = true
	if node.kind == .file {
		for child in tc.a.children_of(node) {
			if tc.valid_node_id(child) {
				tc.field_owner_walk_declaration(mut scan, child, tc.a.node(child))
			}
		}
		return
	}
	sees := tc.field_drop_module_sees(scan.structs, node)
	if node.kind == .fn_decl && tc.field_owner_is_generic(node) {
		// The expressions of a generic body are not checked, so only their names are known.
		if sees {
			tc.field_owner_check_template(mut scan, id, tc.field_owner_params(node))
		} else {
			scan.foreign |= tc.field_owner_named(scan, id, tc.field_owner_params(node))
		}
		return
	}
	if !sees { return }
	scan.is_manualfree = node.kind == .fn_decl && tc.declaration_has_attribute(id, 'manualfree')
	if node.kind == .fn_decl {
		scan.locals = 0
		scan.has_template = false
		for child in tc.a.children_of(node) {
			if tc.a.node(child).kind == .param {
				scan.locals |= tc.field_owner_direct(mut scan, tc.parse_type(tc.a.node(child).typ))
			}
		}
	}
	tc.field_owner_walk(mut scan, id)
	// The loop body can use each variable of the function.
	if scan.has_template { scan.blocked |= scan.locals }
}

// field_owner_check_template blocks the fields that a template can reach. The template can also
// pass its values on to a generic function of another module.
fn (tc &TypeChecker) field_owner_check_template(mut scan FieldOwnerScan, id flat.NodeId, params []string) {
	scan.blocked |= tc.field_owner_named(scan, id, params)
	if tc.field_owner_calls_foreign(scan, id, params, false) {
		scan.foreign_args = field_drop_all_types
	}
}

fn (tc &TypeChecker) field_owner_is_generic(node &flat.Node) bool {
	return tc.infer_decl_generic_params(*node).len > 0
		|| tc.fn_decl_has_bare_generic_signature_type(node)
}

// field_owner_named returns the mask of the fields that the code in `id` can reach by name. The
// types of `params` are checked where the code is used.
fn (tc &TypeChecker) field_owner_named(scan &FieldOwnerScan, id flat.NodeId, params []string) u64 {
	if !tc.valid_node_id(id) { return 0 }
	node := tc.a.node(id)
	// A loop over the fields of a type can reach each of them.
	if node.kind in [.sql_expr, .asm_stmt]
		|| (node.kind == .comptime_for && !node.value.ends_with('|values')) {
		return field_drop_all_types
	}
	mut names := params.clone()
	if node.kind == .comptime_for { names << '$' + node.value.all_before('|') }
	mut mask := scan.names[node.value.all_after_last('.').trim_left('&?!*')]
	// `typ.value` of `$for typ in Enum.values` is not a field of a struct.
	is_loop_value := node.kind == .selector && node.children_count > 0
		&& params.any(it.starts_with('$'))
		&& tc.field_owner_is_param(tc.a.child(node, 0), params.filter(it.starts_with('$')).map(it[1..]))
	if node.kind in [.selector, .field_init] && !is_loop_value {
		for i, field in scan.fields {
			if field.name == node.value { mask |= u64(1) << u32(i) }
		}
	}
	for child in tc.a.children_of(node) {
		mask |= tc.field_owner_named(scan, child, names)
	}
	return mask
}

fn (mut tc TypeChecker) field_owner_walk(mut scan FieldOwnerScan, id flat.NodeId) {
	if !tc.valid_node_id(id) { return }
	node := tc.a.node(id)
	match node.kind {
		.struct_decl, .interface_decl, .enum_decl, .type_decl, .import_decl, .module_decl,
		.c_fn_decl, .sizeof_expr, .typeof_expr, .offsetof_expr, .param, .fn_contract {
			return
		}
		.comptime_for, .sql_expr, .asm_stmt {
			// The body is a template, as the one of a generic function.
			tc.field_owner_check_template(mut scan, id, [])
			scan.has_template = true
			return
		}
		.ident {
			scan.locals |= tc.field_owner_direct(mut scan, tc.field_drop_type(id))
			tc.field_owner_check_value(mut scan, id, node)
		}
		.selector {
			tc.field_owner_check_selector(mut scan, id, node)
			tc.field_owner_check_value(mut scan, id, node)
		}
		.index, .prefix, .call, .struct_init, .assoc, .as_expr, .cast_expr, .if_expr,
		.match_stmt, .array_literal, .array_init, .map_init, .fn_literal {
			tc.field_owner_check_value(mut scan, id, node)
		}
		else {}
	}
	if node.kind == .call { tc.field_owner_check_call(mut scan, id, node) }
	for child in tc.a.children_of(node) {
		tc.field_owner_walk(mut scan, child)
	}
}

// field_owner_parent returns the node that uses the value of `id`, and the child of it that has
// this value.
fn (tc &TypeChecker) field_owner_parent(id flat.NodeId) (flat.NodeId, flat.NodeId) {
	mut child := id
	for {
		parent := tc.direct_parent_id(child)
		if !tc.valid_node_id(parent) || tc.a.node(parent).kind != .paren { return parent, child }
		child = parent
	}
	return flat.empty_node, child
}

// field_owner_check_value blocks a field when `id` can copy the struct that has it. The struct
// itself may only be named, as in `x.field` and `&x`, or be a literal that has one owner.
fn (mut tc TypeChecker) field_owner_check_value(mut scan FieldOwnerScan, id flat.NodeId, node &flat.Node) {
	typ := tc.field_drop_type(id)
	mask := tc.field_drop_held(mut scan.structs, typ)
	if mask == 0 { return }
	parent_id, child := tc.field_owner_parent(id)
	if unalias_type(typ) !is Struct || unalias_type(typ).source_type_id() !in scan.structs.types
		|| !tc.valid_node_id(parent_id) {
		scan.blocked |= mask
		return
	}
	parent := tc.a.node(parent_id)
	is_address := parent.kind == .prefix && parent.op == .amp
	if node.kind == .struct_init {
		is_local := parent.kind == .decl_assign && parent.children_count == 2
			&& parent.value != 'static' && tc.a.child(parent, 1) == child
		if !is_address && !is_local { scan.blocked |= mask }
		tc.field_owner_check_literal(mut scan, node, typ)
		return
	}
	is_base := parent.kind == .selector && parent.children_count > 0 && tc.a.child(parent, 0) == child
	is_declared := parent.kind == .decl_assign && tc.a.child(parent, 0) == child
	// `free(x)` with a `mut x` parameter gets its address.
	is_freed := node.kind == .ident && parent.kind == .call && parent.children_count == 2
		&& tc.a.child(parent, 1) == child && tc.a.child_node(parent, 0).kind == .ident
		&& tc.a.child_node(parent, 0).value == 'free'
	if node.kind !in [.ident, .selector, .index, .prefix]
		|| !(is_address || is_base || is_declared || is_freed) {
		scan.blocked |= mask
	}
}

// field_owner_check_literal checks the values that a literal gives to the fields.
fn (mut tc TypeChecker) field_owner_check_literal(mut scan FieldOwnerScan, node &flat.Node, typ Type) {
	name := unalias_type(typ).source_type_id()
	declared := tc.struct_fields_for_type(name)
	for i, field in scan.fields {
		if scan.structs.types[i] != name { continue }
		for j, child_id in tc.a.children_of(node) {
			child := tc.a.node(child_id)
			is_field := child.value == field.name
				|| (child.value == '' && j < declared.len && declared[j].name == field.name)
			if child.kind != .field_init
				|| (is_field && !tc.field_owner_value_is_new(scan, tc.call_arg_value(child_id), field.typ)) {
				scan.blocked |= u64(1) << u32(i)
			}
		}
	}
}

// field_owner_value_is_new reports whether the field gets a value of its own: a recorded clone,
// or a value that shares nothing.
fn (mut tc TypeChecker) field_owner_value_is_new(scan &FieldOwnerScan, id flat.NodeId, expected Type) bool {
	value := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(value) || scan.is_manualfree { return false }
	typ := tc.field_drop_type(value)
	if !semantic_types_equal(unalias_type(typ), unalias_type(expected)) { return false }
	return tc.field_drop_is_cloned(value, typ)
		|| tc.ownership_value_has_independent_storage(value, typ.source_type_id(), []flat.NodeId{}, 0)
}

fn (mut tc TypeChecker) field_owner_check_selector(mut scan FieldOwnerScan, id flat.NodeId, node &flat.Node) {
	if node.children_count == 0 { return }
	base := unalias_type(unwrap_all_pointers(tc.field_drop_type(tc.a.child(node, 0))))
	for i, field in scan.fields {
		mask := u64(1) << u32(i)
		if field.name != node.value || scan.blocked & mask != 0 { continue }
		if base is Struct {
			name := base.source_type_id()
			// The field of another struct, unless that struct embeds the one of this field.
			if name != scan.structs.types[i] { continue }
		} else if base !is Interface && base !is SumType && base !is Unknown {
			continue
		} else if base is SumType && tc.field_drop_reached(mut scan.structs, base) & mask == 0 {
			continue
		} else if base is Unknown && (tc.field_owner_names_module(node)
			|| tc.field_owner_is_other_value(id, field.typ)) {
			continue
		}
		if base !is Struct || !tc.field_owner_use_is_safe(scan, id, field, scan.structs.types[i]) {
			scan.blocked |= mask
		}
	}
}

// field_owner_is_other_value reports a selector whose type is known and is not the one of the
// field, such as `Enum.value`.
fn (tc &TypeChecker) field_owner_is_other_value(id flat.NodeId, field Type) bool {
	typ := unalias_type(tc.field_drop_type(id))
	return typ !is Unknown && !semantic_types_equal(typ, unalias_type(field))
}

// field_owner_names_module reports a selector such as `os.args`.
fn (tc &TypeChecker) field_owner_names_module(node &flat.Node) bool {
	base := tc.a.child_node(node, 0)
	info := tc.file_imports_by_file[tc.cur_file] or { return false }
	return base.kind == .ident && base.value in info.imports
}

// field_owner_use_is_safe checks the use of the field at `id`, a selector.
fn (mut tc TypeChecker) field_owner_use_is_safe(scan &FieldOwnerScan, id flat.NodeId, field FieldOwner, owner u32) bool {
	mut cur := id
	for {
		parent_id, child := tc.field_owner_parent(cur)
		if !tc.valid_node_id(parent_id) { return false }
		parent := tc.a.node(parent_id)
		if cur == id && parent.kind in [.assign, .selector_assign] && parent.children_count == 2
			&& tc.a.child(parent, 0) == child {
			return parent.op == .assign && int(parent_id) in tc.ownership.field_drop_assigns
				&& tc.field_owner_value_is_new(scan, tc.a.child(parent, 1), field.typ)
		}
		typ := tc.field_drop_type(cur)
		if cur != id && typ !is Unknown && tc.field_drop_is_plain(typ, 0) { return true }
		if !scan.is_manualfree && tc.field_drop_is_cloned(cur, typ) { return true }
		if unalias_type(typ) is String && tc.field_owner_operand_is_read(parent_id, child) {
			return true
		}
		if parent.kind !in [.selector, .index] || tc.a.child(parent, 0) != child { return false }
		grand_id, called := tc.field_owner_parent(parent_id)
		if tc.valid_node_id(grand_id) && tc.a.node(grand_id).kind == .call
			&& tc.a.child(tc.a.node(grand_id), 0) == called {
			return cur == id && parent.value in ['free', 'drop']
				&& tc.a.node(grand_id).children_count == 1
				&& tc.field_owner_is_freed_with_owner(grand_id, id, owner)
		}
		cur = parent_id
	}
	return false
}

// field_owner_operand_is_read reports whether `parent` compares or copies the string `operand`,
// and does not call a function that can replace it first.
fn (tc &TypeChecker) field_owner_operand_is_read(parent flat.NodeId, operand flat.NodeId) bool {
	node := tc.a.node(parent)
	if node.kind == .directive {
		return tc.field_owner_operand_is_read(tc.direct_parent_id(parent), parent)
	}
	return (node.kind == .string_interp
		|| (node.kind == .infix && node.op in [.eq, .ne, .lt, .gt, .le, .ge, .plus]))
		&& tc.a.children_of(node).all(it == operand || !tc.field_owner_has_call(it))
}

fn (tc &TypeChecker) field_owner_has_call(id flat.NodeId) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	return node.kind in [.call, .assign, .selector_assign, .index_assign]
		|| tc.a.children_of(node).any(tc.field_owner_has_call(it))
}

// field_owner_is_freed_with_owner reports whether `call`, which is `x.field.free()`, is in the
// destructor of the struct, or right before `free(x)`: nothing uses the field after it.
fn (tc &TypeChecker) field_owner_is_freed_with_owner(call flat.NodeId, field flat.NodeId, owner u32) bool {
	base := tc.a.child_node(tc.a.node(field), 0)
	if base.kind != .ident { return false }
	mut statement := call
	mut parent := tc.direct_parent_id(statement)
	for tc.valid_node_id(parent) && tc.a.node(parent).kind == .expr_stmt {
		statement = parent
		parent = tc.direct_parent_id(statement)
	}
	if !tc.valid_node_id(parent) { return false }
	siblings := tc.a.children_of(tc.a.node(parent))
	next := siblings.index(statement) + 1
	if tc.a.node(parent).kind == .block && next > 0 && next < siblings.len {
		after := tc.a.node(tc.ownership_unwrap_expr(siblings[next]))
		freed := if after.kind == .expr_stmt && after.children_count == 1 {
			tc.a.child_node(after, 0)
		} else {
			after
		}
		if freed.kind == .call && freed.children_count == 2 {
			arg := tc.a.node(tc.ownership_unwrap_expr(tc.call_arg_value(tc.a.child(freed, 1))))
			if tc.a.child_node(freed, 0).kind == .ident && tc.a.child_node(freed, 0).value == 'free'
				&& arg.kind == .ident && arg.value == base.value {
				return true
			}
		}
	}
	for tc.valid_node_id(parent) && tc.a.node(parent).kind != .fn_decl {
		if tc.a.node(parent).kind in [.fn_literal, .lambda_expr] { return false }
		parent = tc.direct_parent_id(parent)
	}
	if !tc.valid_node_id(parent) { return false }
	decl := tc.a.node(parent)
	receiver := tc.child_of_kind(decl, 0, .param) or { return false }
	return ownership_fn_is_destructor(decl.value) && receiver.value == base.value
		&& unalias_type(unwrap_all_pointers(tc.parse_type(receiver.typ))).source_type_id() == owner
}

// field_owner_direct returns the mask of the fields of the struct that a `typ` is, points to or
// has as an element.
fn (tc &TypeChecker) field_owner_direct(mut scan FieldOwnerScan, typ Type) u64 {
	match typ {
		Alias, OptionType, ResultType, Pointer {
			return tc.field_owner_direct(mut scan, typ.base_type)
		}
		Array, ArrayFixed, Channel {
			return tc.field_owner_direct(mut scan, typ.elem_type)
		}
		Map {
			return tc.field_owner_direct(mut scan, typ.key_type) | tc.field_owner_direct(mut scan, typ.value_type)
		}
		else {
			return tc.field_drop_held(mut scan.structs, typ)
		}
	}
}

fn (mut tc TypeChecker) field_owner_check_call(mut scan FieldOwnerScan, id flat.NodeId, node &flat.Node) {
	if node.children_count == 0 { return }
	callee := tc.a.child_node(node, 0)
	name := tc.resolved_call_name(id) or { '' }
	params := tc.fn_param_types[name] or { []Type{} }
	mut types := []Type{}
	if callee.kind == .selector && callee.children_count > 0 {
		receiver := tc.field_drop_type(tc.a.child(callee, 0))
		if callee.value in ['free', 'drop'] {
			// The program can assign the field again after this.
			scan.blocked |= tc.field_owner_direct(mut scan, receiver)
		}
		types << receiver
	}
	first := types.len
	for i in 1 .. node.children_count {
		types << tc.field_drop_type(tc.call_arg_value(tc.a.child(node, i)))
	}
	is_generic := tc.fn_generic_params[name].len > 0 || callee.kind == .index
	if is_generic {
		for type_arg in node.call_type_args() {
			types << tc.parse_type(type_arg)
		}
		types << tc.field_drop_type(id)
	}
	mut is_foreign := true
	if decl := tc.visible_mutation_fn_decl(name, '') {
		decl_node := tc.a.node(flat.NodeId(decl.idx))
		is_foreign = scan.foreign_fns[decl_node.value.all_after_last('.')]
	}
	offset := params.len - int(node.children_count) + 1
	for i, typ in types {
		direct := tc.field_owner_direct(mut scan, typ)
		if is_generic {
			scan.blocked |= direct
			if is_foreign { scan.foreign_args |= tc.field_drop_reached(mut scan.structs, typ) }
			continue
		}
		if direct == 0 || i < first || callee.value == 'free' { continue }
		index := i - first + offset
		param := if index >= 0 && index < params.len { params[index] } else { Type(Unknown{}) }
		// C code, and a builtin that gets a `voidptr`, can copy the bytes of the struct.
		if name.starts_with('C.') || tc.field_owner_direct(mut scan, param) == 0 {
			scan.blocked |= direct
		}
	}
}
