module types

import v.flat

// FieldDropUse is what the parent of an expression does with its value.
enum FieldDropUse {
	keep // stores the value, or an unknown use
	copy // binds, stores or returns the value itself, where a recorded clone is made
	read // only looks at the value while the full expression is evaluated
	stmt // discards the value
}

// FieldDropScan proves which types may drop the previous value of an assigned field. Such a
// drop is only safe when no other value shares the storage. The scan starts with every type
// that has such an assignment and blocks a type at each use that it does not know to be safe,
// so a new or unusual construct leaks the value, as other custom destructors do.
struct FieldDropScan {
mut:
	types   []u32 // the struct types with an assigned field; a mask has bit `i` for types[i]
	blocked u64
	// held and reached are the masks of the types that a type holds by value, and of those
	// that it holds or can reach through a pointer.
	held         map[u32]u64
	reached      map[u32]u64
	noted        map[u32]bool
	global_names map[string]bool
	// generic_names has the names of fields, functions and constants that give access to a
	// type, and modules the last parts of the names of the modules that declare them.
	generic_names map[string]u64
	modules       map[string]bool
	fn_id         flat.NodeId = flat.empty_node
	is_manualfree bool
	closures      int
}

// field_drop_type returns the type that the checker recorded for the expression `id`. It is
// unknown in a body that was not checked, where a lookup by name could find another variable.
fn (tc &TypeChecker) field_drop_type(id flat.NodeId) Type {
	if typ := tc.cached_expr_type(id) { return typ }
	if tc.valid_node_id(id) && tc.a.node(id).kind in [.int_literal, .float_literal, .bool_literal,
		.char_literal, .string_literal, .string_interp, .nil_literal, .none_expr, .sizeof_expr,
		.offsetof_expr] {
		return tc.resolve_type(id)
	}
	return Type(Unknown{})
}

const field_drop_all_types = ~u64(0)

// ownership_prepare_field_drops records in field_drop_types the types whose field
// assignments may drop the previous value (see FieldDropScan). It reads the source bodies,
// so it runs after the check of all of them and before lowering.
fn (mut tc TypeChecker) ownership_prepare_field_drops() {
	tc.ownership.field_drop_types = map[u32]bool{}
	if !tc.autofree_mode || tc.ownership.field_drop_assigns.len == 0 {
		return
	}
	mut scan := FieldDropScan{}
	for _, name in tc.ownership.field_drop_assigns {
		if name !in scan.types && scan.types.len < 64 {
			scan.types << name
		}
	}
	for i, name in scan.types {
		tc.field_drop_note_name(mut scan, flat.source_type_name(name), u64(1) << u32(i))
	}
	for name, _ in tc.global_names {
		scan.global_names[name.all_after_last('.')] = true
	}
	for name, fields in tc.structs {
		for field in fields {
			mask := tc.field_drop_reached(mut scan, field.typ)
			if mask != 0 {
				tc.field_drop_note_name(mut scan, flat.source_type_name(name), mask)
				scan.generic_names[field.name] |= mask
			}
		}
	}
	for name, typ in tc.fn_ret_types {
		tc.field_drop_note_name(mut scan, name, tc.field_drop_reached(mut scan, typ))
	}
	for name, typ in tc.const_types {
		tc.field_drop_note_name(mut scan, name, tc.field_drop_reached(mut scan, typ))
	}
	for idx in tc.top_level_idx {
		if scan.is_done() {
			break
		}
		tc.field_drop_walk(mut scan, flat.NodeId(idx), .keep)
	}
	for i, name in scan.types {
		if scan.blocked & (u64(1) << u32(i)) == 0 {
			tc.ownership.field_drop_types[name] = true
		}
	}
}

// field_drop_note_name records that the declaration `name` gives access to the types `mask`.
fn (tc &TypeChecker) field_drop_note_name(mut scan FieldDropScan, name string, mask u64) {
	if mask == 0 {
		return
	}
	scan.generic_names[name.all_after_last('.')] |= mask
	// A method has the name of its type before its own, and `main` has no name of its own.
	parts := name.split('.')
	for part in parts#[..-1] {
		scan.modules[part] = true
	}
	scan.modules[tc.fn_type_modules[name] or { 'main' }.all_after_last('.')] = true
}

// field_drop_module_sees reports whether the file of the declaration `node` can name a type
// of the scan: its module declares or imports something that gives access to one.
fn (tc &TypeChecker) field_drop_module_sees(scan &FieldDropScan, node &flat.Node) bool {
	file := tc.a.source_files[node.pos.id] or { return true }
	module_name := tc.file_modules[file.name] or { return true }
	if scan.modules[if module_name == '' { 'main' } else { module_name.all_after_last('.') }] {
		return true
	}
	info := tc.file_imports_by_file[file.name] or { return false }
	for _, name in info.imports {
		if scan.modules[name.all_after_last('.')] {
			return true
		}
	}
	return false
}

// ownership_field_assign_drops_previous reports whether the assignment `id` of a `typ` to a
// field may drop the previous value of the field: the ownership analysis saw it, and nothing
// in the program can share the storage of such a value.
pub fn (tc &TypeChecker) ownership_field_assign_drops_previous(id flat.NodeId, typ Type) bool {
	return tc.ownership != unsafe { nil } && int(id) in tc.ownership.field_drop_assigns
		&& tc.ownership.field_drop_types[unalias_type(typ).source_type_id()]
}

// is_done reports whether every type is blocked.
fn (scan &FieldDropScan) is_done() bool {
	all := if scan.types.len >= 64 {
		field_drop_all_types
	} else {
		(u64(1) << u32(scan.types.len)) - 1
	}
	return scan.blocked & all == all
}

// field_drop_held returns the mask of the types that a `typ` holds by value.
fn (tc &TypeChecker) field_drop_held(mut scan FieldDropScan, typ Type) u64 {
	id := typ.source_type_id()
	if mask := scan.held[id] {
		return mask
	}
	mut seen := map[u32]bool{}
	mask := tc.field_drop_type_mask(scan, typ, false, mut seen)
	scan.held[id] = mask
	return mask
}

// field_drop_reached returns the mask of the types that a `typ` holds or can reach.
fn (tc &TypeChecker) field_drop_reached(mut scan FieldDropScan, typ Type) u64 {
	id := typ.source_type_id()
	if mask := scan.reached[id] {
		return mask
	}
	mut seen := map[u32]bool{}
	mask := tc.field_drop_type_mask(scan, typ, true, mut seen)
	scan.reached[id] = mask
	return mask
}

fn (tc &TypeChecker) field_drop_type_mask(scan &FieldDropScan, typ Type, pointers bool, mut seen map[u32]bool) u64 {
	match typ {
		Alias, OptionType, ResultType {
			return tc.field_drop_type_mask(scan, typ.base_type, pointers, mut seen)
		}
		Array, ArrayFixed, Channel {
			return tc.field_drop_type_mask(scan, typ.elem_type, pointers, mut seen)
		}
		Map {
			return tc.field_drop_type_mask(scan, typ.key_type, pointers, mut seen) |
				tc.field_drop_type_mask(scan, typ.value_type, pointers, mut seen)
		}
		Pointer {
			return if pointers {
				tc.field_drop_type_mask(scan, typ.base_type, true, mut seen)
			} else {
				0
			}
		}
		MultiReturn {
			mut mask := u64(0)
			for item in typ.types {
				mask |= tc.field_drop_type_mask(scan, item, pointers, mut seen)
			}
			return mask
		}
		FnType {
			if !pointers {
				return 0
			}
			mut mask := tc.field_drop_type_mask(scan, typ.return_type, true, mut seen)
			for param in typ.params {
				mask |= tc.field_drop_type_mask(scan, param.typ, true, mut seen)
			}
			return mask
		}
		Struct {
			name := typ.source_type_id()
			if seen[name] {
				return 0
			}
			seen[name] = true
			mut mask := u64(0)
			index := scan.types.index(name)
			if index >= 0 {
				mask |= u64(1) << u32(index)
			}
			for field in tc.struct_fields_for_type(name) {
				mask |= tc.field_drop_type_mask(scan, field.typ, pointers, mut seen)
			}
			return mask
		}
		SumType {
			name := typ.source_type_id()
			if seen[name] {
				return 0
			}
			seen[name] = true
			mut mask := u64(0)
			for variant in tc.sum_types.type_ids(tc.sum_base_name(name)) or {
				return field_drop_all_types
			} {
				mask |= tc.field_drop_type_mask(scan, tc.parse_type(tc.concrete_sum_variant_name(name, variant)), pointers, mut seen)
			}
			return mask
		}
		else {
			return 0
		}
	}
}

// field_drop_outside returns the mask of the types that code holding a `typ` can replace
// through a pointer. An interface, a function value or a `voidptr` can lead to any of them.
fn (tc &TypeChecker) field_drop_outside(mut scan FieldDropScan, typ Type, depth int) u64 {
	if depth > 16 {
		return field_drop_all_types
	}
	match typ {
		Alias, OptionType, ResultType {
			return tc.field_drop_outside(mut scan, typ.base_type, depth + 1)
		}
		Array, ArrayFixed {
			return tc.field_drop_outside(mut scan, typ.elem_type, depth + 1)
		}
		Map {
			return tc.field_drop_outside(mut scan, typ.value_type, depth + 1)
		}
		Pointer {
			base := unalias_type(typ.base_type)
			if base is Void || base is Interface || base is FnType || base is Unknown {
				return field_drop_all_types
			}
			return tc.field_drop_reached(mut scan, base) | tc.field_drop_outside(mut scan, base, depth + 1)
		}
		Struct {
			mut mask := u64(0)
			for field in tc.struct_fields_for_type(typ.source_type_id()) {
				mask |= tc.field_drop_outside(mut scan, field.typ, depth + 1)
			}
			return mask
		}
		String, Primitive, Char, Rune, ISize, USize, Enum, None, Void {
			return 0
		}
		else {
			return field_drop_all_types
		}
	}
}

// field_drop_is_plain reports whether a copy of a `typ` shares no storage with its source.
fn (tc &TypeChecker) field_drop_is_plain(typ Type, depth int) bool {
	clean := unalias_type(typ)
	match clean {
		Primitive, Char, Rune, ISize, USize, Enum, None, Void {
			return true
		}
		OptionType {
			return tc.field_drop_is_plain(clean.base_type, depth + 1)
		}
		ArrayFixed {
			return tc.field_drop_is_plain(clean.elem_type, depth + 1)
		}
		Struct {
			name := clean.source_type_id()
			return depth < 16 && name !in tc.unions && !tc.ownership_type_has_explicit_drop(name)
				&& tc.struct_fields_for_type(name).all(tc.field_drop_is_plain(it.typ, depth + 1))
		}
		else {
			return false
		}
	}
}

// field_drop_clone_is_deep reports whether a clone of a `typ` shares no storage with its
// source: the default clone copies pointers and unions as they are.
fn (tc &TypeChecker) field_drop_clone_is_deep(typ Type, depth int) bool {
	clean := unalias_type(typ)
	match clean {
		String {
			return true
		}
		OptionType {
			return tc.field_drop_clone_is_deep(clean.base_type, depth + 1)
		}
		Array {
			return tc.field_drop_clone_is_deep(clean.elem_type, depth + 1)
		}
		ArrayFixed {
			return tc.field_drop_clone_is_deep(clean.elem_type, depth + 1)
		}
		Map {
			return tc.field_drop_clone_is_deep(clean.key_type, depth + 1)
				&& tc.field_drop_clone_is_deep(clean.value_type, depth + 1)
		}
		Struct {
			if tc.ownership_type_has_clone_method(clean) {
				return true
			}
			name := clean.source_type_id()
			return depth < 16 && name !in tc.unions
				&& tc.struct_fields_for_type(name).all(tc.field_drop_clone_is_deep(it.typ, depth + 1))
		}
		else {
			return tc.field_drop_is_plain(clean, depth + 1)
		}
	}
}

// field_drop_note_type blocks the types that a value of type `typ` passes through a function
// value or a type parameter, where the storage that they share is not tracked.
fn (tc &TypeChecker) field_drop_note_type(mut scan FieldDropScan, typ Type) {
	name := typ.source_type_id()
	if scan.noted[name] {
		return
	}
	scan.noted[name] = true
	match typ {
		Alias, OptionType, ResultType, Pointer {
			tc.field_drop_note_type(mut scan, typ.base_type)
		}
		Array, ArrayFixed {
			tc.field_drop_note_type(mut scan, typ.elem_type)
		}
		Channel {
			scan.blocked |= tc.field_drop_reached(mut scan, typ)
		}
		Map {
			tc.field_drop_note_type(mut scan, typ.key_type)
			tc.field_drop_note_type(mut scan, typ.value_type)
		}
		FnType {
			scan.blocked |= tc.field_drop_reached(mut scan, typ)
		}
		Struct {
			if ownership_generic_base_type_name(name) != name {
				scan.blocked |= tc.field_drop_reached(mut scan, typ)
			}
			for field in tc.struct_fields_for_type(name) {
				tc.field_drop_note_type(mut scan, field.typ)
			}
		}
		SumType {
			if ownership_generic_base_type_name(name) != name {
				scan.blocked |= tc.field_drop_reached(mut scan, typ)
			}
		}
		else {}
	}
}

// field_drop_place describes the storage that the expression `id` names. `through` is the
// mask of the types that the storage is part of. `in_heap` is set when it is storage that
// such a value owns (`x.items[0]`) and not a part of the value itself (`x.items`).
fn (tc &TypeChecker) field_drop_place(scan &FieldDropScan, id flat.NodeId) (bool, u64, bool) {
	mut cur := id
	mut through := u64(0)
	mut crossings := false
	mut in_heap := false
	for depth := 0; tc.valid_node_id(cur); depth++ {
		node := tc.a.node(cur)
		if node.kind == .ident {
			return true, through, in_heap
		}
		if node.children_count == 0 || !(node.kind in [.selector, .index, .paren, .as_expr]
			|| (node.kind == .prefix && node.op == .mul)
			|| (node.kind == .expr_stmt && depth > 0)
			|| (node.kind == .block && node.value == 'unsafe' && node.children_count == 1)) {
			// The value of a call, a literal or another expression.
			return depth > 0 && through != 0, through, in_heap
		}
		cur = tc.a.child(node, 0)
		if node.kind in [.selector, .index, .prefix] {
			typ := unalias_type(tc.field_drop_type(cur))
			base := unalias_type(unwrap_all_pointers(typ))
			mut mask := u64(0)
			index := scan.types.index(base.source_type_id())
			if index >= 0 {
				mask = u64(1) << u32(index)
			}
			if node.kind == .selector && base is Struct {
				// The field can belong to an embedded struct.
				for field in tc.struct_fields_for_type(base.source_type_id()) {
					if (field.is_embed || embedded_field_type(field) != none)
						&& field.name != node.value {
						mut seen := map[u32]bool{}
						mask |= tc.field_drop_type_mask(scan, field.typ, true, mut seen)
					}
				}
			}
			through |= mask
			in_heap = in_heap || (mask != 0 && crossings)
			if node.kind == .index || typ is Pointer {
				crossings = true
			}
		}
	}
	return false, through, in_heap
}

// field_drop_effects returns the mask of the types whose fields the calls in `id` may
// replace.
fn (tc &TypeChecker) field_drop_effects(mut scan FieldDropScan, id flat.NodeId) u64 {
	if !tc.valid_node_id(id) {
		return 0
	}
	node := tc.a.node(id)
	mut mask := u64(0)
	if node.kind == .call && node.children_count > 0 {
		mask |= tc.field_drop_call_effects(mut scan, id, node)
	} else if node.kind in [.selector_assign, .assign, .index_assign, .lock_expr, .prefix]
		&& (node.kind != .prefix || node.op == .arrow) {
		mask |= field_drop_all_types
	}
	for child in tc.a.children_of(node) {
		mask |= tc.field_drop_effects(mut scan, child)
	}
	return mask
}

fn (tc &TypeChecker) field_drop_call_effects(mut scan FieldDropScan, id flat.NodeId, node &flat.Node) u64 {
	callee := tc.a.child_node(node, 0)
	name := tc.resolved_call_name(id) or { return field_drop_all_types }
	if tc.ownership_fn_declared_in_builtin(name) && name.starts_with('string.') {
		return 0
	}
	params := tc.fn_param_types[name] or { return field_drop_all_types }
	offset := params.len - int(node.children_count) + 1
	mut mask := u64(0)
	for i in 0 .. node.children_count {
		if i == 0 && (callee.kind != .selector || callee.children_count == 0 || offset != 1) {
			continue
		}
		arg := if i == 0 { tc.a.child(callee, 0) } else { tc.call_arg_value(tc.a.child(node, i)) }
		typ := tc.field_drop_type(arg)
		index := i - 1 + offset
		by_reference := index < 0 || index >= params.len || unalias_type(params[index]) is Pointer
			|| tc.a.node(arg).is_mut
		mask |= tc.field_drop_outside(mut scan, typ, 0)
		if by_reference {
			mask |= tc.field_drop_reached(mut scan, typ)
		}
	}
	return mask
}

// field_drop_walk_operands walks operands that are only read. An operand is evaluated to a
// shallow value first, so a call in another operand must not replace its storage.
fn (mut tc TypeChecker) field_drop_walk_operands(mut scan FieldDropScan, operands []flat.NodeId, use FieldDropUse) {
	for i, id in operands {
		if operands.len > 1 {
			mask := tc.field_drop_place_mask(mut scan, id)
			if mask != 0 {
				for j, other in operands {
					if i != j {
						scan.blocked |= mask & tc.field_drop_effects(mut scan, other)
					}
				}
			}
		}
		tc.field_drop_walk(mut scan, id, use)
	}
}

// field_drop_place_mask returns the mask of the types whose storage a copy of the value of
// `id` shares. It is zero for a new value.
fn (tc &TypeChecker) field_drop_place_mask(mut scan FieldDropScan, id flat.NodeId) u64 {
	is_place, through, _ := tc.field_drop_place(scan, id)
	if !is_place {
		return 0
	}
	typ := tc.field_drop_type(id)
	mask := tc.field_drop_held(mut scan, typ)
	return if through != 0 && !tc.field_drop_is_plain(typ, 0) { mask | through } else { mask }
}

// field_drop_store checks a value that is bound to a variable, returned or stored in the
// storage of the types `owner`. The destination has the type `dest`.
fn (mut tc TypeChecker) field_drop_store(mut scan FieldDropScan, id flat.NodeId, dest Type, owner u64) {
	source := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(source) {
		return
	}
	node := tc.a.node(source)
	if node.kind == .struct_init && !scan.is_manualfree {
		tc.field_drop_struct_init(mut scan, source, node, owner)
		return
	}
	is_place, _, _ := tc.field_drop_place(scan, source)
	if is_place {
		typ := tc.field_drop_type(source)
		mut mask := tc.field_drop_place_mask(mut scan, source)
		if !tc.field_drop_is_plain(typ, 0) && unalias_type(typ) !is Pointer {
			mask |= owner
		}
		if mask != 0 {
			same_type := semantic_types_equal(unalias_type(unwrap_option_or_result(unalias_type(dest))),
				unalias_type(typ))
			if !same_type || scan.is_manualfree || !(tc.field_drop_is_cloned(source, typ)
				|| tc.field_drop_moves_local(scan, source)) {
				scan.blocked |= mask
			}
		}
		tc.field_drop_walk(mut scan, source, .copy)
		return
	}
	typ := tc.field_drop_type(source)
	if owner != 0 && node.kind != .string_literal
		&& (node.kind != .call || tc.field_drop_held(mut scan, typ) == 0)
		&& !tc.field_drop_is_plain(typ, 0) && unalias_type(typ) !is Pointer
		&& !tc.ownership_value_has_independent_storage(source, typ.source_type_id(), []flat.NodeId{}, 0) {
		scan.blocked |= owner
	}
	tc.field_drop_walk(mut scan, source, .keep)
}

// field_drop_is_cloned reports whether the checker recorded a clone of the value `id`, which
// lowering makes, and the clone is independent of it.
fn (tc &TypeChecker) field_drop_is_cloned(id flat.NodeId, typ Type) bool {
	if tc.a.node(id).kind !in [.ident, .selector, .index, .as_expr, .prefix] {
		return false
	}
	action := tc.ownership.borrowed_projection_actions[int(id)] or { return false }
	return action == .clone_value && tc.field_drop_clone_is_deep(typ, 0)
}

// field_drop_moves_local reports whether `id` is the last mention of a local variable, so
// that the variable does not use its value after it was moved.
fn (tc &TypeChecker) field_drop_moves_local(scan &FieldDropScan, id flat.NodeId) bool {
	node := tc.a.node(id)
	if node.kind != .ident || scan.closures > 0 || !tc.valid_node_id(scan.fn_id) {
		return false
	}
	// A loop between the declaration and the move would move the value again.
	mut cur := id
	for {
		parent := tc.direct_parent_id(cur)
		if !tc.valid_node_id(parent) {
			return false
		}
		parent_node := tc.a.node(parent)
		for i, statement in tc.a.children_of(parent_node) {
			decl := tc.a.node(statement)
			if decl.kind == .decl_assign && decl.children_count == 2 && decl.value != 'static'
				&& tc.a.child_node(decl, 0).value == node.value
				&& (parent_node.kind != .for_stmt || i > 2) {
				return tc.field_drop_last_mention(parent, id, node.value)
			}
		}
		if parent_node.kind in [.for_stmt, .for_in_stmt, .fn_decl, .fn_literal, .lambda_expr,
			.defer_stmt] {
			return false
		}
		cur = parent
	}
	return false
}

// field_drop_last_mention reports whether no code in the block `scope` can mention `name`
// after `id`.
fn (tc &TypeChecker) field_drop_last_mention(scope flat.NodeId, id flat.NodeId, name string) bool {
	mut found := false
	return tc.field_drop_no_later_mention(scope, id, name, mut found) && found
}

fn (tc &TypeChecker) field_drop_no_later_mention(cur flat.NodeId, id flat.NodeId, name string, mut found bool) bool {
	if cur == id {
		found = true
		return true
	}
	if !tc.valid_node_id(cur) {
		return true
	}
	node := tc.a.node(cur)
	if node.kind == .label_stmt {
		return false
	}
	// A closure, a thread or a pointer can use the variable after the move.
	keeps := node.kind in [.fn_literal, .lambda_expr, .defer_stmt, .spawn_expr]
		|| (node.kind == .prefix && node.op == .amp)
		|| (node.kind == .call && unalias_type(tc.field_drop_type(cur)) is Pointer)
	if keeps && tc.ownership_expr_mentions_name(cur, name) {
		return false
	}
	if node.kind == .ident && node.value == name && found {
		return false
	}
	for child in tc.a.children_of(node) {
		if !tc.field_drop_no_later_mention(child, id, name, mut found) {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) field_drop_struct_init(mut scan FieldDropScan, id flat.NodeId, node &flat.Node, owner u64) {
	typ := unalias_type(tc.field_drop_type(id))
	tc.field_drop_note_type(mut scan, typ)
	mask := owner | tc.field_drop_held(mut scan, typ)
	fields := tc.struct_fields_for_type(typ.source_type_id())
	mut set := map[string]bool{}
	for i, child_id in tc.a.children_of(node) {
		child := tc.a.node(child_id)
		if child.kind != .field_init || child.children_count == 0 {
			scan.blocked |= mask
			tc.field_drop_walk(mut scan, child_id, .keep)
			continue
		}
		name := if child.value != '' {
			child.value
		} else if i < fields.len {
			fields[i].name
		} else {
			''
		}
		set[name] = true
		value := tc.a.child(child, 0)
		mut field_type := Type(void_)
		for field in fields {
			if field.name == name {
				field_type = field.typ
			}
		}
		tc.field_drop_store(mut scan, value, field_type, mask)
	}
	tc.field_drop_struct_defaults(mut scan, typ, fields, set, mask)
}

// field_drop_struct_defaults blocks the types `mask` when a literal of type `typ` that sets
// only the fields `set` takes a default that is not a new value.
fn (mut tc TypeChecker) field_drop_struct_defaults(mut scan FieldDropScan, typ Type, fields []StructField, set map[string]bool, mask u64) {
	if mask != 0 && typ.source_type_id() !in tc.unions {
		for field in fields {
			if field.name !in set && !tc.field_drop_is_plain(field.typ, 0)
				&& unalias_type(field.typ) !is Pointer
				&& (field.has_default || tc.field_drop_held(mut scan, field.typ) != 0)
				&& !tc.ownership_default_has_independent_storage(typ.source_type_id(), []flat.NodeId{}, 0) {
				scan.blocked |= mask
				break
			}
		}
	}
}

fn (mut tc TypeChecker) field_drop_walk_children(mut scan FieldDropScan, node &flat.Node, start int, use FieldDropUse) {
	for i in start .. int(node.children_count) {
		tc.field_drop_walk(mut scan, tc.a.child(node, i), use)
	}
}

// field_drop_walk blocks the types whose storage the code in `id` may share. Every kind of
// expression that is not listed keeps the values of its children.
fn (mut tc TypeChecker) field_drop_walk(mut scan FieldDropScan, id flat.NodeId, use FieldDropUse) {
	if !tc.valid_node_id(id) || scan.is_done() {
		return
	}
	node := tc.a.node(id)
	match node.kind {
		.fn_decl {
			tc.field_drop_walk_fn(mut scan, id, node)
		}
		// top_level_idx has the declarations of each file too.
		.file, .struct_decl, .interface_decl, .enum_decl, .type_decl, .import_decl, .module_decl,
		.c_fn_decl, .sizeof_expr, .typeof_expr, .offsetof_expr, .param, .fn_contract {
		}
		.fn_literal, .lambda_expr {
			tc.field_drop_note_type(mut scan, tc.field_drop_type(id))
			scan.closures++
			tc.field_drop_walk_children(mut scan, node, 0, if node.kind == .lambda_expr {
				.keep
			} else {
				.stmt
			})
			scan.closures--
		}
		.comptime_for, .sql_expr, .asm_stmt {
			// These reach fields and variables by names that are not checked here.
			if !tc.valid_node_id(scan.fn_id)
				|| tc.field_drop_module_sees(scan, tc.a.node(scan.fn_id)) {
				scan.blocked = field_drop_all_types
			}
		}
		.block {
			last := int(node.children_count) - 1
			for i, child in tc.a.children_of(node) {
				tc.field_drop_walk(mut scan, child, if i < last || use == .stmt {
					.stmt
				} else if use == .read && node.value == 'unsafe' {
					.read
				} else {
					.keep
				})
			}
		}
		.expr_stmt {
			tc.field_drop_walk_children(mut scan, node, 0, use)
		}
		.paren {
			tc.field_drop_walk_children(mut scan, node, 0, use)
		}
		.if_expr {
			tc.field_drop_walk(mut scan, tc.a.child(node, 0), .read)
			tc.field_drop_walk_children(mut scan, node, 1, if use == .stmt { .stmt } else { .keep })
		}
		.match_stmt {
			subject := tc.a.child(node, 0)
			mask := tc.field_drop_place_mask(mut scan, subject)
			if mask != 0 {
				for i in 1 .. node.children_count {
					scan.blocked |= mask & tc.field_drop_effects(mut scan, tc.a.child(node, i))
				}
			}
			tc.field_drop_walk(mut scan, subject, .read)
			tc.field_drop_walk_children(mut scan, node, 1, if use == .stmt { .stmt } else { .keep })
		}
		.match_branch {
			conditions := if node.value == 'else' { 0 } else { node.value.int() }
			for i in 0 .. node.children_count {
				tc.field_drop_walk(mut scan, tc.a.child(node, i), if i < conditions {
					.read
				} else if use == .stmt || i < node.children_count - 1 {
					.stmt
				} else {
					.keep
				})
			}
		}
		.for_stmt {
			for i, child in tc.a.children_of(node) {
				tc.field_drop_walk(mut scan, child, if i == 1 { .read } else { .stmt })
			}
		}
		.for_in_stmt {
			header := node.value.int()
			for i, child in tc.a.children_of(node) {
				if i >= header {
					tc.field_drop_walk(mut scan, child, .stmt)
				} else if i >= 2 {
					// The loop variables share the elements of the container.
					container_type := tc.field_drop_type(child)
					scan.blocked |= tc.field_drop_held(mut scan, unwrap_all_pointers(container_type))
					tc.field_drop_walk(mut scan, child, .keep)
				}
			}
		}
		.assert_stmt, .is_expr {
			tc.field_drop_walk_children(mut scan, node, 0, .read)
		}
		.in_expr {
			tc.field_drop_walk_operands(mut scan, tc.a.children_of(node), .read)
		}
		.string_interp {
			mut parts := []flat.NodeId{}
			for child_id in tc.a.children_of(node) {
				child := tc.a.node(child_id)
				parts << if child.kind == .directive && child.children_count > 0 {
					tc.a.child(child, 0)
				} else {
					child_id
				}
			}
			tc.field_drop_walk_operands(mut scan, parts, .read)
		}
		.infix {
			if node.op in [.arrow, .left_shift] && node.children_count == 2 {
				lhs := tc.a.child(node, 0)
				rhs := tc.a.child(node, 1)
				_, through, _ := tc.field_drop_place(scan, lhs)
				scan.blocked |= through & tc.field_drop_effects(mut scan, rhs)
				if through != 0 && !tc.field_drop_is_plain(tc.field_drop_type(rhs), 0) {
					scan.blocked |= through
				}
				tc.field_drop_walk(mut scan, lhs, .read)
				tc.field_drop_walk(mut scan, rhs, .keep)
				return
			}
			tc.field_drop_walk_operands(mut scan, tc.a.children_of(node), .read)
		}
		.prefix {
			child := tc.a.child(node, 0)
			if node.op == .amp {
				// A pointer to a field finds the new value, one to storage behind it does not.
				_, through, in_heap := tc.field_drop_place(scan, child)
				if in_heap && use != .read {
					scan.blocked |= through
				}
				kind := tc.a.node(tc.ownership_unwrap_expr(child)).kind
				tc.field_drop_walk(mut scan, child, if kind in [.ident, .selector, .index] {
					.read
				} else {
					.keep
				})
			} else if node.op == .mul {
				tc.field_drop_walk_place(mut scan, id, node, use)
			} else {
				tc.field_drop_walk(mut scan, child, if node.op in [.not, .minus, .bit_not] {
					.read
				} else {
					.keep
				})
			}
		}
		.ident, .selector, .index, .as_expr {
			tc.field_drop_walk_place(mut scan, id, node, use)
		}
		.decl_assign, .assign, .selector_assign, .index_assign {
			tc.field_drop_walk_assign(mut scan, node)
		}
		.return_stmt {
			if node.children_count != 1 {
				tc.field_drop_walk_children(mut scan, node, 0, .keep)
				return
			}
			value := tc.a.child(node, 0)
			if scan.closures > 0 || !tc.valid_node_id(scan.fn_id) {
				tc.field_drop_walk(mut scan, value, .keep)
				return
			}
			tc.field_drop_store(mut scan, value, tc.parse_type(tc.a.node(scan.fn_id).typ), 0)
		}
		.struct_init {
			mask := tc.field_drop_held(mut scan, tc.field_drop_type(id))
			if mask != 0 {
				// A literal that something else keeps does not clone the values in it.
				for child_id in tc.a.children_of(node) {
					value := tc.call_arg_value(child_id)
					if !tc.field_drop_is_plain(tc.field_drop_type(value), 0)
						&& !tc.ownership_value_has_independent_storage(value, tc.field_drop_type(value).source_type_id(), []flat.NodeId{}, 0) {
						scan.blocked |= mask
					}
				}
			}
			typ := unalias_type(tc.field_drop_type(id))
			fields := tc.struct_fields_for_type(typ.source_type_id())
			mut set := map[string]bool{}
			for i, child_id in tc.a.children_of(node) {
				field := tc.a.node(child_id).value
				set[if field == '' && i < fields.len { fields[i].name } else { field }] = true
			}
			tc.field_drop_note_type(mut scan, typ)
			tc.field_drop_struct_defaults(mut scan, typ, fields, set, mask)
			tc.field_drop_walk_children(mut scan, node, 0, .keep)
		}
		.call {
			tc.field_drop_walk_call(mut scan, id, node)
		}
		.spawn_expr {
			for child in tc.a.children_of(node) {
				call := tc.a.node(child)
				for i, part in tc.a.children_of(call) {
					arg := if i == 0 && tc.a.node(part).children_count > 0 {
						tc.a.child(tc.a.node(part), 0)
					} else {
						tc.call_arg_value(part)
					}
					if tc.valid_node_id(arg) {
						scan.blocked |= tc.field_drop_reached(mut scan, tc.field_drop_type(arg))
					}
				}
			}
			tc.field_drop_walk_children(mut scan, node, 0, .keep)
		}
		else {
			tc.field_drop_walk_children(mut scan, node, 0, .keep)
		}
	}
}

fn (mut tc TypeChecker) field_drop_walk_fn(mut scan FieldDropScan, id flat.NodeId, node &flat.Node) {
	mut body := []flat.NodeId{}
	mut receiver := u64(0)
	for i, child_id in tc.a.children_of(node) {
		child := tc.a.node(child_id)
		if child.kind != .param {
			body << child_id
		} else if i == 0 && node.value.contains('.') {
			receiver = tc.field_drop_held(mut scan, unwrap_all_pointers(tc.parse_type(child.typ)))
		}
	}
	if receiver != 0 && (ownership_fn_is_destructor(node.value) || (node.value.ends_with('.clone')
		&& flat.source_type_id(node.value.all_before_last('.')) in scan.types)) {
		// A destructor frees a value that is going away, and `clone` is what makes a copy.
		return
	}
	saved_id := scan.fn_id
	saved_manualfree := scan.is_manualfree
	scan.fn_id = id
	scan.is_manualfree = tc.declaration_has_attribute(id, 'manualfree')
	if tc.infer_decl_generic_params(*node).len > 0 || tc.fn_decl_has_bare_generic_signature_type(node) {
		if tc.field_drop_module_sees(scan, node) {
			for child_id in body {
				tc.field_drop_walk_generic(mut scan, child_id)
			}
		}
	} else {
		for child_id in body {
			tc.field_drop_walk(mut scan, child_id, .stmt)
		}
	}
	scan.fn_id = saved_id
	scan.is_manualfree = saved_manualfree
}

// field_drop_walk_generic blocks the types that the body of a generic function can name. Its
// expressions are not checked. Types that reach it as type arguments are blocked at the call.
fn (mut tc TypeChecker) field_drop_walk_generic(mut scan FieldDropScan, id flat.NodeId) {
	if !tc.valid_node_id(id) || scan.is_done() {
		return
	}
	node := tc.a.node(id)
	if node.kind in [.ident, .selector, .struct_init, .cast_expr] {
		scan.blocked |= scan.generic_names[node.value_text().all_after_last('.')]
	}
	for child in tc.a.children_of(node) {
		tc.field_drop_walk_generic(mut scan, child)
	}
}

fn (mut tc TypeChecker) field_drop_walk_place(mut scan FieldDropScan, id flat.NodeId, node &flat.Node, use FieldDropUse) {
	typ := tc.field_drop_type(id)
	tc.field_drop_note_type(mut scan, typ)
	held := tc.field_drop_held(mut scan, typ)
	if use == .keep {
		scan.blocked |= tc.field_drop_place_mask(mut scan, id)
	}
	if scan.closures > 0 && node.kind == .ident {
		scan.blocked |= held
	}
	// Any code can replace a global.
	if node.kind in [.ident, .selector] && scan.global_names[node.value]
		&& (node.kind == .ident || tc.field_drop_type(tc.a.child(node, 0)) is Unknown) {
		scan.blocked |= tc.field_drop_reached(mut scan, typ)
	}
	if node.kind == .index {
		if node.value == 'range' && use != .read {
			// A slice shares the storage of its base.
			_, through, _ := tc.field_drop_place(scan, id)
			scan.blocked |= through | held
		}
		tc.field_drop_walk_operands(mut scan, tc.a.children_of(node), .read)
	} else if node.children_count > 0 {
		tc.field_drop_walk(mut scan, tc.a.child(node, 0), .read)
	}
}

fn (mut tc TypeChecker) field_drop_walk_assign(mut scan FieldDropScan, node &flat.Node) {
	if node.children_count != 2 {
		tc.field_drop_walk_children(mut scan, node, 0, .keep)
		return
	}
	lhs := tc.a.child(node, 0)
	rhs := tc.a.child(node, 1)
	is_decl := node.kind == .decl_assign
	dest := if is_decl { tc.field_drop_type(rhs) } else { tc.field_drop_type(lhs) }
	mut owner := tc.field_drop_held(mut scan, dest)
	if is_decl {
		if node.value == 'static' {
			scan.blocked |= tc.field_drop_reached(mut scan, dest)
		}
		tc.field_drop_note_type(mut scan, dest)
	} else {
		_, through, _ := tc.field_drop_place(scan, lhs)
		scan.blocked |= through & tc.field_drop_effects(mut scan, rhs)
		if unalias_type(dest) is Interface {
			tc.field_drop_walk(mut scan, rhs, .keep)
			owner = 0
		}
		owner |= through
		tc.field_drop_walk(mut scan, lhs, .read)
	}
	if !is_decl && node.op != .assign {
		tc.field_drop_walk(mut scan, rhs, .read)
		return
	}
	tc.field_drop_store(mut scan, rhs, dest, owner)
}

fn (mut tc TypeChecker) field_drop_walk_call(mut scan FieldDropScan, id flat.NodeId, node &flat.Node) {
	if node.children_count == 0 {
		return
	}
	callee := tc.a.child_node(node, 0)
	mut operands := []flat.NodeId{}
	for i in 1 .. node.children_count {
		operands << tc.call_arg_value(tc.a.child(node, i))
	}
	name := tc.resolved_call_name(id) or { '' }
	params := tc.fn_param_types[name] or { []Type{} }
	offset := params.len - int(node.children_count) + 1
	has_receiver := callee.kind == .selector && callee.children_count > 0
		&& (name == '' || offset == 1 || tc.field_drop_type(tc.a.child(callee, 0)) !is Unknown)
	if has_receiver {
		operands.prepend(tc.a.child(callee, 0))
	}
	frees := callee.value in ['drop', 'drop_owned', 'close', 'try_push'] || callee.value.contains('free')
	is_known := name != '' && name in tc.fn_param_types && !tc.fn_variadic[name]
		&& offset == if has_receiver { 1 } else { 0 }
	if tc.fn_generic_params[name].len > 0 {
		scan.blocked |= tc.field_drop_reached(mut scan, tc.field_drop_type(id))
		for operand in operands {
			scan.blocked |= tc.field_drop_reached(mut scan, tc.field_drop_type(operand))
		}
	}
	// Explicit type arguments can name a type that no argument has.
	for type_arg in node.call_type_args() {
		for word in flat.source_type_name(type_arg).split_any('[]()&?!., ') {
			scan.blocked |= scan.generic_names[word]
		}
	}
	if callee.kind == .index {
		tc.field_drop_walk_generic(mut scan, tc.a.child(node, 0))
	}
	if callee.kind !in [.ident, .selector] {
		tc.field_drop_walk(mut scan, tc.a.child(node, 0), .keep)
	}
	is_print := name.all_after_last('.') in ['println', 'print', 'eprintln', 'eprint', 'panic']
		&& tc.ownership_fn_declared_in_builtin(name)
	for i, operand in operands {
		is_place, through, in_heap := tc.field_drop_place(scan, operand)
		mask := tc.field_drop_place_mask(mut scan, operand)
		if frees {
			scan.blocked |= mask | through
		} else if mask != 0 && !is_print {
			typ := tc.field_drop_type(operand)
			param := if is_known { params[i] } else { Type(Unknown{}) }
			if !is_known {
				scan.blocked |= mask
			} else if unalias_type(param) is Pointer && unalias_type(typ) !is Pointer {
				// The callee gets the address of the storage.
				if !semantic_types_equal(unalias_type(unwrap_pointer(unalias_type(param))), unalias_type(typ)) {
					// A builtin container copies the bytes behind a `voidptr`.
					scan.blocked |= mask
				} else if in_heap {
					scan.blocked |= through
				}
			} else if unalias_type(typ) is Pointer
				|| !tc.field_drop_param_is_safe(mut scan, name, i, param, typ) {
				scan.blocked |= mask
			} else if tc.a.node(tc.ownership_unwrap_expr(operand)).kind != .ident
				|| typ.source_type_id() !in scan.types || mask & (mask - 1) != 0 {
				// The callee reads a shallow copy, so it must not replace the original. No
				// call can replace a local variable that is passed by value.
				scan.blocked |= mask & tc.field_drop_call_effects(mut scan, id, node)
				for j, other in operands {
					if i != j {
						scan.blocked |= mask & tc.field_drop_effects(mut scan, other)
					}
				}
			}
		}
		tc.field_drop_walk(mut scan, operand, if is_place { .read } else { .keep })
	}
}

// ownership_fn_is_destructor reports whether `name` is a `free` or `drop` method.
fn ownership_fn_is_destructor(name string) bool {
	return name.ends_with('.free') || name.ends_with('.drop')
}

// ownership_type_is_custom_drop_struct reports whether `typ` is a struct with its own
// destructor.
fn (tc &TypeChecker) ownership_type_is_custom_drop_struct(typ Type) bool {
	clean := unalias_type(typ)
	return clean is Struct && tc.ownership_type_has_explicit_drop(clean.source_type_id())
}

// field_drop_param_is_safe reports whether the function `name` only reads the argument `typ`
// that it gets by value as the parameter `index`, or makes a clone of what it keeps.
fn (tc &TypeChecker) field_drop_param_is_safe(mut scan FieldDropScan, name string, index int, param Type, typ Type) bool {
	if tc.field_drop_held(mut scan, typ) != 0 {
		// The scan checks each use of such a parameter in the body of the function.
		decl := tc.visible_mutation_fn_decl(name, '') or { return false }
		node := tc.a.node(flat.NodeId(decl.idx))
		return node.kind == .fn_decl && !node.is_mut
			&& semantic_types_equal(unalias_type(param), unalias_type(typ))
	}
	return tc.ownership_parameter_borrow(name, index, param, flat.empty_node, 0)
}
