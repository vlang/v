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
	// elements is the mask of the types that an array or map field frees as its elements. A
	// pointer into an element is not updated by a new value of the field, as one to a field is,
	// so more uses share the storage of these types.
	elements u64
	// looped is the mask of the types that the variables of the enclosing loops share.
	looped u64
	// error_holders is the mask of the types that hold an error in an assigned field, directly
	// or in a nested struct. The type of the error does not lead back to them.
	error_holders u64
	// error_outside is the result of field_drop_outside for an error, if has_error_outside.
	error_outside     u64
	has_error_outside bool
	// held and reached are the masks of the types that a type holds by value, and of those
	// that it holds or can reach through a pointer.
	held         map[u32]u64
	reached      map[u32]u64
	noted        map[u32]bool
	global_names map[string]bool // also has the constants that hold a pointer
	// generic_names has the names of fields, functions and constants that give access to a
	// type, and modules the last parts of the names of the modules that declare them.
	generic_names map[string]u64
	modules       map[string]bool
	fn_id         flat.NodeId = flat.empty_node
	// sees_types is set in a body whose module can name a type of the scan. Only there, an
	// expression without a known type blocks all of them.
	sees_types    bool
	is_manualfree bool
	closures      int
}

// field_drop_type returns the type that the checker recorded for the expression `id`. It is
// unknown in a body that was not checked, where a lookup by name could find another variable.
fn (tc &TypeChecker) field_drop_type(id flat.NodeId) Type {
	if typ := tc.cached_expr_type(id) { return typ }
	if tc.autofree_mode && tc.valid_node_id(id) && tc.a.node(id).kind in [.paren, .block] {
		source := tc.field_drop_unwrap_unsafe(id)
		return if source == id { Type(Unknown{}) } else { tc.field_drop_type(source) }
	}
	if tc.valid_node_id(id) && tc.a.node(id).kind in [.int_literal, .float_literal, .bool_literal,
		.char_literal, .string_literal, .string_interp, .nil_literal, .none_expr, .sizeof_expr,
		.offsetof_expr, .struct_init, .assoc, .array_init, .map_init, .cast_expr] {
		// These name their type, which the checker does not always record.
		return tc.resolve_type(id)
	}
	if tc.valid_node_id(id) {
		// The type of an operator follows from those of its operands.
		node := tc.a.node(id)
		operands := match node.kind {
			.prefix, .or_expr { 1 }
			.infix { 2 }
			else { 0 }
		}
		if operands == 0 || node.children_count < operands {
			return Type(Unknown{})
		}
		for i in 0 .. operands {
			if tc.field_drop_type(tc.a.child(node, i)) is Unknown { return Type(Unknown{}) }
		}
		return tc.resolve_type(id)
	}
	return Type(Unknown{})
}

// field_drop_block_unknown blocks every type when the type `typ` of the value `id` is not
// known, since the value can be or hold any of them.
fn (tc &TypeChecker) field_drop_block_unknown(mut scan FieldDropScan, id flat.NodeId, typ Type) {
	if !scan.sees_types || unalias_type(unwrap_all_pointers(typ)) !is Unknown {
		return
	}
	node := tc.a.node(id)
	if node.kind !in [.ident, .selector, .index, .as_expr, .prefix, .call, .struct_init, .assoc] {
		// The parts of any other expression are checked on their own.
		return
	}
	if node.kind == .ident {
		// The name of a module is not a value, and `_` has none.
		if node.value in ['C', '_'] {
			return
		}
		if info := tc.file_imports_by_file[tc.cur_file] {
			if node.value in info.imports {
				return
			}
		}
	}
	scan.blocked = field_drop_all_types
}

const field_drop_all_types = ~u64(0)

// ownership_prepare_field_drops records in field_drop_types the types whose field
// assignments may drop the previous value (see FieldDropScan). It reads the source bodies,
// so it runs after the check of all of them and before lowering.
fn (mut tc TypeChecker) ownership_prepare_field_drops() {
	tc.ownership.field_drop_types = map[u32]bool{}
	if !tc.autofree_mode
		|| (tc.ownership.field_drop_assigns.len == 0 && tc.ownership.error_field_assigns.len == 0) {
		return
	}
	mut scan := FieldDropScan{}
	for id, name in tc.ownership.field_drop_assigns {
		mut index := scan.types.index(name)
		if index < 0 && scan.types.len < 64 {
			index = scan.types.len
			scan.types << name
		}
		if index >= 0 && tc.field_drop_assigns_container(flat.NodeId(id)) {
			scan.elements |= u64(1) << u32(index)
		}
	}
	tc.field_drop_add_error_holders(mut scan)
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
		mask := tc.field_drop_reached(mut scan, typ)
		tc.field_drop_note_name(mut scan, name, mask)
		if mask & tc.field_drop_outside(mut scan, typ, 0) != 0 {
			// `unsafe` code can replace a value through a pointer in a constant.
			scan.global_names[name.all_after_last('.')] = true
		}
	}
	saved_file := tc.cur_file
	saved_module := tc.cur_module
	defer {
		tc.cur_file = saved_file
		tc.cur_module = saved_module
	}
	tc.field_drop_block_defaults(mut scan)
	for idx in tc.top_level_idx {
		if scan.is_done() {
			break
		}
		node := tc.a.node(flat.NodeId(idx))
		if file := tc.a.source_files[node.pos.id] {
			tc.enter_file(file.name)
		}
		scan.sees_types = tc.field_drop_module_sees(scan, node)
		tc.field_drop_walk(mut scan, flat.NodeId(idx), .keep)
	}
	for i, name in scan.types {
		if scan.blocked & (u64(1) << u32(i)) == 0 {
			tc.ownership.field_drop_types[name] = true
		}
	}
	for id, name in tc.ownership.error_field_assigns.clone() {
		// The structs in the replaced value must not be blocked either.
		index := scan.types.index(name)
		if index < 0 || scan.error_holders & (u64(1) << u32(index)) == 0
			|| tc.field_drop_held(mut scan, tc.parse_type(name)) & scan.blocked != 0 {
			tc.ownership.error_field_assigns.delete(id)
		}
	}
}

// field_drop_assigns_container reports whether the assignment `id` may replace an array or map.
fn (tc &TypeChecker) field_drop_assigns_container(id flat.NodeId) bool {
	node := tc.a.node(id)
	if node.kind !in [.assign, .selector_assign, .index_assign] {
		// The receiver of `clear()`, which keeps the storage of the array.
		return false
	}
	if node.children_count != 2 {
		return true
	}
	typ := unalias_type(tc.field_drop_type(tc.a.child(node, 0)))
	return typ is Array || typ is Map || typ is Unknown
}

// field_drop_block_defaults blocks the types that a declared field default can share storage
// with: those that the field holds, and those that hold the struct of the field. Any literal,
// array element or omitted field of the struct takes that default, and does not clone it.
fn (mut tc TypeChecker) field_drop_block_defaults(mut scan FieldDropScan) {
	mut holders := map[u32]u64{}
	for i, name in scan.types {
		mut seen := map[u32]bool{}
		tc.field_drop_type_mask(scan, tc.parse_type(name), false, mut seen)
		for held, _ in seen {
			holders[held] |= u64(1) << u32(i)
			base := ownership_generic_base_type_name(held)
			if base != held {
				holders[base] |= u64(1) << u32(i)
			}
		}
	}
	for name, fields in tc.structs {
		for field in fields {
			if !field.has_default {
				continue
			}
			mask := holders[name] | tc.field_drop_held(mut scan, field.typ)
			if mask & ~scan.blocked == 0 || tc.field_drop_is_plain(field.typ, 0) {
				continue
			}
			if !tc.field_drop_declared_default_is_new(name, field, 0) {
				scan.blocked |= mask
			}
		}
	}
}

// field_drop_declared_default_is_new reports whether the declared default of the field `field`
// gives each struct `name` a value of its own.
fn (mut tc TypeChecker) field_drop_declared_default_is_new(name u32, field StructField, depth int) bool {
	decl := tc.source_struct_decl_for_name(name) or { return false }
	saved_file := tc.cur_file
	saved_module := tc.cur_module
	defer {
		tc.cur_file = saved_file
		tc.cur_module = saved_module
	}
	if file := tc.a.source_files[decl.pos.id] {
		tc.enter_file(file.name)
	}
	for i in 0 .. decl.children_count {
		source := tc.a.child_node(&decl, i)
		if source.kind == .field_decl && source.value == field.name && source.children_count == 1 {
			return tc.field_drop_default_is_new(tc.a.child(source, 0), field.typ, depth)
		}
	}
	return false
}

// field_drop_omitted_is_new reports whether the fields of the struct `name` that are not in
// `set` get values of their own when a literal omits them.
fn (mut tc TypeChecker) field_drop_omitted_is_new(name u32, set map[string]bool, depth int) bool {
	if depth > 16 {
		return false
	}
	for field in tc.struct_fields_for_type(name) {
		if field.name in set {
			continue
		}
		if field.has_default {
			if !tc.field_drop_is_plain(field.typ, 0)
				&& !tc.field_drop_declared_default_is_new(name, field, depth + 1) {
				return false
			}
		} else if !tc.field_drop_zero_is_new(field.typ, depth + 1) {
			return false
		}
	}
	return true
}

// field_drop_zero_is_new reports whether a `typ` that has no value shares no storage.
fn (mut tc TypeChecker) field_drop_zero_is_new(typ Type, depth int) bool {
	clean := unalias_type(typ)
	match clean {
		Struct {
			return tc.field_drop_omitted_is_new(clean.source_type_id(), map[string]bool{}, depth)
		}
		ArrayFixed {
			return tc.field_drop_zero_is_new(clean.elem_type, depth + 1)
		}
		SumType {
			return tc.ownership_default_has_independent_storage(clean.source_type_id(), []flat.NodeId{}, 0)
		}
		else {
			return true
		}
	}
}

// field_drop_default_is_new reports whether the default `id` of a field of type `typ` gives
// each struct a value of its own.
fn (mut tc TypeChecker) field_drop_default_is_new(id flat.NodeId, typ Type, depth int) bool {
	source := tc.field_drop_unwrap_unsafe(id)
	if !tc.valid_node_id(source) || depth > 16 {
		return false
	}
	node := tc.a.node(source)
	if node.kind in [.nil_literal, .none_expr, .string_literal, .int_literal]
		|| tc.field_drop_is_plain(typ, 0) {
		return true
	}
	clean := unalias_type(unwrap_option_or_result(unalias_type(typ)))
	if clean is Pointer {
		if node.kind != .prefix || node.op != .amp {
			return false
		}
		literal := tc.ownership_unwrap_expr(tc.a.child(node, 0))
		return tc.valid_node_id(literal) && tc.a.node(literal).kind == .struct_init
			&& tc.field_drop_default_is_new(literal, clean.base_type, depth + 1)
	}
	if clean is Struct && node.kind == .struct_init {
		fields := tc.struct_fields_for_type(clean.source_type_id())
		mut set := map[string]bool{}
		for i, child_id in tc.a.children_of(node) {
			child := tc.a.node(child_id)
			if child.kind != .field_init || child.children_count != 1 {
				return false
			}
			mut field_type := Type(Unknown{})
			for j, field in fields {
				if field.name == child.value || (child.value == '' && i == j) {
					field_type = field.typ
					set[field.name] = true
				}
			}
			if !tc.field_drop_default_is_new(tc.a.child(child, 0), field_type, depth + 1) {
				return false
			}
		}
		return tc.field_drop_omitted_is_new(clean.source_type_id(), set, depth + 1)
	}
	if !tc.ownership_type_requires_destruction(clean) {
		return clean is FnType
	}
	name := typ.source_type_id()
	return !tc.ownership_field_default_shares_storage(source, name, 0)
		&& tc.ownership_value_has_independent_storage(source, name, []flat.NodeId{}, 0)
}

// field_drop_unwrap_unsafe returns the value of `unsafe { value }` and `(value)`.
fn (tc &TypeChecker) field_drop_unwrap_unsafe(id flat.NodeId) flat.NodeId {
	mut cur := tc.ownership_unwrap_expr(id)
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind != .block || node.value != 'unsafe' || node.children_count != 1 {
			break
		}
		cur = tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	return cur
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
	return tc.ownership != unsafe { nil } && ((int(id) in tc.ownership.field_drop_assigns
		&& tc.ownership.field_drop_types[unalias_type(typ).source_type_id()])
		|| int(id) in tc.ownership.error_field_assigns)
}

// ownership_note_error_field_assign records the assignment `assign_id` to the field `lhs_id` if
// its type `typ` holds an error, such as `?IError`, `[]IError` or a struct with such a field, and
// a copy of the value shares nothing with it.
fn (mut tc TypeChecker) ownership_note_error_field_assign(lhs_id flat.NodeId, typ Type, assign_id flat.NodeId) {
	if !tc.autofree_mode || tc.a.node(lhs_id).kind != .selector
		|| tc.ownership_type_is_custom_drop_struct(typ)
		|| tc.ownership_drop_methods_for_type(typ).len == 0
		|| tc.ownership_default_clone_missing_method(typ) != none
		|| !tc.field_drop_clone_is_deep(typ, 0) {
		return
	}
	lhs := tc.a.node(lhs_id)
	base := unalias_type(unwrap_all_pointers(unalias_type(tc.resolve_type(tc.a.child(lhs, 0)))))
	holder := tc.field_drop_declaring_struct(base, lhs.value, 0) or { return }
	mut st := tc.ownership_state()
	st.error_field_assigns[int(assign_id)] = holder
	tc.ownership_note_drop_types(st.cur_fn, [
		OwnershipDropEntry{
			type_name: typ.source_type_id()
		},
	])
}

// field_drop_declaring_struct returns the struct that declares the field `name` of a `typ`: the
// type itself, or one that it embeds.
fn (tc &TypeChecker) field_drop_declaring_struct(typ Type, name string, depth int) ?u32 {
	if typ !is Struct || depth > 16 { return none }
	fields := tc.struct_fields_for_type(typ.source_type_id())
	if fields.any(it.name == name) { return typ.source_type_id() }
	for field in fields {
		embedded := embedded_field_type(field) or { continue }
		clean := unalias_type(unwrap_all_pointers(unalias_type(embedded)))
		if holder := tc.field_drop_declaring_struct(clean, name, depth + 1) { return holder }
	}
	return none
}

// field_drop_add_error_holders adds the structs of error_field_assigns to the scan, with each
// struct in their fields that holds an error. A struct is left out if there is no room for all.
fn (mut tc TypeChecker) field_drop_add_error_holders(mut scan FieldDropScan) {
	mut noted := map[u32]bool{}
	for _, name in tc.ownership.error_field_assigns {
		if noted[name] { continue }
		if scan.types.len >= 64 { break }
		noted[name] = true
		mut seen := map[u32]bool{}
		tc.field_drop_type_mask(scan, tc.parse_type(name), false, mut seen)
		mut types := [name]
		for held, _ in seen {
			typ := tc.parse_type(held)
			if held != name && typ is Struct && tc.ownership_drop_methods_for_type(typ).len > 0 {
				types << held
			}
		}
		added := types.filter(it !in scan.types)
		if scan.types.len + added.len > 64 { continue }
		for held in types {
			index := scan.types.index(held)
			scan.error_holders |= u64(1) << u32(if index >= 0 { index } else { scan.types.len })
			if index < 0 { scan.types << held }
		}
	}
}

// ownership_copy_guarded_field reports whether the guard `if name := x.err {` needs a copy of the
// field `source_id`, and makes lowering create it. The body can replace the field, as in
// `if err := x.err { x.err = none return err }`, which frees the previous value. A body that only
// returns the value needs no copy, and neither does a field that no assignment replaces. An
// interface, such as an error, is always copied otherwise. Another value is copied if the body
// assigns a value that must be freed, or calls a function that could do so. The copy is as for
// `name := x.err or {`.
fn (mut tc TypeChecker) ownership_copy_guarded_field(name string, source_id flat.NodeId, typ Type) bool {
	clean_id := tc.ownership_unwrap_expr(source_id)
	guard_id := tc.direct_parent_id(source_id)
	if !tc.valid_node_id(clean_id) || !tc.valid_node_id(guard_id)
		|| tc.a.node(clean_id).kind != .selector {
		return false
	}
	guard := tc.a.node(guard_id)
	branch := tc.a.node(tc.direct_parent_id(guard_id))
	is_safe := !tc.ownership_cur_fn_is_manualfree() && guard.kind == .decl_assign
		&& guard.children_count == 2 && branch.kind == .if_expr && branch.children_count > 1
		&& !tc.a.child_node(guard, 0).is_mut && tc.ownership_type_requires_destruction(typ)
		&& tc.ownership_default_clone_missing_method(typ) == none
		&& tc.ownership_borrowed_copy_missing_clone(clean_id, typ) == none
	mut needs_copy := false
	if is_safe && tc.ownership.replaced_fields[tc.a.node(clean_id).value] {
		body := tc.a.child(branch, 1)
		needs_copy = !tc.ownership_only_returns_value(body, name)
		if needs_copy && unalias_type(typ) !is Interface {
			needs_copy = tc.ownership_body_assigns_field(body)
				|| tc.ownership_body_calls_function(body)
		}
	}
	mut st := tc.ownership_state()
	st.guarded_fields[int(source_id)] = is_safe && st.guarded_fields[int(source_id)] or { true }
	if !needs_copy || !is_safe {
		return false
	}
	st.borrowed_projection_actions[int(source_id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	return true
}

// ownership_body_assigns_field reports whether the code `id` replaces a value that must be freed.
// That can be the guarded field, or an object that contains it.
fn (tc &TypeChecker) ownership_body_assigns_field(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.assign, .selector_assign, .index_assign] && node.op == .assign {
		for i := 0; i < node.children_count; i += 2 {
			target := tc.resolve_type(tc.a.child(node, i))
			if target is Unknown || tc.ownership_type_requires_destruction(target) {
				return true
			}
		}
	}
	return tc.a.children_of(node).any(tc.ownership_body_assigns_field(it))
}

// ownership_body_calls_function reports whether the code `id` calls a function that could assign
// a field: any except those of `builtin`, which can't know the types of the program.
fn (tc &TypeChecker) ownership_body_calls_function(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr, .spawn_expr, .sql_expr, .asm_stmt] {
		return true
	}
	if node.kind == .call {
		name := tc.resolved_call_name(id) or { return true }
		if !tc.ownership_fn_declared_in_builtin(name) {
			return true
		}
	}
	return tc.a.children_of(node).any(tc.ownership_body_calls_function(it))
}

// ownership_only_returns_value reports whether the code `id` uses the variable `name` only in
// `return name`, and has no call or assignment that could replace its source.
fn (tc &TypeChecker) ownership_only_returns_value(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) {
		return true
	}
	node := tc.a.node(id)
	if node.kind in [.call, .assign, .selector_assign, .index_assign, .decl_assign, .fn_literal,
		.lambda_expr]
		|| (node.kind == .ident && node.value == name) {
		return false
	}
	for child in tc.a.children_of(node) {
		is_returned := node.kind == .return_stmt && tc.a.node(child).kind == .ident
		if !is_returned && !tc.ownership_only_returns_value(child, name) {
			return false
		}
	}
	return true
}

// ownership_prepare_replaced_fields records in replaced_fields the names of the fields that some
// assignment replaces: `rec` for `x.rec = Rec{}`, and each field in the type of `x.rec`.
fn (mut tc TypeChecker) ownership_prepare_replaced_fields() {
	tc.ownership.replaced_fields = map[string]bool{}
	if !tc.autofree_mode {
		return
	}
	mut assigned := map[string]bool{}
	for node in tc.a.nodes {
		if node.kind == .selector_assign && node.children_count > 0 {
			assigned[tc.a.child_node(&node, 0).value] = true
		}
	}
	mut seen := map[u32]bool{}
	for _, fields in tc.structs {
		for field in fields {
			if assigned[field.name] {
				tc.ownership.replaced_fields[field.name] = true
				tc.note_replaced_fields(field.typ, mut seen)
			}
		}
	}
}

fn (mut tc TypeChecker) note_replaced_fields(typ Type, mut seen map[u32]bool) {
	clean := unalias_type(typ)
	match clean {
		OptionType, ResultType {
			tc.note_replaced_fields(clean.base_type, mut seen)
		}
		Array, ArrayFixed {
			tc.note_replaced_fields(clean.elem_type, mut seen)
		}
		Map {
			tc.note_replaced_fields(clean.key_type, mut seen)
			tc.note_replaced_fields(clean.value_type, mut seen)
		}
		Struct {
			name := clean.source_type_id()
			if seen[name] {
				return
			}
			seen[name] = true
			for field in tc.struct_fields_for_type(name) {
				tc.ownership.replaced_fields[field.name] = true
				tc.note_replaced_fields(field.typ, mut seen)
			}
		}
		else {}
	}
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
		Interface {
			if !is_ierror_type(typ) { return field_drop_all_types }
			if !scan.has_error_outside {
				// An error in another error adds nothing, so this also ends the recursion.
				scan.has_error_outside = true
				mut mask := u64(0)
				for impl in tc.ierror_impl_names() {
					mask |= tc.field_drop_outside(mut scan, tc.parse_type(impl), 0)
				}
				scan.error_outside = mask
			}
			return scan.error_outside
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
		Interface {
			return is_ierror_type(clean) && tc.ownership_default_clone_missing_method(clean) == none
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
			scan.blocked |= tc.field_drop_pointed(scan, typ.elem_type)
			tc.field_drop_note_type(mut scan, typ.elem_type)
		}
		Channel {
			scan.blocked |= tc.field_drop_reached(mut scan, typ)
		}
		Map {
			scan.blocked |= tc.field_drop_pointed(scan, typ.value_type)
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
			if name in tc.unions {
				scan.blocked |= scan.elements & tc.field_drop_reached(mut scan, typ)
			}
			for field in tc.struct_fields_for_type(name) {
				scan.blocked |= tc.field_drop_pointed(scan, field.typ)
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
		if node.children_count == 0 || !(node.kind in [.selector, .index, .paren, .as_expr, .or_expr]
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

// field_drop_error_place_mask returns the mask of the error holders that a pointer to the storage
// `id` leads into, unless the type of the storage tells that itself.
fn (tc &TypeChecker) field_drop_error_place_mask(mut scan FieldDropScan, id flat.NodeId) u64 {
	_, through, _ := tc.field_drop_place(scan, id)
	mask := through & scan.error_holders
	if mask == 0 { return 0 }
	typ := tc.field_drop_type(id)
	return if tc.field_drop_held(mut scan, typ) != 0 || tc.field_drop_is_plain(typ, 0) {
		0
	} else {
		mask
	}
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

// field_drop_node_effects returns the mask of the types whose values the code `id` may free, or
// keep a pointer to, without the code in its children. It tells apart what an assignment
// replaces: `count = 1` frees nothing.
fn (tc &TypeChecker) field_drop_node_effects(mut scan FieldDropScan, id flat.NodeId) u64 {
	node := tc.a.node(id)
	mut mask := u64(0)
	match node.kind {
		.call {
			if node.children_count > 0 {
				mask = tc.field_drop_call_effects(mut scan, id, node)
			}
		}
		.assign, .selector_assign, .index_assign {
			for i := 0; i < node.children_count; i += 2 {
				target := tc.a.child(node, i)
				typ := tc.field_drop_type(target)
				mask |= tc.field_drop_reached(mut scan, typ) | tc.field_drop_outside(mut scan, typ, 0)
				// An error does not lead back to the struct that holds it.
				mask |= tc.field_drop_error_place_mask(mut scan, target)
			}
		}
		.lock_expr {
			mask = field_drop_all_types
		}
		.prefix {
			if node.op == .arrow {
				mask = field_drop_all_types
			} else if node.op == .amp {
				child := tc.a.child(node, 0)
				_, through, _ := tc.field_drop_place(scan, child)
				mask = through | tc.field_drop_reached(mut scan, tc.field_drop_type(child))
			}
		}
		else {}
	}
	return mask
}

// field_drop_pointed returns the mask of the element types that a `typ` points to.
fn (tc &TypeChecker) field_drop_pointed(scan &FieldDropScan, typ Type) u64 {
	pointer := unalias_type(unwrap_option_or_result(unalias_type(typ)))
	if pointer !is Pointer {
		return 0
	}
	index := scan.types.index(unalias_type(unwrap_all_pointers(pointer)).source_type_id())
	return if index >= 0 { scan.elements & (u64(1) << u32(index)) } else { 0 }
}

// field_drop_pointer_mask returns the mask of the element types that `&child` can point into.
fn (tc &TypeChecker) field_drop_pointer_mask(mut scan FieldDropScan, child flat.NodeId) u64 {
	source := tc.field_drop_unwrap_unsafe(child)
	if !tc.valid_node_id(source) || tc.a.node(source).kind == .struct_init {
		return 0
	}
	node := tc.a.node(source)
	typ := tc.field_drop_type(source)
	if node.kind == .cast_expr {
		// `&Item(ptr)`. The parts of the cast are checked on their own.
		return if tc.field_drop_is_nil_cast(node) {
			0
		} else {
			scan.elements & tc.field_drop_reached(mut scan, typ)
		}
	}
	_, through, _ := tc.field_drop_place(scan, source)
	mut mask := through | tc.field_drop_element_mask(mut scan, source)
	index := scan.types.index(unalias_type(typ).source_type_id())
	if index >= 0 {
		mask |= u64(1) << u32(index)
	}
	return scan.elements & mask
}

// field_drop_is_nil_cast reports whether the cast `node` makes a pointer of nil or a number.
fn (tc &TypeChecker) field_drop_is_nil_cast(node &flat.Node) bool {
	if node.children_count != 1 {
		return false
	}
	source := tc.field_drop_unwrap_unsafe(tc.a.child(node, 0))
	return tc.valid_node_id(source) && tc.a.node(source).kind in [.nil_literal, .int_literal]
}

// field_drop_block_erased blocks the element types that a pointer of type `from` leads to, when
// it becomes a `to` that does not tell so, such as a `voidptr`, or the other way around.
fn (tc &TypeChecker) field_drop_block_erased(mut scan FieldDropScan, from Type, to Type) {
	from_type := unalias_type(unwrap_option_or_result(unalias_type(from)))
	to_type := unalias_type(unwrap_option_or_result(unalias_type(to)))
	if (from_type is Pointer || to_type is Pointer) && !semantic_types_equal(from_type, to_type) {
		scan.blocked |= scan.elements & (tc.field_drop_reached(mut scan, from_type) |
			tc.field_drop_reached(mut scan, to_type))
	}
}

// field_drop_element_mask returns the mask of the types that the storage `id` is part of or
// holds, if that storage is in an array or map: `x.items[0]` or `x.items[0].name`. A new value of
// `x.items` frees it.
fn (tc &TypeChecker) field_drop_element_mask(mut scan FieldDropScan, id flat.NodeId) u64 {
	mut cur := id
	mut is_element := false
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.children_count == 0 || !(node.kind in [.selector, .index, .paren, .as_expr, .prefix,
			.expr_stmt] || (node.kind == .block && node.value == 'unsafe'
			&& node.children_count == 1)) {
			break
		}
		is_element = is_element || node.kind == .index
		cur = tc.a.child(node, 0)
	}
	if !is_element {
		return 0
	}
	_, through, _ := tc.field_drop_place(scan, id)
	return through | tc.field_drop_held(mut scan, tc.field_drop_type(id))
}

// field_drop_element_use returns how an array keeps the element `id`: as a copy if lowering
// makes a clone of it.
fn (tc &TypeChecker) field_drop_element_use(scan &FieldDropScan, id flat.NodeId, elem Type) FieldDropUse {
	source := tc.ownership_unwrap_expr(id)
	if scan.is_manualfree || !tc.valid_node_id(source) {
		return .keep
	}
	typ := tc.field_drop_type(source)
	return if semantic_types_equal(unalias_type(elem), unalias_type(typ))
		&& tc.field_drop_is_cloned(source, typ) {
		.copy
	} else {
		.keep
	}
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
	typ := tc.field_drop_type(source)
	tc.field_drop_block_unknown(mut scan, source, typ)
	if is_voidptr_type(unalias_type(dest)) {
		tc.field_drop_block_erased(mut scan, typ, dest)
	}
	if !(node.kind == .prefix && node.op == .amp)
		&& !(node.kind == .cast_expr && tc.field_drop_is_nil_cast(node)) {
		// The variable, field or result may refer to an element.
		scan.blocked |= tc.field_drop_pointed(scan, typ)
	}
	if owner != 0 && unalias_type(typ) is Pointer && !tc.field_drop_pointer_is_new(scan, source) {
		// The destructor of the owner can free what the pointer refers to.
		scan.blocked |= owner
	}
	is_place, _, _ := tc.field_drop_place(scan, source)
	if is_place && tc.ownership.guarded_fields[int(id)] && tc.field_drop_held(mut scan, dest) == 0 {
		// The guard has a copy, or its body can't replace the field. An assignment can still
		// replace a part of a struct.
		tc.field_drop_walk(mut scan, source, .copy)
		return
	}
	if is_place {
		mut mask := tc.field_drop_place_mask(mut scan, source)
		if !tc.field_drop_is_plain(typ, 0) && unalias_type(typ) !is Pointer {
			mask |= owner
		}
		if mask != 0 {
			same_type := semantic_types_equal(unalias_type(dest), unalias_type(typ))
				|| semantic_types_equal(unalias_type(unwrap_option_or_result(unalias_type(dest))),
					unalias_type(typ))
			if !same_type || scan.is_manualfree || !(tc.field_drop_is_cloned(source, typ)
				|| tc.field_drop_moves_local(scan, source)) {
				scan.blocked |= mask
			}
		}
		tc.field_drop_walk(mut scan, source, .copy)
		return
	}
	if owner != 0 && node.kind !in [.string_literal, .none_expr]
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
	if tc.a.node(id).kind == .or_expr {
		// The clone is that of the field in `x.name or { '' }`.
		return tc.field_drop_is_cloned(tc.a.child(tc.a.node(id), 0), typ)
	}
	if tc.a.node(id).kind !in [.ident, .selector, .index, .as_expr, .prefix] {
		return false
	}
	action := tc.ownership.borrowed_projection_actions[int(id)] or { return false }
	return action == .clone_value && tc.field_drop_clone_is_deep(typ, 0)
}

// field_drop_pointer_is_new reports whether no other pointer to the same storage is known to
// be used after the pointer `id` is stored: it is nil, a new object, the result of a call, or
// the last use of a local variable that has such a value.
fn (tc &TypeChecker) field_drop_pointer_is_new(scan &FieldDropScan, id flat.NodeId) bool {
	mut source := tc.field_drop_unwrap_unsafe(id)
	for tc.valid_node_id(source) && tc.a.node(source).kind == .cast_expr
		&& tc.a.node(source).children_count == 1 {
		source = tc.field_drop_unwrap_unsafe(tc.a.child(tc.a.node(source), 0))
	}
	if !tc.valid_node_id(source) {
		return false
	}
	node := tc.a.node(source)
	if node.kind == .ident {
		if !tc.field_drop_moves_local(scan, source) {
			return false
		}
		scope, decl := tc.field_drop_local_decl(source)
		return tc.field_drop_pointer_is_new(scan, tc.a.child(tc.a.node(decl), 1))
			&& tc.field_drop_pointer_has_no_alias(scope, decl, source, node.value)
	}
	if node.kind == .prefix && node.op == .amp {
		literal := tc.ownership_unwrap_expr(tc.a.child(node, 0))
		return tc.valid_node_id(literal) && tc.a.node(literal).kind == .struct_init
	}
	return node.kind in [.nil_literal, .int_literal, .call]
}

// field_drop_pointer_has_no_alias reports whether the code in `cur` only uses the storage of
// the pointer variable `name`, apart from its declaration `decl` and its move `moved`.
fn (tc &TypeChecker) field_drop_pointer_has_no_alias(cur flat.NodeId, decl flat.NodeId, moved flat.NodeId, name string) bool {
	if cur == moved || !tc.valid_node_id(cur) {
		return true
	}
	node := tc.a.node(cur)
	if node.kind == .ident {
		return node.value != name
	}
	if cur == decl {
		return !tc.ownership_expr_mentions_name(tc.a.child(node, 1), name)
	}
	mut only_reads := node.kind in [.selector, .index]
	if node.kind == .call {
		callee := tc.resolved_call_name(cur) or { '' }
		only_reads = callee.starts_with('C.') || tc.ownership_fn_declared_in_builtin(callee)
	}
	for child in tc.a.children_of(node) {
		if only_reads {
			value := tc.field_drop_unwrap_unsafe(tc.call_arg_value(child))
			if tc.valid_node_id(value) && tc.a.node(value).kind == .ident {
				continue
			}
		}
		if !tc.field_drop_pointer_has_no_alias(child, decl, moved, name) {
			return false
		}
	}
	return true
}

// field_drop_moves_local reports whether `id` is the last mention of a local variable, so
// that the variable does not use its value after it was moved.
fn (tc &TypeChecker) field_drop_moves_local(scan &FieldDropScan, id flat.NodeId) bool {
	node := tc.a.node(id)
	if node.kind != .ident || scan.closures > 0 || !tc.valid_node_id(scan.fn_id) {
		return false
	}
	scope, _ := tc.field_drop_local_decl(id)
	return tc.valid_node_id(scope) && tc.field_drop_last_mention(scope, id, node.value)
}

// field_drop_local_decl returns the declaration of the local variable that `id` names, after
// the block that has it. They are empty when a loop between the declaration and `id` would
// move the variable again.
fn (tc &TypeChecker) field_drop_local_decl(id flat.NodeId) (flat.NodeId, flat.NodeId) {
	node := tc.a.node(id)
	mut cur := id
	for {
		parent := tc.direct_parent_id(cur)
		if !tc.valid_node_id(parent) {
			break
		}
		parent_node := tc.a.node(parent)
		for i, statement in tc.a.children_of(parent_node) {
			decl := tc.a.node(statement)
			if decl.kind == .decl_assign && decl.children_count == 2 && decl.value != 'static'
				&& tc.a.child_node(decl, 0).value == node.value
				&& (parent_node.kind != .for_stmt || i > 2) {
				return parent, statement
			}
		}
		if parent_node.kind in [.for_stmt, .for_in_stmt, .fn_decl, .fn_literal, .lambda_expr,
			.defer_stmt] {
			break
		}
		cur = parent
	}
	return flat.empty_node, flat.empty_node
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
	tc.field_drop_block_unknown(mut scan, id, typ)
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
	tc.field_drop_struct_defaults(mut scan, typ, set, mask)
}

// field_drop_struct_defaults blocks the types `mask` when a literal of type `typ` that sets
// only the fields `set` takes a default that is not a new value.
fn (mut tc TypeChecker) field_drop_struct_defaults(mut scan FieldDropScan, typ Type, set map[string]bool, mask u64) {
	if mask & ~scan.blocked != 0 && !tc.field_drop_omitted_is_new(typ.source_type_id(), set, 0) {
		scan.blocked |= mask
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
	if scan.looped != 0 {
		scan.blocked |= scan.looped & tc.field_drop_node_effects(mut scan, id)
	}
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
			for child in tc.a.children_of(node) {
				if node.kind == .fn_literal && tc.a.node(child).kind == .ident {
					// A captured variable. Each use of it in the body is checked there.
					continue
				}
				tc.field_drop_walk(mut scan, child, if node.kind == .lambda_expr {
					.keep
				} else {
					.stmt
				})
			}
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
			looped := scan.looped
			for i, child in tc.a.children_of(node) {
				if i >= header {
					tc.field_drop_walk(mut scan, child, .stmt)
				} else if i >= 2 {
					// The loop variables share the elements of the container, so the body
					// must not replace them.
					container_type := tc.field_drop_type(child)
					held := tc.field_drop_held(mut scan, unwrap_all_pointers(container_type))
					if scan.is_manualfree || node.op == .amp || container_type is Pointer {
						// A `mut` variable is a pointer to the element.
						scan.blocked |= held | (scan.elements & tc.field_drop_element_mask(mut scan, child))
					}
					tc.field_drop_walk(mut scan, child, if held != 0 {
						.read
					} else {
						.keep
					})
					// The container can be a part of an element: `for s in x.items[0].subs`.
					_, through, _ := tc.field_drop_place(scan, child)
					scan.looped |= held | through
				}
			}
			scan.looped = looped
		}
		.cast_expr {
			if node.children_count == 1 && !tc.field_drop_is_nil_cast(node) {
				tc.field_drop_block_erased(mut scan, tc.field_drop_type(tc.a.child(node, 0)), tc.field_drop_type(id))
			}
			tc.field_drop_walk_children(mut scan, node, 0, .keep)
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
				if node.op == .left_shift && unalias_type(tc.field_drop_type(lhs)) is Array {
					// A bulk append can leave the source and destination with
					// the same elements. Clearing the source must only reset it.
					rhs_type := unalias_type(unwrap_all_pointers(tc.field_drop_type(rhs)))
					if rhs_type is Array || rhs_type is ArrayFixed {
						scan.blocked |= tc.field_drop_held(mut scan, rhs_type)
					}
				}
				scan.blocked |= through & tc.field_drop_effects(mut scan, rhs)
				if through != 0 && !tc.field_drop_is_plain(tc.field_drop_type(rhs), 0) {
					scan.blocked |= through
				}
				tc.field_drop_walk(mut scan, lhs, .read)
				lhs_type := unalias_type(tc.field_drop_type(lhs))
				tc.field_drop_walk(mut scan, rhs, if node.op == .left_shift && lhs_type is Array {
					tc.field_drop_element_use(scan, rhs, lhs_type.elem_type)
				} else {
					.keep
				})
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
				scan.blocked |= tc.field_drop_pointer_mask(mut scan, child)
				scan.blocked |= tc.field_drop_error_place_mask(mut scan, child)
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
		.or_expr {
			// `x.name or { '' }` is the value of the field, or that of the block.
			value := tc.a.child(node, 0)
			mask := tc.field_drop_place_mask(mut scan, value)
			for i in 1 .. node.children_count {
				scan.blocked |= mask & tc.field_drop_effects(mut scan, tc.a.child(node, i))
			}
			tc.field_drop_walk(mut scan, value, use)
			tc.field_drop_walk_children(mut scan, node, 1, .keep)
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
		.assoc {
			tc.field_drop_block_unknown(mut scan, id, tc.field_drop_type(id))
			scan.blocked |= tc.field_drop_held(mut scan, tc.field_drop_type(id))
			tc.field_drop_walk_children(mut scan, node, 0, .keep)
		}
		.struct_init {
			tc.field_drop_block_unknown(mut scan, id, tc.field_drop_type(id))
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
			tc.field_drop_struct_defaults(mut scan, typ, set, mask)
			tc.field_drop_walk_children(mut scan, node, 0, .keep)
		}
		.array_literal {
			typ := unalias_type(tc.field_drop_type(id))
			for child in tc.a.children_of(node) {
				tc.field_drop_walk(mut scan, child, if typ is Array {
					tc.field_drop_element_use(scan, child, typ.elem_type)
				} else {
					.keep
				})
			}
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
	saved_sees := scan.sees_types
	scan.fn_id = id
	scan.sees_types = tc.field_drop_module_sees(scan, node)
	scan.is_manualfree = tc.declaration_has_attribute(id, 'manualfree')
	if tc.infer_decl_generic_params(*node).len > 0 || tc.fn_decl_has_bare_generic_signature_type(node) {
		if scan.sees_types {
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
	scan.sees_types = saved_sees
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
	tc.field_drop_block_unknown(mut scan, id, typ)
	tc.field_drop_note_type(mut scan, typ)
	held := tc.field_drop_held(mut scan, typ)
	if use == .keep {
		scan.blocked |= tc.field_drop_place_mask(mut scan, id)
	}
	if scan.closures > 0 && node.kind == .ident {
		scan.blocked |= held | (scan.elements & tc.field_drop_reached(mut scan, typ))
	}
	if node.kind == .selector && node.children_count > 0 {
		base := tc.field_drop_type(tc.a.child(node, 0))
		container := unalias_type(unwrap_all_pointers(unalias_type(base)))
		if (container is Array && node.value == 'data') || (container is Map && node.value != 'len')
			|| unalias_type(typ) is FnType {
			// A pointer without the type of the elements, or a method with its receiver.
			scan.blocked |= scan.elements & tc.field_drop_reached(mut scan, base)
		}
	}
	// Any code can replace a global, or a value behind a constant pointer.
	if node.kind in [.ident, .selector] && scan.global_names[node.value]
		&& (node.kind == .ident || tc.field_drop_type(tc.a.child(node, 0)) is Unknown) {
		scan.blocked |= tc.field_drop_reached(mut scan, typ)
		if scan.sees_types {
			scan.blocked |= scan.elements & tc.field_drop_outside(mut scan, typ, 0)
		}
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
	is_builtin := tc.ownership_fn_declared_in_builtin(name)
	is_print := is_builtin
		&& name.all_after_last('.') in ['println', 'print', 'eprintln', 'eprint', 'panic']
	looped := scan.looped
	defer { scan.looped = looped }
	for i, operand in operands {
		tc.field_drop_block_unknown(mut scan, operand, tc.field_drop_type(operand))
		if name.starts_with('C.') || (is_known && is_voidptr_type(unalias_type(params[i]))
			&& !(is_builtin && callee.value in ['isnil', 'ptr_str', 'free', 'vmemset', 'vmemcmp'])) {
			tc.field_drop_block_erased(mut scan, tc.field_drop_type(operand), Type(Unknown{}))
		}
		if (is_known && !is_builtin && unalias_type(params[i]) is Pointer)
			|| (!is_known && tc.a.node(operand).is_mut) {
			// The callee gets the address of the element, or of a part of it such as a number.
			scan.blocked |= scan.elements & tc.field_drop_element_mask(mut scan, operand)
		}
		is_place, through, in_heap := tc.field_drop_place(scan, operand)
		mask := tc.field_drop_place_mask(mut scan, operand)
		if frees {
			scan.blocked |= mask | through
		} else if mask != 0 && !is_print
			&& !(has_receiver && callee.value == 'clear' && operands.len == 1
				&& int(operand) in tc.ownership.field_drop_assigns) {
			typ := tc.field_drop_type(operand)
			param := if is_known { params[i] } else { Type(Unknown{}) }
			if i == 0 && has_receiver && !scan.is_manualfree
				&& tc.ownership_array_filter_call_is_fresh(id) {
				// The new array has clones of the elements.
				// The condition must not replace the elements.
				scan.looped |= mask
			} else if i == 0 && has_receiver && operands.len == 1
				&& tc.field_drop_error_method_is_read(callee.value, typ) {
				scan.blocked |= mask & tc.field_drop_outside(mut scan, typ, 0)
			} else if !is_known {
				scan.blocked |= mask
			} else if unalias_type(param) is Pointer && unalias_type(typ) !is Pointer {
				// The callee gets the address of the storage.
				if !semantic_types_equal(unalias_type(unwrap_pointer(unalias_type(param))), unalias_type(typ)) {
					// A builtin container copies the bytes behind a `voidptr`.
					scan.blocked |= mask
				} else if in_heap {
					scan.blocked |= through
				} else {
					scan.blocked |= tc.field_drop_error_place_mask(mut scan, operand)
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

// field_drop_error_method_is_read reports whether the call `err.method()` of an error `typ` gives
// a value that does not use the storage of the error.
fn (tc &TypeChecker) field_drop_error_method_is_read(method string, typ Type) bool {
	return unalias_type(typ) is Interface && is_ierror_type(typ) && (method == 'code'
		|| (method in ['msg', 'str'] && tc.ownership_error_method_returns_copy(method)))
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
	return tc.ownership_parameter_borrow(name, index, param, flat.empty_node, OwnershipBorrowWalk{})
}
