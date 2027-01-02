module ssa

import v.flat

// Bounds checks of `a[i]` for arrays, strings and fixed arrays.
//
// The C backend checks an index in `array_get`/`array_set`, `string_at` and
// `v_fixed_index`. Native code computes the element address inline, so the
// builder emits the check itself: one unsigned compare of the index with the
// length (which also rejects a negative index) and a branch to a cold block that
// calls `__ssa_bounds_panic`. The checks are skipped where the C backend skips
// them: `-no-bounds-checking`, `@[direct_array_access]` functions, `unsafe {}`
// blocks, and reads the transform proved in range; `-force-bounds-checking`
// keeps them in the last two cases.

const bounds_panic_fn_name = '__ssa_bounds_panic'

// IndexCheckKind selects the panic message of a failed bounds check.
enum IndexCheckKind {
	array_get
	array_set
	string_at
	fixed_array
	slice_order
	slice_end
	slice_start
	delete_last
}

// register_bounds_panic_stub registers the cold panic helper of bounds checks.
fn (mut b Builder) register_bounds_panic_stub() {
	params := [b.i64_type, b.i64_type, b.i64_type]
	if func_id := b.register_runtime_function(bounds_panic_fn_name, b.void_type, params) {
		b.generate_bounds_panic_body(func_id)
	}
}

// generate_bounds_panic_body emits `__ssa_bounds_panic(kind, index, len)`, which
// panics with the message of the C backend's check selected by `kind`.
fn (mut b Builder) generate_bounds_panic_body(func_id int) {
	entry := b.m.add_block(func_id, 'entry')
	kind := b.func_add_argument(func_id, b.i64_type, 'kind')
	index := b.func_add_argument(func_id, b.i64_type, 'index')
	length := b.func_add_argument(func_id, b.i64_type, 'len')
	int_str_ref := b.m.add_value(.func_ref, b.str_type, 'int_str', b.runtime_fn_id('int_str'))
	plus_ref := b.m.add_value(.func_ref, b.str_type, 'string__plus', b.runtime_fn_id('string__plus'))
	panic_ref := b.m.add_value(.func_ref, b.void_type, 'panic', b.runtime_fn_id('panic'))
	// Message parts of array__get, array__set, string__at, v_fixed_index and
	// array__slice, and of array__delete_last. A part with two entries prints
	// only `index`, a part with one entry is the whole message.
	parts := [
		['array.get: index out of range (i,a.len):', ', ', ''],
		['array.set: index out of range (i,a.len):', ', ', ''],
		['string index out of range(idx,s.len):', ', ', ''],
		['fixed array index out of range (index: ', ', len: ', ')'],
		['array.slice: invalid slice index (start>end):', ', ', ''],
		['array.slice: slice bounds out of range (', ' >= ', ')'],
		['array.slice: slice bounds out of range (start<0):', ''],
		['array.delete_last: array is empty'],
	]
	mut cur := entry
	for i, part in parts {
		mut message_block := cur
		if i < parts.len - 1 {
			message_block = b.m.add_block(func_id, 'bounds_panic_message')
			next := b.m.add_block(func_id, 'bounds_panic_next')
			kind_value := b.m.get_or_add_const(b.i64_type, '${i}')
			is_kind := b.block_instr2(.eq, cur, b.i1_type, kind, kind_value)
			b.block_instr3(.br, cur, b.void_type, is_kind, ValueID(message_block), ValueID(next))
			cur = next
		}
		mut message := b.m.add_value(.string_literal, b.str_type, part[0], 0)
		mut pieces := []ValueID{}
		if part.len > 1 {
			pieces << b.block_instr2(.call, message_block, b.str_type, int_str_ref, index)
		}
		if part.len > 2 {
			len_text := b.block_instr2(.call, message_block, b.str_type, int_str_ref, length)
			pieces << b.m.add_value(.string_literal, b.str_type, part[1], 0)
			pieces << len_text
		}
		for piece in pieces {
			message = b.block_instr3(.call, message_block, b.str_type, plus_ref, message, piece)
		}
		if part.len > 2 && part[2].len > 0 {
			suffix := b.m.add_value(.string_literal, b.str_type, part[2], 0)
			message = b.block_instr3(.call, message_block, b.str_type, plus_ref, message, suffix)
		}
		b.block_instr2(.call, message_block, b.void_type, panic_ref, message)
		b.end_panic_stub_call(message_block)
	}
}

// collect_direct_array_access records the target of an `@attributes:` directive
// that lists `direct_array_access`, the same way cgen's fn_gen_selection_info
// does; `-force-bounds-checking` ignores the attribute.
fn (mut b Builder) collect_direct_array_access(directive flat.Node) {
	if b.force_bounds_checks || !directive.value.starts_with('@attributes:') {
		return
	}
	mut found := false
	for raw in directive.generic_params() {
		if raw.trim_space() == 'direct_array_access' {
			found = true
			break
		}
	}
	if !found {
		return
	}
	target_idx := directive.value['@attributes:'.len..].int()
	if target_idx < 0 || target_idx >= b.a.nodes.len {
		return
	}
	b.direct_array_access_nodes[target_idx] = true
	target := b.a.nodes[target_idx]
	if target.pos.is_valid() {
		b.direct_array_access_positions[fn_source_position_key(target)] = true
	}
}

// fn_has_direct_array_access reports whether the declaration `node` at
// `node_index` has `@[direct_array_access]`. Concrete copies of a generic
// function keep the source position of the declaration that has the attribute.
fn (b &Builder) fn_has_direct_array_access(node_index int, node flat.Node) bool {
	if node.pos.is_valid() {
		return b.direct_array_access_positions[fn_source_position_key(node)]
	}
	return b.direct_array_access_nodes[node_index]
}

@[inline]
fn fn_source_position_key(node flat.Node) u64 {
	return (u64(node.pos.id) << 32) | u64(node.pos.offset)
}

// index_needs_bounds_check reports whether the `.index` node `node` is checked.
@[inline]
fn (b &Builder) index_needs_bounds_check(node &flat.Node) bool {
	if b.checked_unsafe {
		// `-checked-unsafe` keeps the checks that `unsafe` and
		// `@[direct_array_access]` normally skip, like the C backend. Only a
		// transform-proven in-range index stays unchecked, unless
		// `-force-bounds-checking` asks for it too.
		return b.force_bounds_checks || !node.is_in_range_index()
	}
	if !b.bounds_checks || b.unsafe_depth > 0 {
		return false
	}
	if b.force_bounds_checks {
		return true
	}
	return !b.fn_direct_array_access && !node.is_in_range_index()
}

// take_index_check_kind returns the check kind of a dynamic array index and
// clears the pending `array.set` mark, so that nested indexes report `array.get`.
@[inline]
fn (mut b Builder) take_index_check_kind() IndexCheckKind {
	if b.index_store_pending {
		b.index_store_pending = false
		return .array_set
	}
	return .array_get
}

// emit_index_bounds_check branches to a panic when `index` is not below `length`.
fn (mut b Builder) emit_index_bounds_check(index ValueID, length ValueID, kind IndexCheckKind) {
	fn_id := b.runtime_fn_lookup(bounds_panic_fn_name) or { return }
	zero := b.arm64_zero_index(index)
	index64 := if zero {
		b.m.get_or_add_const(b.i64_type, '0')
	} else {
		b.coerce_int_value(index, b.i64_type)
	}
	length64 := b.coerce_int_value(length, b.i64_type)
	// Put constants on the right for ARM64 immediate comparisons. At
	// index zero the unsigned check reduces to a branch on an empty length.
	out_of_range := if zero {
		b.emit2(.eq, b.i1_type, length64, index64)
	} else if b.m.values[index64].kind == .constant && b.m.target.arch == 'arm64' {
		b.emit2(.ule, b.i1_type, length64, index64)
	} else {
		b.emit2(.uge, b.i1_type, index64, length64)
	}
	b.emit_bounds_failure_branch(fn_id, out_of_range, kind, index64, length64)
}

// emit_bounds_failure_branch branches to a cold call of the bounds panic helper
// when `failed` is true, and continues in a new block otherwise.
fn (mut b Builder) emit_bounds_failure_branch(fn_id int, failed ValueID, kind IndexCheckKind, index ValueID, length ValueID) {
	fail := b.m.add_block(b.cur_func, 'bounds_fail')
	ok := b.m.add_block(b.cur_func, 'bounds_ok')
	b.emit3(.br, b.void_type, failed, ValueID(fail), ValueID(ok))
	b.cur_block = fail
	fn_ref := b.m.add_value(.func_ref, b.void_type, bounds_panic_fn_name, fn_id)
	kind_value := b.m.get_or_add_const(b.i64_type, '${int(kind)}')
	b.emit4(.call, b.void_type, fn_ref, kind_value, index, length)
	b.end_internal_panic(fail)
	b.cur_block = ok
}

// range_needs_bounds_check reports whether the slice `a[lo..hi]` in `node` is
// checked; `a#[lo..hi]` clamps its bounds instead.
@[inline]
fn (b &Builder) range_needs_bounds_check(node &flat.Node) bool {
	return node.op != .gated_index && b.index_needs_bounds_check(node)
}

// emit_slice_bounds_check panics like `array.slice` of the C backend unless
// `0 <= start <= end <= length`. The checks run in the same order as there.
fn (mut b Builder) emit_slice_bounds_check(start ValueID, end ValueID, length ValueID) {
	fn_id := b.runtime_fn_lookup(bounds_panic_fn_name) or { return }
	start64 := b.coerce_int_value(start, b.i64_type)
	end64 := b.coerce_int_value(end, b.i64_type)
	length64 := b.coerce_int_value(length, b.i64_type)
	order := b.emit2(.gt, b.i1_type, start64, end64)
	b.emit_bounds_failure_branch(fn_id, order, .slice_order, start64, end64)
	past_end := b.emit2(.gt, b.i1_type, end64, length64)
	b.emit_bounds_failure_branch(fn_id, past_end, .slice_end, end64, length64)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	negative := b.emit2(.lt, b.i1_type, start64, zero)
	b.emit_bounds_failure_branch(fn_id, negative, .slice_start, start64, zero)
}

fn (b &Builder) arm64_zero_index(index ValueID) bool {
	value := b.m.values[index]
	return value.kind == .constant && value.name == '0' && b.m.target.arch == 'arm64'
}

// array_ptr_len loads the `len` of the array or string header at `array_ptr`.
fn (mut b Builder) array_ptr_len(array_ptr ValueID) ValueID {
	len_ptr := b.get_field_ptr(array_ptr, 'len')
	return b.emit1(.zext, b.i64_type, b.block_load_native_int(b.cur_block, len_ptr))
}

// fixed_array_check_len returns the length of a fixed array type, or none when
// it cannot be folded, in which case the index is left unchecked.
fn (mut b Builder) fixed_array_check_len(type_name_id u32) ?ValueID {
	text := b.resolved_fixed_array_len_text(type_name_id)?
	if !b.is_decimal_int_text(text) {
		return none
	}
	return b.m.get_or_add_const(b.i64_type, text)
}

// emit_fixed_array_bounds_check checks `index` against the length of a fixed
// array; a literal index was already checked by the checker.
fn (mut b Builder) emit_fixed_array_bounds_check(node &flat.Node, index ValueID, type_name_id u32) {
	if !b.index_needs_bounds_check(node) || b.a.child_node(node, 1).kind == .int_literal {
		return
	}
	length := b.fixed_array_check_len(type_name_id) or { return }
	b.emit_index_bounds_check(index, length, .fixed_array)
}

struct IndexHeader {
mut:
	length       ?ValueID
	data         ValueID
	element_size ValueID
}

// Use the same target layout as array construction for known element types.
// Expose it as a constant so ARM64 can fold the scale into the address.
fn (mut b Builder) arm64_array_stride(node &flat.Node, ptr ValueID) ValueID {
	container := b.checked_expr_type_name(b.a.child(node, 0))
	if flat.source_type_shape(container).has(.array_type) {
		elem := indexed_elem_type_name(container)
		// Only explicit pointers have a guaranteed pointer stride. Fixed
		// arrays also lower to pointers but store their elements inline.
		if flat.source_type_shape(elem).has(.pointer) {
			return b.m.get_or_add_const(b.i64_type, b.m.target.ptr_size.str())
		}
		base := b.type_alias_target(elem) or { elem }
		if typ := b.primitive_type_id(base) {
			// A local struct can shadow an alias from another module.
			if typ != b.void_type && (base == elem || b.resolve_type(elem) == typ) {
				size := b.m.type_size(typ)
				return b.m.get_or_add_const(b.i64_type, size.str())
			}
		}
		// Use the layout from array construction only when the registered
		// name and module-local resolution agree on a populated struct.
		if typ := b.struct_types[elem] {
			layout := b.m.type_store.types[typ]
			if layout.kind == .struct_t && layout.fields.len > 0 && b.resolve_type(elem) == typ {
				size := b.m.type_size(typ)
				if size > 0 {
					return b.m.get_or_add_const(b.i64_type, size.str())
				}
			}
		}
	}
	return b.block_load_array_int_field(b.cur_block, ptr, 5)
}

// Capture fields before evaluating the index, which can replace the array or string.
// Only the immediately preceding load is known to still match its storage.
fn (mut b Builder) index_header(node &flat.Node, base ValueID, base_typ TypeID) IndexHeader {
	mut header := IndexHeader{}
	if base_typ != b.array_type && base_typ != b.str_type {
		return header
	}
	checked := b.index_needs_bounds_check(node)
	direct := b.m.target.arch == 'arm64'
	value := b.m.values[base]
	if value.kind == .instruction && (checked || direct) {
		instr := b.m.instrs[value.index]
		block := b.m.blocks[b.cur_block]
		if instr.op == .load && instr.operands.len == 1 && block.instrs.len > 0
			&& block.instrs.last() == base
			&& b.value_type(instr.operands[0]) == b.m.type_store.get_ptr(base_typ) {
			ptr := instr.operands[0]
			if checked {
				header.length = b.array_ptr_len(ptr)
			}
			if direct {
				data_ptr := b.get_field_ptr(ptr, if base_typ == b.str_type { 'str' } else { 'data' })
				header.data = b.emit1(.load, b.m.type_store.get_ptr(b.i8_type), data_ptr)
				if base_typ == b.array_type {
					header.element_size = b.arm64_array_stride(node, ptr)
				}
			}
			return header
		}
	}
	if checked {
		header.length = b.load_struct_field_from_value(base, base_typ, 'len')
	}
	return header
}

// emit_array_value_bounds_check checks the index when a length was captured.
fn (mut b Builder) emit_array_value_bounds_check(length ?ValueID, index ValueID, kind IndexCheckKind) {
	if len_value := length {
		b.emit_index_bounds_check(index, len_value, kind)
	}
}

// const_array_literal_len returns the element count of the constant array
// literal named by the identifier `id`.
fn (mut b Builder) const_array_literal_len(id flat.NodeId) ValueID {
	expr_id := b.lookup_const_expr(b.a.nodes[int(id)].value_text()) or { flat.NodeId(-1) }
	count := if int(expr_id) >= 0 { b.a.nodes[int(expr_id)].children_count } else { 0 }
	return b.m.get_or_add_const(b.i64_type, '${count}')
}

// build_index_lvalue_addr builds the address of an assignment target; a failed
// bounds check of the `a[i]` of `a[i] = x` is reported as `array.set`.
fn (mut b Builder) build_index_lvalue_addr(lhs_id flat.NodeId, lhs flat.Node, op flat.Op) ValueID {
	b.index_store_pending = op == .assign && lhs.kind == .index
	addr := b.build_lvalue_addr(lhs_id)
	b.index_store_pending = false
	if op == .assign && lhs.kind == .index && lhs.children_count > 0 {
		// The row of a nested fixed array is addressed as the pointer to its
		// elements. A store needs the type of the whole row, or it would write
		// the address of the new value instead of its elements.
		base_name := b.fixed_array_expr_type_name(b.a.child(&lhs, 0)) or { return addr }
		row_name := b.fixed_array_elem_type_name(base_name)
		if b.is_fixed_array_type_name(row_name) {
			row_type := b.resolve_struct_storage_type(row_name, b.cur_module)
			return b.emit1(.bitcast, b.m.type_store.get_ptr(row_type), addr)
		}
	}
	return addr
}

// emit_delete_last_check panics like `array.delete_last` of the C backend when
// the array with the length `length` is empty.
fn (mut b Builder) emit_delete_last_check(length ValueID) {
	fn_id := b.runtime_fn_lookup(bounds_panic_fn_name) or { return }
	zero := b.m.get_or_add_const(b.i64_type, '0')
	empty := b.emit2(.eq, b.i1_type, length, zero)
	b.emit_bounds_failure_branch(fn_id, empty, .delete_last, zero, zero)
}

// node_contains_call reports whether evaluating the expression `id` can call a
// function, which may resize or replace an array that is being stored into.
fn (b &Builder) node_contains_call(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= b.a.nodes.len {
		return false
	}
	node := b.a.nodes[int(id)]
	if node.kind == .call {
		return true
	}
	if node.kind in [.fn_literal, .lambda_expr] {
		return false
	}
	for i in 0 .. node.children_count {
		if b.node_contains_call(b.a.child(&node, i)) {
			return true
		}
	}
	return false
}

// is_array_header_path reports whether `id` names the storage of a dynamic
// array through variables, fields, call-free indexes and dereferences, so that
// its address can be taken without side effects.
fn (b &Builder) is_array_header_path(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= b.a.nodes.len {
		return false
	}
	node := b.a.nodes[int(id)]
	match node.kind {
		.ident {
			name := node.value_text()
			return b.vars.has(name) || name in b.global_vars
		}
		.paren, .selector {
			return node.children_count > 0 && b.is_array_header_path(b.a.child(&node, 0))
		}
		.index {
			return node.children_count == 2 && node.value_text() != 'range'
				&& !b.node_contains_call(b.a.child(&node, 1))
				&& b.is_array_header_path(b.a.child(&node, 0))
		}
		.prefix {
			return node.op == .mul && node.children_count > 0
				&& !b.node_contains_call(b.a.child(&node, 0))
		}
		else {}
	}
	return false
}

fn (b &Builder) array_store_unwrap_parens(id flat.NodeId) flat.Node {
	mut node := b.a.nodes[int(id)]
	for node.kind == .paren && node.children_count > 0 {
		node = b.a.nodes[int(b.a.child(&node, 0))]
	}
	return node
}

// build_array_store_after_rhs builds `a[i] = rhs` when `rhs` calls a function.
// Like `array_set` of the C backend, the address of the array and the index are
// taken first, while the length and the data pointer are read after `rhs`, which
// can grow, shrink or reallocate the array. It returns false when the store is
// not such an array store and nothing was emitted.
fn (mut b Builder) build_array_store_after_rhs(lhs_id flat.NodeId, lhs flat.Node, rhs_id flat.NodeId) bool {
	if lhs.kind != .index || lhs.children_count != 2 || lhs.value_text() == 'range'
		|| !b.node_contains_call(rhs_id) {
		return false
	}
	base_id := b.a.child(&lhs, 0)
	type_name := b.checked_expr_type_name(base_id)
	shape := flat.source_type_shape(type_name)
	if !shape.has(.array_type) || shape.has(.map_type) || shape.has(.pointer)
		|| b.is_fixed_array_type_name(type_name) {
		return false
	}
	base := b.array_store_unwrap_parens(base_id)
	// A dereferenced call already returns the header address. Evaluate it once
	// before the index and keep the data load after the RHS.
	deref_call := base.kind == .prefix && base.op == .mul && base.children_count == 1
		&& b.array_store_unwrap_parens(b.a.child(&base, 0)).kind == .call
	if !deref_call && !b.is_array_header_path(base_id) {
		return false
	}
	array_ptr_type := b.m.type_store.get_ptr(b.array_type)
	b.check_wide_integer_index(lhs)
	mut array_ptr := b.build_lvalue_addr(base_id)
	if b.value_type(array_ptr) == b.m.type_store.get_ptr(array_ptr_type) {
		array_ptr = b.emit1(.load, array_ptr_type, array_ptr)
	}
	if b.value_type(array_ptr) != array_ptr_type {
		// The address computation has no side effects, so the regular path can
		// rebuild it.
		return false
	}
	index := b.build_index_operand(base_id, b.a.child(&lhs, 1))
	rhs := b.build_expr(rhs_id)
	if b.index_needs_bounds_check(&lhs) {
		b.emit_index_bounds_check(index, b.array_ptr_len(array_ptr), .array_set)
	}
	elem_type := b.index_elem_type(lhs_id, lhs)
	addr := b.build_array_data_index_addr(array_ptr, index, elem_type)
	b.emit2(.store, b.void_type, b.coerce_value_for_type(rhs, b.deref_type(addr)), addr)
	return true
}
