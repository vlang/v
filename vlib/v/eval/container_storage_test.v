module eval

import os
import v.flat

fn test_eval_array_slices_and_clones_preserve_their_storage_semantics() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := [1, 2, 3]
	mut view := unsafe { values[1..] }
	mut clone := values.clone()
	view[0] = 8
	assert values == [1, 8, 3]
	values[2] = 9
	assert view == [8, 9]
	clone[1] = 4
	assert values == [1, 8, 9]
	assert clone == [1, 4, 3]
	left := unsafe { &values[1] }
	right := unsafe { &view[0] }
	assert left == right
	view = [7]
	unsafe { *right = 6 }
	assert values == [1, 6, 9]
	assert view == [7]
}
')!
}

fn test_eval_array_element_reference_survives_growth_without_retargeting() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := []int{len: 1, cap: 1, init: 3}
	old := unsafe { &values[0] }
	values << 4
	assert values == [3, 4]
	unsafe { *old = 8 }
	assert values == [3, 4]
	assert unsafe { *old } == 8
	assert old != unsafe { &values[0] }
	mut spare := []int{len: 1, cap: 8, init: 5}
	pointer := unsafe { &spare[0] }
	spare << 7
	unsafe { *pointer = 9 }
	assert spare == [9, 7]
	assert pointer == unsafe { &spare[0] }
}
')!
}

fn test_eval_array_borrow_keeps_original_allocation_during_rebinding() ! {
	mut e := create()
	e.run_text('
fn replace(pointer &int, values &[]int) {
	unsafe {
		*values = [9]
		*pointer = 4
	}
}
fn main() {
	mut values := [1, 2]
	old := unsafe { &values[0] }
	replace(old, &values)
	assert values == [9]
	assert unsafe { *old } == 4
}
')!
}

fn test_eval_map_element_reference_is_independent_of_rebinding_and_clone() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := {"one": 1, "two": 2}
	old := unsafe { &values["one"] }
	assert old == unsafe { &values["one"] }
	mut clone := values.clone()
	values["one"] = 3
	assert unsafe { *old } == 3
	unsafe { *old = 4 }
	assert values["one"] == 4
	assert clone["one"] == 1
	clone["one"] = 5
	assert values["one"] == 4
	values = {"one": 8}
	unsafe { *old = 6 }
	assert values["one"] == 8
	assert unsafe { *old } == 6
}
')!
}

fn test_eval_map_mutations_and_iteration_read_referenced_values() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := {"one": 1, "two": 2}
	pointer := unsafe { &values["one"] }
	unsafe { *pointer = 4 }
	assert values.len == 2
	assert values == {"one": 4, "two": 2}
	mut total := 0
	for _, value in values { total += value }
	assert total == 6
	values.delete("two")
	assert values.len == 1
	assert "two" !in values
	values.clear()
	assert values.len == 0
	assert unsafe { *pointer } == 4
}
')!
}

fn test_eval_array_headers_can_view_existing_fixed_array_storage() ! {
	mut e := create()
	e.run_text('
fn sum(values []u32) u32 {
	mut result := u32(0)
	for value in values { result += value }
	return result
}
fn replace(mut values []u32) { values[1] = 12 }
fn main() {
	mut parts := [u32(5), u32(7)]!
	mut header := unsafe {
		array{data: &parts[0], len: parts.len, cap: parts.len, element_size: sizeof(u32)}
	}
	assert sum(header) == 12
	unsafe { replace(mut header) }
	assert parts[1] == 12
}
')!
}

fn test_eval_native_backed_array_header_reads_writes_slices_and_growth() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := []u32{}
	unsafe {
		values.data = malloc(4 * int(sizeof(u32)))
		values.cap = 4
		values.len = 2
	}
	values[0] = 5
	values[1] = 7
	assert values.len == 2
	assert values.cap == 4
	assert values == [u32(5), u32(7)]
	pointer := unsafe { &u32(values.data) }
	assert unsafe { pointer[1] } == 7
	unsafe { pointer[0] = 9 }
	assert values[0] == 9
	mut view := unsafe { values[1..] }
	view[0] = 11
	assert unsafe { pointer[1] } == 11
	values << u32(13)
	assert values == [u32(9), u32(11), u32(13)]
	assert unsafe { pointer[2] } == 13
	mut total := u32(0)
	for value in values { total += value }
	assert total == 33
	clone := values.clone()
	values[0] = 1
	assert clone == [u32(9), u32(11), u32(13)]
	values << [u32(15), u32(17)]
	assert values == [u32(1), u32(11), u32(13), u32(15), u32(17)]
	unsafe { pointer[0] = 20 }
	assert values[0] == 1
}
')!
}

fn test_eval_array_methods_preserve_header_and_allocation_mutations() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := [1, 2, 3]
	assert values.pop() == 3
	values.insert(1, 5)
	values.prepend(8)
	assert values == [8, 1, 5, 2]
	values.delete_many(1, 2)
	assert values == [8, 2]
	values.reverse_in_place()
	assert values == [2, 8]
	values.trim(1)
	assert values == [2]
	values.clear()
	assert values.len == 0
}
')!
}

fn test_eval_array_data_access_uses_capacity_without_changing_length() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut bytes := []u8{cap: 8}
	pointer := unsafe { &u8(bytes.data) }
	assert bytes.len == 0
	unsafe {
		pointer[0] = `a`
		pointer[1] = `b`
		bytes.len = 2
	}
	assert bytes == [u8(`a`), u8(`b`)]
	bytes[1] = `c`
	assert unsafe { pointer[1] } == `c`
	assert bytes.cap == 8
}
')!
}

fn test_eval_map_index_stays_consistent_after_growth_deletion_and_reinsertion() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := map[int]int{}
	for i in 0 .. 2000 { values[i] = i * 3 }
	pointer := unsafe { &values[1999] }
	for i in 0 .. 100 { values.delete(i) }
	assert values.len == 1900
	for i in 100 .. 2000 { assert values[i] == i * 3 }
	for i in 0 .. 100 { values[i] = i + 1 }
	assert values.len == 2000
	assert unsafe { *pointer } == 5997
	unsafe { *pointer = 8 }
	assert values[1999] == 8
	values.clear()
	values[1999] = 12
	assert values.len == 1
	assert values[1999] == 12
	assert unsafe { *pointer } == 8
}
')!
}

fn test_eval_slice_declarations_clone_unless_explicitly_unsafe() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := [1, 2, 3]
	mut copied := values[1..]
	copied[0] = 8
	assert values == [1, 2, 3]
	assert copied == [8, 3]
	snapshot := values[..]
	values[1] = 7
	assert snapshot == [1, 2, 3]
	assert copied == [8, 3]
	unsafe {
		mut shared := values[..]
		shared[0] = 9
	}
	assert values == [9, 7, 3]
	mut nested := [[1, 2], [3]]
	mut deep := nested[..]
	deep[0][0] = 5
	nested[1][0] = 6
	assert nested == [[1, 2], [6]]
	assert deep == [[5, 2], [3]]
}
')!
}

fn test_eval_nested_map_lvalues_insert_fresh_default_containers() ! {
	mut e := create()
	e.run_text('
struct Bucket {
mut:
	counts map[string]int
	items []int
}
fn main() {
	mut values := map[string]map[string]int{}
	values["one"]["a"] = 3
	values["two"]["b"] = 4
	values["one"]["a"]++
	assert values.len == 2
	assert values["one"] == {"a": 4}
	assert values["two"] == {"b": 4}
	assert values["missing"].len == 0
	assert values.len == 2
	mut buckets := map[string]Bucket{}
	buckets["one"].counts["a"] = 7
	buckets["two"].counts["b"] = 8
	buckets["one"].items << 3
	assert buckets.len == 2
	assert buckets["one"].counts == {"a": 7}
	assert buckets["two"].counts == {"b": 8}
	assert buckets["one"].items == [3]
	assert buckets["two"].items.len == 0
}
')!
}

fn test_eval_absent_map_borrows_use_temporary_defaults() ! {
	mut e := create()
	e.run_text('
struct Bucket { mut: value int }
fn set(mut bucket Bucket) { bucket.value = 5 }
fn main() {
	mut values := map[string]Bucket{}
	set(mut values["missing"])
	assert values.len == 0
	pointer := unsafe { &values["missing"] }
	unsafe { pointer.value = 7 }
	assert pointer.value == 7
	assert values.len == 0
}
')!
}

fn test_eval_struct_value_copies_keep_scalars_separate_and_share_dynamic_fields() ! {
	mut e := create()
	e.run_text('
struct Box { mut: value int; items []int }
fn main() {
	mut first := &Box{value: 1, items: [2, 3]}
	mut second := unsafe { *first }
	second.value = 9
	second.items[0] = 8
	assert first.value == 1
	assert first.items == [8, 3]
	assert second.value == 9
	mut third := second
	third.value = 4
	assert second.value == 9
	third.items[1] = 7
	assert first.items == [8, 7]
}
')!
}

fn test_eval_map_move_resets_the_source_and_preserves_moved_element_references() ! {
	mut e := create()
	e.run_text('
struct State { mut: values map[string]int }
fn main() {
	mut state := State{values: {"one": 1}}
	pointer := unsafe { &state.values["one"] }
	mut moved := state.values.move()
	assert state.values.len == 0
	assert moved == {"one": 1}
	state.values["two"] = 2
	moved["one"] = 3
	assert unsafe { *pointer } == 3
	assert state.values == {"two": 2}
	assert moved == {"one": 3}
}
')!
}

fn test_eval_array_reverse_and_spread_insertion_match_compiled_values() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := []int{cap: 12}
	values << [3, 4]
	values.prepend([1, 2])
	values.insert(2, [8, 9])
	assert values == [1, 2, 8, 9, 3, 4]
	mut reverse := values.reverse()
	assert reverse == [4, 3, 9, 8, 2, 1]
	reverse[0] = 7
	assert values == [1, 2, 8, 9, 3, 4]
	mut singleton := [1]
	mut reversed_singleton := singleton.reverse()
	reversed_singleton[0] = 5
	assert singleton == [1]
	assert reversed_singleton == [5]
	mut nested := [[3]]
	nested.prepend([1, 2])
	assert nested == [[1, 2], [3]]
}
')!
}

fn test_eval_array_push_many_preserves_overlapping_source_storage() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := [1, 2, 3]
	unsafe { values.push_many(values.data, values.len) }
	assert values == [1, 2, 3, 1, 2, 3]
	mut bytes := []u8{cap: 2}
	unsafe { bytes.push_many("abc".str, 3) }
	assert bytes == [u8(97), 98, 99]
	unsafe { bytes.push_many(nil, 2) }
	assert bytes.len == 3
}
')!
}

fn test_eval_large_array_reservations_only_materialize_observed_capacity_slots() ! {
	mut e := create()
	e.run_text('
struct LazyNode {
mut:
	value u32
	text string
	children []u32
}
fn make_nodes() []LazyNode { return []LazyNode{cap: 6_291_456} }
fn make_ids() []u32 { return []u32{cap: 7_340_032} }
fn main() {}
')!
	nodes := e.call_function('main', 'make_nodes', []Value{})!.values[0] as ArrayValue
	assert nodes.array_len() == 0
	assert nodes.array_cap() == 6_291_456
	assert nodes.values.cap < 16
	node_data := e.array_data_reference(nodes)!
	backing := node_data.cell.value as ArrayValue
	assert backing.values.len == 0
	assert backing.values.cap < 16
	assert backing.storage.sparse_values.len == 0
	far := e.reference_offset(node_data, 6_291_455)!
	zero := e.reference_read(far)! as StructValue
	assert zero.fields['value']! == Value(i64(0))
	assert zero.fields['text']! == Value('')
	children := zero.fields['children']! as ArrayValue
	assert children.array_len() == 0
	assert backing.storage.sparse_values.len == 1
	updated := e.set_selector_value(zero, 'value', Value(i64(37)))!
	e.reference_write(far, updated)!
	assert (e.reference_read(far)! as StructValue).fields['value']! == Value(i64(37))
	assert nodes.array_len() == 0
	assert backing.storage.sparse_values.len == 1
	neighbor := e.reference_read(e.reference_offset(node_data, 6_291_454)!)! as StructValue
	assert neighbor.fields['value']! == Value(i64(0))
	neighbor_children := neighbor.fields['children']! as ArrayValue
	assert voidptr(neighbor_children.storage) != voidptr(children.storage)
	assert backing.storage.sparse_values.len == 2
	mut index_rejected := false
	e.array_element_value(nodes, 0) or {
		assert err.msg().contains('out of bounds'), err.msg()
		index_rejected = true
	}
	assert index_rejected
	mut capacity_rejected := false
	e.reference_read(e.reference_offset(node_data, 6_291_456)!) or {
		assert err.msg().contains('out of bounds'), err.msg()
		capacity_rejected = true
	}
	assert capacity_rejected
	ids := e.call_function('main', 'make_ids', []Value{})!.values[0] as ArrayValue
	assert ids.array_cap() == 7_340_032
	assert ids.values.cap < 16
	ids_data := e.array_data_reference(ids)!
	last_id := e.reference_offset(ids_data, 7_340_031)!
	e.reference_write(last_id, Value(i64(0x11223344)))!
	byte_data := e.cast_reference(ids_data,
		flat.source_type_composition_one(.pointer, flat.source_type_u8))! as ReferenceValue
	e.reference_write(e.reference_offset(byte_data, i64(7_340_031) * 4 + 1)!, Value(i64(0x55)))!
	assert e.reference_read(last_id)! == Value(i64(0x11225544))
	assert ids.array_len() == 0
	ids_backing := ids_data.cell.value as ArrayValue
	assert ids_backing.values.cap < 16
	assert ids_backing.storage.sparse_values.len == 1
}

fn test_eval_capacity_methods_reserve_logical_storage_without_host_capacity_allocations() ! {
	mut e := create()
	e.run_text('fn main() {}')!
	initial := ArrayValue{ elem_type_name: flat.source_type_int, values: [Value(i64(7))] }
	old := e.array_data_reference(initial)!
	ensured_result := e.call_array_mutating_method(initial, 'ensure_cap', [Value(i64(6_291_456))])!
	ensured := ensured_result.receiver as ArrayValue
	assert ensured.array_len() == 1
	assert ensured.array_cap() >= 6_291_456
	assert ensured.values.cap < 16
	assert e.array_element_value(ensured, 0)! == Value(i64(7))
	e.reference_write(old, Value(i64(9)))!
	assert e.array_element_value(ensured, 0)! == Value(i64(7))
	grown_result := e.call_array_mutating_method(ensured, 'grow_cap', [Value(i64(1_048_576))])!
	grown := grown_result.receiver as ArrayValue
	assert grown.array_len() == 1
	assert grown.array_cap() >= 7_340_032
	assert grown.values.cap < 16
	assert e.array_element_value(grown, 0)! == Value(i64(7))
}

fn test_eval_sparse_array_header_and_byte_views_match_native_storage() ! {
	source := '
struct ReservedNode {
mut:
	value u32
	text string
}
fn set_first(mut values []ReservedNode) { values[0].value = 19 }
fn main() {
	mut values := []ReservedNode{cap: 8}
	unsafe {
		pointer := &ReservedNode(values.data)
		pointer[6] = ReservedNode{value: 17, text: "far"}
		assert values.len == 0
		// Spare capacity of `[]T{cap: n}` is uninitialized native memory (`-gc none`
		// uses malloc), so write the slot before it is read through the header.
		pointer[1] = ReservedNode{}
		assert pointer[1].value == 0
		mut header := array{data: pointer + 6, len: 1, cap: 1, element_size: sizeof(ReservedNode)}
		set_first(mut header)
		assert pointer[6].value == 19
		assert pointer[6].text == "far"
		pointer[0] = ReservedNode{value: 0x11223344, text: "first"}
		bytes := &u8(pointer)
		bytes[1] = 0x55
		values.len = 2
		assert values[0].value == u32(0x11225544)
		assert values[1].value == 0
	}
	values << ReservedNode{value: 3, text: "third"}
	mut view := unsafe { values[1..] }
	view[1].value = 4
	assert values[2].value == 4
	assert values.len == 3
	values.ensure_cap(32)
	assert values.cap >= 32
	assert values[0].text == "first"
	assert values[2].value == 4
	println("reserved storage passed")
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_sparse_capacity_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source)!
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', file])
	assert compiled.exit_code == 0, compiled.output
	assert compiled.output == 'reserved storage passed\n'
	mut e := create()
	e.run_text(source)!
	assert e.stdout() == compiled.output
}
