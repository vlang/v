module eval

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

fn test_eval_slice_declarations_match_compiled_shared_storage() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := [1, 2, 3]
	mut copied := values[1..]
	copied[0] = 8
	assert values == [1, 8, 3]
	assert copied == [8, 3]
	view := values[..]
	values[1] = 7
	assert view == [1, 7, 3]
	unsafe {
		mut shared := values[..]
		shared[0] = 9
	}
	assert values == [9, 7, 3]
	mut nested := [[1, 2], [3]]
	mut shallow := nested[..]
	shallow[0][0] = 5
	assert nested[0][0] == 5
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
