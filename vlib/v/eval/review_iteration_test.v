module eval

import os
import v.tempname

fn review_iteration_matches_native(source string, expected string) {
	dir := os.join_path(os.vtmp_dir(), 'eval_review_iteration_${tempname.unique_token()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'iteration.v')
	os.write_file(path, source + '\nfn main() {\nprintln(iteration_result())\nprintln(\$comptime(iteration_result()))\n}\n') or {
		panic(err)
	}
	native := os.exec([@VEXE, '-no-parallel', '-b', 'c', '-cc', @CCOMPILER, '-gc', 'none', 'run',
		path])
	assert native.exit_code == 0, native.output
	assert native.output == expected + expected, native.output
	mut e := create()
	e.run_text(source + '\nfn main() { println(iteration_result()) }\n') or { panic(err) }
	assert e.stdout() == expected, e.stdout()
}

fn test_eval_iteration_observes_current_array_string_and_range_storage() {
	review_iteration_matches_native('
struct IterationBox {
mut:
	values []int
	text string
}
struct IterationLimit {
	value int
}
struct IterationComputedLimit {
	value int
	unused int = iteration_default()
}
fn iteration_default() int { return 0 }
fn iteration_result() []int {
	mut a := [1, 2, 3]
	mut visits := 0
	for x in a {
		if x < 3 { a << 10 }
		visits++
	}
	mut b := [1, 2, 3]
	mut sum := 0
	for x in b { b[2] = 100; sum += x }
	mut n := 3
	mut turns := 0
	for _ in 0 .. n { if n < 10 { n++ }; turns++ }
	mut rebound := [1, 2, 3]
	mut rebind_sum := 0
	for x in rebound { rebound = [7, 8, 9, 10]; rebind_sum += x }
	mut text := "abc"
	mut byte_sum := 0
	for ch in text { text = "zzzzz"; byte_sum += ch }
	mut ranged := [1, 2, 3]
	mut range_turns := 0
	for _ in 0 .. ranged.len { if ranged.len < 5 { ranged << 0 }; range_turns++ }
	mut fixed := [1, 2, 3]!
	mut fixed_sum := 0
	for x in fixed { fixed[2] = 100; fixed_sum += x }
	mut box := IterationBox{values: [1, 2, 3], text: "abc"}
	mut field_sum := 0
	for x in box.values { box.values = [7, 8, 9, 10]; field_sum += x }
	mut field_bytes := 0
	for ch in box.text { box.text = "zzzzz"; field_bytes += ch }
	mut literal_end := 3
	mut literal_turns := 0
	for _ in 0 .. IterationLimit{value: literal_end}.value {
		if literal_end < 5 { literal_end++ }
		literal_turns++
	}
	mut default_end := 3
	mut default_turns := 0
	for _ in 0 .. IterationComputedLimit{value: default_end}.value {
		if default_end < 5 { default_end++ }
		default_turns++
	}
	return [visits, sum, turns, rebind_sum, byte_sum, range_turns, fixed_sum, field_sum, field_bytes,
		literal_turns, default_turns]
}
', '[5, 103, 10, 28, 585, 5, 103, 28, 585, 5, 3]\n')
}

fn test_eval_iteration_observes_index_only_growth_and_shortened_sources() {
	review_iteration_matches_native('
fn iteration_result() []int {
	mut growing := [1, 2, 3]
	mut last_index := -1
	for i, _ in growing {
		if growing.len < 6 { growing << 0 }
		last_index = i
	}
	mut shortened_array := [1, 2, 3, 4]
	mut array_turns := 0
	for _ in shortened_array { shortened_array = [7, 8]; array_turns++ }
	mut emptied_array := [1, 2, 3]
	mut empty_array_turns := 0
	for _ in emptied_array { emptied_array = []int{}; empty_array_turns++ }
	mut shortened_text := "abcd"
	mut string_turns := 0
	for _ in shortened_text { shortened_text = "xy"; string_turns++ }
	mut emptied_text := "abc"
	mut empty_string_turns := 0
	for _ in emptied_text { emptied_text = ""; empty_string_turns++ }
	mut end := 5
	mut range_turns := 0
	for _ in 0 .. end { end = 2; range_turns++ }
	return [last_index, array_turns, empty_array_turns, string_turns, empty_string_turns,
		range_turns]
}
', '[5, 2, 1, 2, 1, 2]\n')
}

fn test_eval_iteration_captures_calls_slices_and_effectful_lvalues_once() {
	review_iteration_matches_native('
struct IterationCounter {
mut:
	calls int
}
fn iteration_index(mut counter IterationCounter) int {
	counter.calls++
	return 0
}
fn iteration_values(mut counter IterationCounter) []int {
	counter.calls++
	return [1, 2, 3]
}
fn iteration_bound(mut counter IterationCounter) int {
	counter.calls++
	return 3
}
fn iteration_words(text string, mut counter IterationCounter) []string {
	counter.calls++
	return [text, "b", "c"]
}
fn iteration_result() []int {
	mut counter := IterationCounter{}
	mut sum := 0
	for x in iteration_values(mut counter) { sum += x }
	mut bounds := IterationCounter{}
	mut turns := 0
	for _ in 0 .. iteration_bound(mut bounds) { turns++ }
	mut simple_end := 3
	mut compound := 0
	for _ in 0 .. (simple_end + 0) { simple_end++; compound++ }
	mut paren_end := 3
	mut paren_turns := 0
	for _ in 0 .. (paren_end) { if paren_end < 5 { paren_end++ }; paren_turns++ }
	mut buckets := [[1, 2, 3], [10, 20, 30]]
	mut index_counter := IterationCounter{}
	mut index_sum := 0
	for x in buckets[iteration_index(mut index_counter)] {
		index_sum += x
		if buckets[0].len < 5 { buckets[0] << 10 }
	}
	mut index := 0
	mut changing_index_sum := 0
	for x in buckets[index] { index = 1; changing_index_sum += x }
	mut slice_end := 3
	mut sliced := [1, 2, 3, 4]
	for mut x in sliced[1..slice_end] { x *= 10; slice_end-- }
	mut text_end := 3
	mut text_sum := 0
	for ch in "abcd"[1..text_end] { text_sum += ch; text_end-- }
	mut text := "a"
	mut word_counter := IterationCounter{}
	mut parts := 0
	for _ in iteration_words(text, mut word_counter) { text = "x"; parts++ }
	return [counter.calls, sum, bounds.calls, turns, compound, paren_turns,
		index_counter.calls, index_sum, changing_index_sum, sliced[1], sliced[2], text_sum, parts,
		word_counter.calls]
}
', '[1, 6, 1, 3, 3, 3, 1, 26, 51, 20, 30, 197, 3, 1]\n')
}

fn test_eval_iteration_mut_bindings_write_through_before_growth_and_defers() {
	review_iteration_matches_native('
fn iteration_result() []int {
	mut a := [1, 2, 3]
	mut observed := 0
	for i, mut x in a {
		x *= 2
		observed += a[i]
		if a.len < 5 { a << 1 }
	}
	mut b := [1, 2, 3, 4]
	mut events := []int{}
	outer: for i, mut x in b {
		defer { x += 10; events << b[i] }
		x *= 2
		if i == 0 { continue }
		if i == 1 { for _ in 0 .. 1 { continue outer } }
		if i == 2 { break }
	}
	mut deferred := [0]
	for mut x in deferred {
		defer { x++; if deferred.len < 3 { deferred << 0 } }
	}
	mut rebound := [1, 2, 3]
	for mut x in rebound {
		x *= 2
		if rebound.len == 3 { rebound = [7, 8, 9, 10] }
	}
	mut bytes := [u8(255), 1]
	for mut byte in bytes { byte++ }
	for i, byte in bytes {
		assert sizeof(i) == sizeof(int)
		assert sizeof(byte) == 1
		assert byte == u8(i * 2)
	}
	mut fixed := [1, 2, 3]!
	mut fixed_seen := []int{}
	for i, mut x in fixed {
		fixed[2] = 100
		x *= 2
		fixed_seen << fixed[i]
	}
	mut result := a.clone()
	result << observed
	result << b
	result << events
	result << deferred
	result << rebound
	result << int(bytes[0])
	result << int(bytes[1])
	result << fixed[0]
	result << fixed[1]
	result << fixed[2]
	result << fixed_seen
	return result
}
', '[2, 4, 6, 2, 2, 16, 12, 14, 16, 4, 12, 14, 16, 1, 1, 1, 7, 16, 18, 20, 0, 2, 2, 4, 200, 2, 4, 200]\n')
}

fn test_eval_iteration_map_reads_live_values_and_preserves_delete_snapshots() {
	review_iteration_matches_native('
struct IterationPayload {
mut:
	items []int
}
fn iteration_result() []int {
	mut m := {"a": 1, "b": 2}
	mut total := 0
	for _, v in m { m["b"] = 50; total += v }
	mut growing := {"a": 1, "b": 2}
	mut grown_sum := 0
	for k, v in growing { if k == "a" { growing["c"] = 3 }; grown_sum += v }
	mut deleting := {"a": 1, "b": 2, "c": 3}
	mut delete_sum := 0
	for k, v in deleting {
		if k == "a" { deleting.delete("b"); deleting["c"] = 100 }
		delete_sum += v
	}
	mut replacing := {"a": 1, "b": 2}
	mut rebind_sum := 0
	for _, v in replacing { replacing = {"a": 10, "b": 20, "c": 30}; rebind_sum += v }
	mut mutable := {"a": 1, "b": 2}
	mut alias_sum := 0
	for k, mut v in mutable { v += 10; alias_sum += mutable[k]; if k == "a" { mutable["b"] = 30 } }
	mut mut_deleted := {"a": 1, "b": 2, "c": 3}
	for k, mut v in mut_deleted {
		v += 10
		if k == "a" { mut_deleted.delete("b"); mut_deleted["c"] = 50 }
	}
	mut widths := {u8(1): u16(2)}
	for _, mut value in widths { value++ }
	for key, value in widths {
		assert sizeof(key) == 1
		assert sizeof(value) == 2
		assert key == 1 && value == 3
	}
	mut array_map := {"a": [1], "b": [2]}
	mut array_seen := []int{}
	for k, value in array_map {
		if k == "unreachable" { array_map.delete("a") }
		array_map["b"][0] = 99
		array_seen << value[0]
	}
	mut struct_map := {"a": IterationPayload{items: [1]}, "b": IterationPayload{items: [2]}}
	mut struct_seen := []int{}
	for k, value in struct_map {
		if k == "unreachable" { struct_map.delete("a") }
		struct_map["b"].items[0] = 99
		struct_seen << value.items[0]
	}
	mut fixed_map := {"a": [1]!, "b": [2]!}
	mut fixed_seen := []int{}
	for k, value in fixed_map {
		if k == "unreachable" { fixed_map.delete("a") }
		fixed_map["b"][0] = 99
		fixed_seen << value[0]
	}
	return [total, grown_sum, delete_sum, rebind_sum, alias_sum,
		mut_deleted["a"], mut_deleted["c"], mut_deleted.len,
		array_seen[0], array_seen[1], struct_seen[0], struct_seen[1], fixed_seen[0], fixed_seen[1]]
}
', '[51, 6, 6, 51, 51, 11, 60, 2, 1, 99, 1, 99, 1, 2]\n')
}
