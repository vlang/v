module eval

fn test_eval_array_callbacks_bind_it_and_short_circuit() {
	mut e := create()
	e.run_text('
fn positive(value int, calls &int) bool {
	unsafe { *calls += 1 }
	return value > 0
}

fn twice(value int) int { return value * 2 }

fn main() {
	values := [-1, 2, 3]
	mut calls := 0
	assert values.any(positive(it, &calls))
	assert calls == 2
	calls = 0
	assert !values.all(positive(it, &calls))
	assert calls == 1
	assert values.filter(it > 0) == [2, 3]
	assert values.map(it * 2) == [-2, 4, 6]
	assert values.map(twice) == [-2, 4, 6]
	assert values.map(fn (item int) int { return item + 1 }) == [0, 3, 4]
	assert [1, 2].map([it, it + 1].map(it * 3)) == [[3, 6], [6, 9]]
	empty := []int{}
	assert !empty.any(it > 0)
	assert empty.all(it > 0)
	assert empty.filter(it > 0).len == 0
	lengths := []string{}.map(it.len)
	assert sizeof(lengths[0]) == sizeof(int)
	wide := []int{}.map(fn (item int) u64 { return u64(item) })
	assert sizeof(wide[0]) == sizeof(u64)
}
') or { panic(err) }
}

fn test_eval_enum_flag_methods_preserve_type_and_mutation() {
	mut e := create()
	e.run_text('
@[flag]
enum Permission { read write execute }
fn main() {
	mut flags := Permission.read
	flags.set(.write)
	assert flags.has(.read | .execute)
	assert !flags.all(.read | .execute)
	assert flags.all(.read | .write)
	flags.clear(.write)
	assert !flags.has(.write)
	flags.toggle(.execute)
	assert flags.all(.read | .execute)
	flags.set_all()
	assert flags.all(.read | .write | .execute)
	flags.clear_all()
	assert !flags.has(.read | .write | .execute)
}
') or { panic(err) }
}

fn test_eval_runtime_string_adapters_preserve_bytes_and_options() {
	mut e := create()
	e.run_text('
fn main() {
	assert "a\\x00z".bytes() == [u8(97), 0, 122]
	assert " A|B ".trim_space().to_lower().split("|") == ["a", "b"]
	assert "ÄA".to_lower_ascii() == "Äa"
	assert "ÄA".to_lower() == "äa"
	assert ("abc".index("b") or { -1 }) == 1
	assert ("abc".index("missing") or { -1 }) == -1
}
') or { panic(err) }
}
