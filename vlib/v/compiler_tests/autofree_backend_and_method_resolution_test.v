import os

fn test_autofree_backend_override_keeps_its_own_cleanup() {
	root := os.join_path(os.vtmp_dir(), 'autofree_backend_cleanup_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'variants'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "cleanup_fixture" }')!
	os.write_file(os.join_path(root, 'variants', 'values.v'), 'module variants
pub fn value(flag bool) int {
	generic_values := [1, 2, 3]
	if flag {
		generic_text := "generic".clone()
		return generic_text.len
	}
	return generic_values.len
}
pub fn loops() {
	for _ in 0 .. 3 {
		generic_values := [1, 2]
		assert generic_values.len == 2
	}
}
pub fn empty() {
	generic_values := [1, 2]
	assert generic_values.len == 2
}
')!
	os.write_file(os.join_path(root, 'variants', 'values.c.v'), 'module variants
pub fn value(flag bool) int {
	selected_text := "selected".clone()
	if flag {
		return selected_text.len
	}
	{
		inner := "inner".clone()
		assert inner.len == 5
	}
	return selected_text.len
}
pub fn loops() {
	for i in 0 .. 3 {
		selected_text := "selected".clone()
		assert selected_text.len == 8
		if i == 1 { continue }
		if i == 2 { break }
	}
}
pub fn empty() {}
')!
	os.write_file(os.join_path(root, 'main.v'), 'import variants
import strings

@[manualfree]
fn check_repeat() {
	value := strings.repeat(`x`, 3)
	assert value == "xxx"
	repeated := strings.repeat_string("ab", 2)
	assert repeated == "abab"
	unsafe {
		value.free()
		repeated.free()
	}
}

fn main() {
	eprintln("BEGIN values")
	assert variants.value(true) == 8
	assert variants.value(false) == 8
	eprintln("END values")
	eprintln("BEGIN loops")
	variants.loops()
	eprintln("END loops")
	eprintln("BEGIN empty")
	variants.empty()
	eprintln("END empty")
	check_repeat()
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', root])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'values': 3
			'loops':  3
			'empty':  0
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

fn test_autofree_flag_enum_method_with_same_named_function() {
	root := os.join_path(os.vtmp_dir(), 'autofree_flag_enum_method_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import strings

fn set(n int) !bool {
	if n < 0 {
		return error('negative')
	}
	return true
}

fn main() {
	assert set(1)!
	mut sb := strings.new_builder(4)
	sb.write_string('abc')
	assert sb.str() == 'abc'
}
")!
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
		'-no-parallel', 'run', source])
	assert out.exit_code == 0, out.output
}
