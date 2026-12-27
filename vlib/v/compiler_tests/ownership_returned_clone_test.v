// vtest ownership
import os

fn check_ownership_fixture(name string, source string, expected_error string) {
	root := os.join_path(os.vtmp_dir(), 'ownership_returned_clone_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, source) or { panic(err) }
	modes := [['-ownership'], ['-ownership', '-no-parallel']]
	binaries := [os.join_path(root, 'default.exe'), os.join_path(root, 'serial.exe')]
	mut builds := []thread os.Result{}
	for i, flags in modes {
		builds << spawn os.exec([@VEXE, '-nocache', '-gc', 'none', ...flags, '-o', binaries[i],
			src])
	}
	// Finish both builds before running the memory probe or cleaning up the fixture.
	for i, compiled in builds.wait() {
		flags := modes[i]
		if expected_error != '' {
			assert compiled.exit_code != 0, '${flags}: expected compilation to fail'
			assert compiled.output.contains(expected_error), '${flags}: ${compiled.output}'
			continue
		}
		assert compiled.exit_code == 0, '${flags}: ${compiled.output}'
		run := os.exec([binaries[i]])
		assert run.exit_code == 0, '${flags}: ${run.output}'
	}
}

fn test_ownership_releases_returned_clone_storage_in_both_modes() {
	source := r"
import runtime

fn used_before(n int) bool {
	text := copied_text('abc'.repeat(n))
	return text.len > 0
}

fn copied_text(text string) string {
	return text.clone()
}

fn used_after(n int) bool {
	text := copied_text('abc'.repeat(n))
	return text.len > 0
}

fn repeated_before(n int) bool {
	text := 'abc'.repeat(n)
	return text.len > 0
}

fn repeated_after(n int) bool {
	text := 'abc'.repeat(n)
	return text.len > 0
}

fn main() {
	used_before(10)
	used_after(10)
	repeated_before(10)
	repeated_after(10)
	start := runtime.used_memory() or { 0 }
	for _ in 0 .. 500 {
		used_before(30000)
		used_after(30000)
		repeated_before(30000)
		repeated_after(30000)
	}
	end := runtime.used_memory() or { 0 }
	growth := if end > start { end - start } else { u64(0) }
	assert growth < 20 * 1024 * 1024, 'ownership leaked returned clone storage: ${growth} bytes'
}
"
	check_ownership_fixture('returns', source, '')
}

fn test_ownership_repeat_result_is_owned_in_both_modes() {
	source := r"
fn main() {
	n := 2
	s := 'abc'.repeat(n)
	t := s
	println('${s} ${t}')
}
"
	check_ownership_fixture('repeat_move', source, 'use of moved value: `s`')
}

fn test_ownership_clone_argument_keeps_parameter_borrowed_in_both_modes() {
	source := r"
fn decimal_end(text string, start int) int {
	return start + text.len
}

fn capture(filename string) int {
	first := decimal_end(filename, 0)
	return decimal_end(filename, first)
}

fn main() {
	source := 'ab'
	assert capture(source.clone()) == 4
}
"
	check_ownership_fixture('clone_arg', source, '')
}
