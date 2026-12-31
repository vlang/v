// vtest ownership
import os

const returned_clone_root = os.join_path(os.vtmp_dir(), 'ownership_returned_clone_${os.getpid()}')
const returned_clone_modes = [['-ownership'], ['-ownership', '-no-parallel']]

fn testsuite_begin() {
	os.mkdir(returned_clone_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(returned_clone_root) or {}
}

fn build_clone_modes(root string, source string, binaries []string) []os.Result {
	os.mkdir_all(root) or { panic(err) }
	src := os.join_path(root, 'main.v')
	os.write_file(src, source) or { panic(err) }
	mut builds := []thread os.Result{}
	for i, flags in returned_clone_modes {
		builds << spawn os.exec([@VEXE, '-nocache', '-gc', 'none', ...flags, '-o', binaries[i],
			src])
	}
	// Finish both builds before running the memory probe or cleaning up the fixture.
	return builds.wait()
}

fn check_returned_clone(name string) {
	root := os.join_path(returned_clone_root, 'valid')
	binaries := [os.join_path(root, 'default.exe'), os.join_path(root, 'serial.exe')]
	if !binaries.all(os.is_file(it)) {
		for i, compiled in build_clone_modes(root, returned_clone_source, binaries) {
			assert compiled.exit_code == 0, '${returned_clone_modes[i]}: ${compiled.output}'
		}
	}
	for i, binary in binaries {
		run := os.exec([binary, name])
		assert run.exit_code == 0, '${name} ${returned_clone_modes[i]}: ${run.output}'
	}
}

const returned_clone_source = r"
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

fn check_storage() {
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

fn decimal_end(text string, start int) int {
	return start + text.len
}

fn capture(filename string) int {
	first := decimal_end(filename, 0)
	return decimal_end(filename, first)
}

fn check_argument() {
	source := 'ab'
	assert capture(source.clone()) == 4
}

fn main() {
	match arguments()[1] {
		'returns' { check_storage() }
		'clone_arg' { check_argument() }
		else { panic('unknown returned clone case') }
	}
}
"

fn test_ownership_releases_returned_clone_storage_in_both_modes() {
	check_returned_clone('returns')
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
	root := os.join_path(returned_clone_root, 'repeat_move')
	binaries := [os.join_path(root, 'default.exe'), os.join_path(root, 'serial.exe')]
	for i, compiled in build_clone_modes(root, source, binaries) {
		flags := returned_clone_modes[i]
		assert compiled.exit_code != 0, '${flags}: expected compilation to fail'
		assert compiled.output.contains('use of moved value: `s`'), '${flags}: ${compiled.output}'
	}
}

fn test_ownership_clone_argument_keeps_parameter_borrowed_in_both_modes() {
	check_returned_clone('clone_arg')
}
