import os

fn test_dbg_shows_variable_and_receiver_type_names() {
	dir := os.join_path(os.vtmp_dir(), 'v_debugger_type_names_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	exe := os.join_path(dir, 'main.exe')
	input := os.join_path(dir, 'input.txt')
	os.write_file(source, [
		'pub fn bad_function(array []u8) u8 {',
		r'	$dbg',
		'	return array[0]',
		'}',
		'',
		'__global cb = fn () {',
		r'	$dbg',
		'}',
		'',
		'struct Point {',
		'	x int',
		'}',
		'',
		'fn (p Point) show(label string) {',
		r'	$dbg;',
		"	println('\${label} \${p.x}')",
		'}',
		'',
		'fn main() {',
		'\t_ = bad_function([u8(1)])',
		'\tcb()',
		'	a := 1',
		r'	$dbg;',
		"	Point{3}.show('x')",
		'}',
	].join_lines())!
	// Visit the reserved argument, then continue past the global callback's breakpoint.
	os.write_file(input, 'p array\nc\nc\np a\nc\np label\nc\n')!
	job := os.getenv('GITHUB_JOB')
	msan_job := job == 'sanitize-memory-clang'
	mut probe_flags := if msan_job { ['-gc', 'none'] } else { []string{} }
	$if linux {
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if msan_job {
			probe_flags << ['-d', 'glibc']
		} else if asan_glibc {
			// Keep the inferred define order to share the module cache.
			probe_flags << '-glibc'
		}
	}
	compiled := os.exec([@VEXE, ...probe_flags, '-enable-globals', '-o', exe, source])
	assert compiled.exit_code == 0, compiled.output
	mut run := os.new_process(exe)
	defer { run.close() }
	run.set_redirect_stdio()
	run.set_stdin_path(input)
	run.wait()
	output := run.stdout_slurp() + run.stderr_slurp()
	assert run.code == 0, output
	assert output.contains('array = '), output
	assert output.contains('a = 1 (int)'), output
	assert output.contains('[main] (Point) show'), output
	assert output.contains('label = x (string)'), output
	assert output.contains('x 3'), output
}
