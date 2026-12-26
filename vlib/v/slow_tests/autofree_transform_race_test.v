// vtest build: !windows
import os
import strings

// The parallel transform makes type queries for -autofree, which open and close scopes in the
// ownership state of the checker. All workers shared that state, so the compiler could crash.
// `-race` proves this without the need for a crash.
fn test_autofree_transform_workers_do_not_share_the_ownership_state() {
	root := os.join_path(os.vtmp_dir(), 'autofree_transform_race_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	probe := os.join_path(root, 'probe.v')
	os.write_file(probe, "fn main() {\n\tprintln('ok')\n}\n") or { panic(err) }
	probe_out := os.exec([@VEXE, '-race', '-gc', 'none', 'run', probe])
	if probe_out.exit_code != 0 || !probe_out.output.contains('ok') {
		eprintln('skipping: ThreadSanitizer is not usable here')
		return
	}
	// The compiler finds vlib from its own path, so it must be in the V root.
	compiler := os.join_path(@VEXEROOT, 'v_autofree_transform_race_${os.getpid()}')
	defer {
		os.rm(compiler) or {}
		// Clang on macOS puts the debug information here.
		os.rmdir_all('${compiler}.dSYM') or {}
	}
	build := os.exec([@VEXE, '-race', '-gc', 'none', '-d', 'ownership', '-o', compiler,
		os.join_path(@VEXEROOT, 'cmd', 'v')])
	assert build.exit_code == 0, build.output
	mut source := strings.new_builder(32768)
	source.writeln('struct Parent {\n\tkids []string\n}\n')
	for i in 0 .. 400 {
		source.writeln("fn names${i}(ps []Parent) string {\n\treturn ps.map(it.kids.map(it.to_upper()).join('${i}')).join(',')\n}\n")
	}
	source.writeln('fn main() {')
	for i in 0 .. 400 {
		source.writeln('\tprintln(names${i}([]Parent{}))')
	}
	source.writeln('}')
	program := os.join_path(root, 'main.v')
	os.write_file(program, source.str()) or { panic(err) }
	os.setenv('VJOBS', '4', true)
	os.setenv('TSAN_OPTIONS', 'exitcode=7 atexit_sleep_ms=0', true)
	out := os.exec([compiler, '-nocache', '-autofree', '-gc', 'none', '-o',
		os.join_path(root, 'main.c'), program])
	assert !out.output.contains('ThreadSanitizer'), out.output
	assert out.exit_code == 0, out.output
}
