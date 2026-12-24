import os

// The generated `if` of `.count(it ...)` must not consume the cleanup slot of
// the next source `if` block (#35997).
const autofree_count_call_scope_drops_source = "fn main() {
	items := [1, 2, 3]
	big := items.count(it > 1)
	if big > 1 {
		tmp := ['a', 'b\${big}']
		println(tmp)
	}
}
"

fn test_ownership_count_call_takes_no_drop_record() {
	root := os.join_path(os.vtmp_dir(), 'autofree_count_call_scope_drops_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_count_call_scope_drops_source)!
	for flag in ['-autofree', '-ownership'] {
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-gc', 'none', '-d',
			'trace_free', '-d', 'trace_malloc', flag, 'run', source]
		$if windows {
			args << '-cc'
			args << 'gcc'
		}
		out := os.exec(args)
		assert out.exit_code == 0, '${flag}: ${out.output}'
		assert out.output.contains("['a', 'b2']"), '${flag}: ${out.output}'
		assert out.output.contains('free ptr:'), out.output
	}
}
