import os

// With -autofree, an array argument was not freed after the call when the
// callee compared two array parameters with `==` or `!=`, because only string
// operands of a comparison counted as read. A builtin comparison of arrays of
// strings or scalars only reads them, and its result is a bool.
const autofree_array_comparison_reads_source = "struct Range {
	min  []u8
	max  []u8
	same bool
}

fn new_range(min []u8, max []u8) Range {
	return Range{
		min:  min
		max:  max
		same: min == max
	}
}

fn differ_ints(a []int, b []int) bool {
	return a != b
}

fn same_strings(a []string, b []string) bool {
	return a == b
}

fn main() {
	mut n := 0
	eprintln('BEGIN bytes')
	for _ in 0 .. 3 {
		r := new_range('O'.bytes(), 'P'.bytes())
		n += r.min.len + r.max.len
	}
	eprintln('END bytes')
	eprintln('BEGIN ints')
	for i in 0 .. 3 {
		if differ_ints([i, 1], [i, 2]) {
			n++
		}
	}
	eprintln('END ints')
	eprintln('BEGIN strings')
	for i in 0 .. 3 {
		if same_strings(['a'.repeat(i + 1)], ['b']) {
			n++
		}
	}
	eprintln('END strings')
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_array_comparison_reads() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_comparison_reads_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_comparison_reads_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['bytes', 'ints', 'strings'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
