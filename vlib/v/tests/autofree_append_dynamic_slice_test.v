import os

// With -autofree, `out << f()` frees the array that f returns as a slice of a local array with its
// own buffer, because the return copies the slice.
const autofree_append_dynamic_slice_source = "fn full(v u8) []u8 {
	b := [v, v]
	return b[..]
}

fn part(v u8) []u8 {
	b := [v, v, v]
	return b[1..]
}

fn grown(v u8) []u8 {
	mut b := []u8{cap: 9}
	for i in 0 .. 5 {
		b << v + u8(i)
	}
	return b[1..b.len - 1]
}

fn mixed(v u8) []u8 {
	b := [v, v, v]
	if v > 100 {
		return b
	}
	return b[..2]
}

fn result(v u8) ![]u8 {
	if v > 100 {
		return error('big')
	}
	b := [v, v, v]
	return b[..2]
}

// These return a part of the array of the caller.
fn param(b []u8) []u8 {
	return b[..1]
}

fn alias(b []u8) []u8 {
	c := b
	return c[..1]
}

@[manualfree]
fn manual(b []u8) []u8 {
	c := unsafe { b }
	return unsafe { c[..1] }
}

fn main() {
	keep := [u8(1), 2, 3]
	k := u8(arguments().len + 5)
	mut out := []u8{cap: 200}
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		out << full(k)
		out << part(k)
		out << grown(k)
		out << mixed(k)
		out << result(k)!
	}
	eprintln('END')
	for _ in 0 .. 3 {
		out << param(keep)
		out << alias(keep)
		out << manual(keep)
	}
	fill := ['xxx'.repeat(k), 'yyy'.repeat(k)]
	assert fill.len == 2
	assert keep == [u8(1), 2, 3]
	assert out[..11] == [k, k, k, k, k + 1, k + 2, k + 3, k, k, k, k]
	assert out[33..] == [u8(1), 1, 1, 1, 1, 1, 1, 1, 1]
	println('ok')
}
"

fn test_autofree_frees_an_appended_slice_of_a_dynamic_local_array() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_dynamic_slice_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_dynamic_slice_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0
		assert allocations == frees, '${jobs}: ${frees} of ${allocations} freed'
	}
}
