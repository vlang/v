import os

// With -autofree, `unsafe { rows.free() }` frees the elements also when the array was sliced
// before, as the end of a scope does. A slice does not own its elements.
const autofree_free_after_slice_source = "import os

struct Row {
	name string
	tags []string
}

fn make_rows(n int) []Row {
	mut rows := []Row{}
	for i in 0 .. n {
		rows << Row{'n'.repeat(i + 5), ['t'.repeat(i + 5)]}
	}
	return rows
}

@[manualfree]
fn free_after_slice(n int) int {
	mut rows := make_rows(n)
	mut total := 0
	for i in 0 .. rows[1..].len {
		total += rows[i].name.len
	}
	unsafe { rows.free() }
	return total
}

@[manualfree]
fn free_slice(n int) int {
	mut rows := make_rows(n)
	mut tail := rows[1..]
	total := tail[0].name.len
	// The slice does not own the rows.
	unsafe { tail.free() }
	assert rows[1].name.len == total && rows[n - 1].tags[0].len == n + 4
	unsafe { rows.free() }
	return total
}

fn copy_of_slice(n int) []Row {
	mut rows := make_rows(n)
	mut out := rows[1..].clone()
	out << rows[..1]
	unsafe { rows.free() }
	return out
}

fn free_and_reuse(n int) int {
	mut rows := make_rows(n)
	mut total := rows[..2].len
	unsafe { rows.free() }
	rows = make_rows(n)
	total += rows.len
	return total
}

fn main() {
	n := os.args.len + 3
	mut total := 0
	eprintln('BEGIN free')
	for _ in 0 .. 3 {
		total += free_after_slice(n) + free_slice(n) + free_and_reuse(n)
		out := copy_of_slice(n)
		assert out.len == n && out[0].name.len == 6 && out[n - 1].tags[0].len == 5
		total += out.len
	}
	eprintln('END free')
	assert total > 0
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_free_after_slice() {
	root := os.join_path(os.vtmp_dir(), 'autofree_free_after_slice_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_free_after_slice_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['free'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
