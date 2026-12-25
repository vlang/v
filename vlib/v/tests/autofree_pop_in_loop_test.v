import os

// With -autofree, an array literal that a loop empties with `pop()` still owns its buffer and
// the elements that are left, so the end of the function frees them.
const autofree_pop_in_loop_source = "import os

fn popped_in_loop(first string, n int) int {
	mut pending := [first, first + '!']
	mut total := 0
	for pending.len > 0 {
		current := pending.pop()
		total += current.len
	}
	for i in 0 .. n {
		total += i
	}
	return total
}

fn popped_left(first string, n int) int {
	mut pending := [first]
	mut total := 0
	for pending.len > 0 {
		current := pending.pop_left()
		total += current.len
		if total < n {
			pending << current + '?'
		}
	}
	return if n > 2 { total } else { 0 }
}

fn ignored(first string, n int) int {
	mut pending := [first, first + '!', first + '?']
	for pending.len > 1 {
		pending.pop()
	}
	assert pending[0] == first
	return if n > 2 { pending.len } else { 0 }
}

fn some_popped(first string, n int) []string {
	mut pending := [first, first + '!', first + '?', first + '.']
	mut out := []string{}
	for i in 0 .. n {
		if i % 2 == 0 {
			out << pending.pop()
		}
	}
	assert pending.len == 2 && pending[1].len == first.len + 1
	for i in 0 .. n {
		assert i < n
	}
	return out
}

fn main() {
	n := os.args.len + 2
	name := 'n'.repeat(n + 20)
	mut total := 0
	eprintln('BEGIN pop')
	for _ in 0 .. 3 {
		total += popped_in_loop(name, n) + popped_left(name, n * 20) + ignored(name, n)
		out := some_popped(name, n)
		assert out.len == 2 && out[0][name.len] == `.` && out[1][name.len] == `?`
		total += out.len
	}
	eprintln('END pop')
	assert total > 0
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_pop_in_loop() {
	root := os.join_path(os.vtmp_dir(), 'autofree_pop_in_loop_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_pop_in_loop_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['pop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
