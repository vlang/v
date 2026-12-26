import os

// With -autofree, `if x := f()` and `if _ := f()` free the result of the call, also when it is a
// string. A local of a branch, or its field, can be the value of the `if` or `match`.
const autofree_guard_call_result_source = "import os

struct Item {
	name string
}

struct Store {
mut:
	last  string
	names []string
}

fn text(n int) ?string {
	if n < 0 {
		return none
	}
	return 't'.repeat(n)
}

fn text_err(n int) !string {
	if n < 0 {
		return error('negative')
	}
	return 't'.repeat(n)
}

fn item(n int) ?Item {
	if n < 0 {
		return none
	}
	return Item{'t'.repeat(n)}
}

fn new_item(n int) Item {
	return Item{'t'.repeat(n)}
}

fn discarded(n int) int {
	mut total := 0
	if _ := text(n) {
		total++
	}
	if _ := text_err(n) {
		total++
	} else {
		total--
	}
	if _ := item(n) {
		return total + 1
	}
	return 0
}

fn named(n int) int {
	mut total := 0
	if x := text(n) {
		total += x.len
	}
	if x := text_err(n) {
		y := x + '!'
		total += y.len
	}
	if x := text(-1) {
		total += x.len
	} else if y := text(n) {
		return total + y.len
	}
	return 0
}

fn returned(n int) string {
	if x := text(n) {
		return x
	}
	return ''
}

fn guard_value(n int) string {
	return if x := text(n) { x } else { 'none' }
}

fn guard_field(n int) string {
	return if x := item(n) { x.name } else { 'none' }
}

fn branch_field(n int) string {
	value := if n > 0 {
		y := new_item(n)
		y.name
	} else {
		'none'
	}
	return value + '!'
}

fn match_field(n int) string {
	return match n {
		0 {
			'zero'
		}
		else {
			y := new_item(n)
			y.name
		}
	}
}

fn (mut s Store) keep(n int) {
	if x := text(n) {
		s.last = x
		s.names << x
	}
}

fn main() {
	n := os.args.len + 5
	want := 't'.repeat(n)
	mut total := 0
	eprintln('BEGIN discarded')
	for _ in 0 .. 3 {
		total += discarded(n)
	}
	eprintln('END discarded')
	assert total == 9
	eprintln('BEGIN named')
	for _ in 0 .. 3 {
		total += named(n)
	}
	eprintln('END named')
	assert total == 9 + 3 * (3 * n + 1)
	mut store := Store{}
	for _ in 0 .. 3 {
		assert returned(n) == want
		assert guard_value(n) == want
		assert guard_field(n) == want
		assert branch_field(n) == want + '!'
		assert match_field(n) == want
		store.keep(n)
	}
	assert store.last == want && store.names == [want, want, want]
	// The guard does not own a value that it reads from a container.
	names := {
		'a': 'm'.repeat(n)
	}
	if _ := names['a'] {
		total++
	}
	if x := names['a'] {
		assert x == 'm'.repeat(n)
	}
	assert names['a'] == 'm'.repeat(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_guard_call_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_guard_call_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_guard_call_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['discarded', 'named'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
