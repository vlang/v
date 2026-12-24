import os

// With -autofree, a function that returns its `mut` array parameter returns a clone of
// it, so the caller owns the result, and frees it, also after appending it to an array.
const autofree_returned_mut_array_param_source = "module main

struct Row {
	id string
}

fn finish(mut rows []Row) ![]Row {
	if rows.len == 0 {
		return error('no rows')
	}
	return rows
}

fn finish_plain(mut rows []Row) []Row {
	return rows
}

fn append_result() ![]Row {
	mut out := []Row{}
	for i in 0 .. 3 {
		mut m := [Row{'b'.repeat(i + 2)}]
		out << finish(mut m)!
		// The argument is still intact after the call.
		if m[0].id.len != i + 2 || m[0].id[0] != `b` {
			panic('the argument changed')
		}
	}
	return out
}

fn local_result() ![]Row {
	mut out := []Row{}
	for i in 0 .. 3 {
		mut m := [Row{'c'.repeat(i + 2)}]
		x := finish(mut m)!
		out << x
	}
	return out
}

fn append_plain() []Row {
	mut out := []Row{}
	for i in 0 .. 3 {
		mut m := [Row{'d'.repeat(i + 2)}]
		out << finish_plain(mut m)
	}
	return out
}

fn total(rows []Row) int {
	mut n := 0
	for row in rows {
		n += row.id.len
	}
	return n
}

fn run_append() int {
	rows := append_result() or { return 0 }
	return total(rows)
}

fn run_local() int {
	rows := local_result() or { return 0 }
	return total(rows)
}

fn run_plain() int {
	rows := append_plain()
	return total(rows)
}

fn main() {
	mut n := 0
	eprintln('BEGIN append')
	n += run_append()
	eprintln('END append')
	eprintln('BEGIN local')
	n += run_local()
	eprintln('END local')
	eprintln('BEGIN plain')
	n += run_plain()
	eprintln('END plain')
	assert n == 27
	println('ok')
}
"

// A `mut values &[]T` parameter keeps the identity of the caller's array, so its return is
// not a clone, and the caller must not free the result.
const autofree_returned_explicit_ref_param_source = "module main

struct Row {
mut:
	id string
}

fn amp(mut rows &[]Row) []Row {
	return rows
}

fn amp_res(mut rows &[]Row) ![]Row {
	if rows.len == 0 {
		return error('none')
	}
	return rows
}

fn amp_gen[T](mut rows &[]T) []T {
	return rows
}

fn run_plain(i int) {
	mut m := [Row{'b'.repeat(i + 2)}]
	mut p := &m
	x := amp(mut p)
	assert x[0].id.len == i + 2 && m[0].id == x[0].id
}

fn run_result(i int) {
	mut m := [Row{'b'.repeat(i + 2)}]
	mut p := &m
	x := amp_res(mut p) or { return }
	assert x[0].id.len == i + 2 && m[0].id == x[0].id
}

fn run_append(i int) {
	mut m := [Row{'b'.repeat(i + 2)}]
	mut p := &m
	mut out := []Row{}
	out << amp_res(mut p) or { return }
	assert out[0].id.len == i + 2 && m[0].id == out[0].id
}

fn run_generic(i int) {
	mut m := [Row{'b'.repeat(i + 2)}]
	mut p := &m
	x := amp_gen(mut p)
	assert x[0].id.len == i + 2 && m[0].id == x[0].id
}

fn main() {
	eprintln('BEGIN plain')
	for i in 0 .. 3 {
		run_plain(i)
	}
	eprintln('END plain')
	eprintln('BEGIN result')
	for i in 0 .. 3 {
		run_result(i)
	}
	eprintln('END result')
	eprintln('BEGIN append')
	for i in 0 .. 3 {
		run_append(i)
	}
	eprintln('END append')
	eprintln('BEGIN generic')
	for i in 0 .. 3 {
		run_generic(i)
	}
	eprintln('END generic')
	println('ok')
}
"

// One path returns the parameter and another one a field that its struct keeps owning, so
// the caller must not free the result as if every path returned a clone.
const autofree_returned_param_or_field_source = "module main

struct Row {
mut:
	id   string
	tags []string
}

struct Holder {
mut:
	rows []Row
}

fn mk(n int) []Row {
	return [Row{'b'.repeat(n + 2), ['t'.repeat(n + 1)]}]
}

fn either_field(mut rows []Row, h Holder, f bool) []Row {
	if f {
		return rows
	}
	return h.rows
}

fn show(s string, r []Row) {
	println(s)
	for x in r {
		println(' \${x.id}/\${x.tags}')
	}
	println('')
}

fn c_field(i int) ! {
	mut m := mk(i)
	mut o := mk(i + 1)
	mut h := Holder{mk(9)}
	mut out := []Row{}
	x := either_field(mut m, h, true)
	y := either_field(mut m, h, false)
	show('x', x)
	show('y', y)
	show('m', m)
	show('o', o)
	show('h', h.rows)
	show('out', out)
}

fn main() {
	eprintln('BEGIN field')
	for i in 0 .. 3 {
		c_field(i) or { println(err) }
	}
	eprintln('END field')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

// count_allocations returns the number of traced allocations in `trace`.
fn count_allocations(trace string) int {
	return trace.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
}

// run_traced runs `source` with -autofree and traced allocations and frees.
fn run_traced(source string) os.Result {
	return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		source])
}

fn test_autofree_returned_mut_array_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_mut_array_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_mut_array_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := run_traced(source)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['append', 'local', 'plain'] {
			r := region(out.output, name)
			allocs := count_allocations(r)
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// Storage that the result shares with the argument or with a field has one owner. More
// frees than allocations mean that the result was freed as well.
fn test_autofree_returned_shared_array_is_freed_once() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_shared_array_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	programs := {
		'explicit_ref':   autofree_returned_explicit_ref_param_source
		'param_or_field': autofree_returned_param_or_field_source
	}
	regions := {
		'explicit_ref':   ['plain', 'result', 'append', 'generic']
		'param_or_field': ['field']
	}
	for program, text in programs {
		source := os.join_path(root, '${program}.v')
		os.write_file(source, text) or { panic(err) }
		if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
			asan := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
				'-autofree', '-gc', 'none', '-cc', 'clang', '-cflags', '-fsanitize=address -g',
				'run', source])
			assert asan.exit_code == 0, '${program}: ${asan.output}'
		}
		out := run_traced(source)
		assert out.exit_code == 0, '${program}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in regions[program] {
			r := region(out.output, name)
			allocs := count_allocations(r)
			assert allocs > 0, out.output
			assert r.count('free ptr:') <= allocs, '${program} ${name}: ${out.output}'
		}
	}
}
