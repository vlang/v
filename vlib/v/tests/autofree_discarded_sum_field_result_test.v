import os

// With -autofree, the result of a call that is a statement is freed when the result owns
// its storage, also when the result struct has a sum type field, and when that field has
// its default value. A result that shares storage with the receiver is not freed.
const autofree_discarded_sum_field_result_source = "module main

struct Data {
	id string
}

type BData = Data | int

struct Bound {
	name string
	data BData
	args []Bound
}

struct Comp {
mut:
	n    int
	last Data
}

fn (mut c Comp) plain(i int) Bound {
	c.n++
	return Bound{
		name: 'x'.repeat(i + 2)
		data: Data{'y'.repeat(i + 3)}
	}
}

fn (mut c Comp) result(i int) !Bound {
	if i < 0 {
		return error('negative')
	}
	c.n++
	return Bound{
		name: 'x'.repeat(i + 2)
		data: Data{'y'.repeat(i + 3)}
	}
}

fn (mut c Comp) option(i int) ?Bound {
	if i < 0 {
		return none
	}
	c.n++
	return Bound{
		name: 'x'.repeat(i + 2)
		data: i
	}
}

// nested leaves out the sum type field of the argument, which then has its default.
fn (mut c Comp) nested(i int) !Bound {
	if i < 0 {
		return error('negative')
	}
	c.n++
	return Bound{
		name: 'x'.repeat(i + 2)
		data: i
		args: [Bound{
			name: 'z'.repeat(i + 2)
		}]
	}
}

// shared returns a value that shares the string of c.last, so it must not be freed.
fn (mut c Comp) shared(i int) Bound {
	c.n++
	return Bound{
		name: 'x'.repeat(i + 2)
		data: c.last
	}
}

fn run_plain(mut c Comp) {
	for i in 0 .. 3 {
		c.plain(i)
	}
}

fn run_result(mut c Comp) ! {
	for i in 0 .. 3 {
		c.result(i)!
	}
}

fn run_or(mut c Comp) {
	for i in 0 .. 3 {
		c.result(i) or {}
	}
}

fn run_option(mut c Comp) ? {
	for i in 0 .. 3 {
		c.option(i)?
	}
}

fn run_nested(mut c Comp) ! {
	for i in 0 .. 3 {
		c.nested(i)!
	}
}

fn run_shared(mut c Comp) {
	for i in 0 .. 3 {
		c.shared(i)
	}
}

fn main() {
	mut c := Comp{
		last: Data{'last'.repeat(2)}
	}
	eprintln('BEGIN plain')
	run_plain(mut c)
	eprintln('END plain')
	eprintln('BEGIN result')
	run_result(mut c) or {}
	eprintln('END result')
	eprintln('BEGIN or')
	run_or(mut c)
	eprintln('END or')
	eprintln('BEGIN option')
	run_option(mut c) or {}
	eprintln('END option')
	eprintln('BEGIN nested')
	run_nested(mut c) or {}
	eprintln('END nested')
	run_shared(mut c)
	assert c.n == 18
	assert c.last.id == 'lastlast'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_discarded_sum_field_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_discarded_sum_field_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_discarded_sum_field_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['plain', 'result', 'or', 'option', 'nested'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
