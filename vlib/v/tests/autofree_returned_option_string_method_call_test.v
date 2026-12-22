import os

// With -autofree, a `?string` method that returns another `?string` method call of a
// parameter (or of an element of one, as in a recursive call) returns a new string when
// the callee does. A method that returns a borrowed field through another one still
// keeps it alive.
const autofree_returned_option_string_method_call_source = "module main

struct E {
	op   string
	args []E
}

fn (e E) key_in(depth int) ?string {
	if e.op == 'fold' && e.args.len == 1 {
		return e.args[0].key_in(depth)
	}
	if e.op == '' {
		return none
	}
	mut args := []string{cap: e.args.len}
	for arg in e.args {
		args << arg.key_in(depth + 1)?
	}
	joined := args.join(', ')
	return '\${e.op}(\${joined})'
}

fn (e E) key() ?string {
	return e.key_in(0)
}

fn (e E) name_in() ?string {
	if e.op == '' {
		return none
	}
	return e.op
}

fn (e E) name() ?string {
	return e.name_in()
}

fn main() {
	e := E{'fold', [E{'f', [E{'a', []}, E{'b', []}]}]}
	mut total := 0
	eprintln('BEGIN recursive')
	for _ in 0 .. 3 {
		k := e.key_in(0) or { '' }
		total += k.len
	}
	eprintln('END recursive')
	eprintln('BEGIN method')
	for _ in 0 .. 3 {
		k := e.key() or { '' }
		total += k.len
	}
	eprintln('END method')
	op := 'gh'.repeat(2)
	b := E{op, []}
	eprintln('BEGIN borrowed')
	for _ in 0 .. 3 {
		n := b.name() or { '' }
		total += n.len
	}
	eprintln('END borrowed')
	assert b.op == 'ghgh'
	assert total == 78
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_option_string_method_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_option_string_method_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_option_string_method_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['recursive', 'method', 'borrowed'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
