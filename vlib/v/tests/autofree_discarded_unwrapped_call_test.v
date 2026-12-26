import os

// With -autofree, `_ = f()!`, `_ = f()?` and `_ = f() or { ... }` free the value that they discard.
const autofree_discarded_unwrapped_call_source = "import os

struct Item {
	name string
}

fn text(n int) !string {
	if n < 0 {
		return error('negative')
	}
	return 't'.repeat(n)
}

fn maybe(n int) ?Item {
	if n < 0 {
		return none
	}
	return Item{'m'.repeat(n)}
}

fn list(n int) ![]string {
	if n < 0 {
		return error('negative')
	}
	return ['l'.repeat(n)]
}

fn propagated(n int) ! {
	_ = text(n)!
	_ = list(n)!
	_ := text(n)!
}

fn option(n int) ? {
	_ = maybe(n)?
}

fn handled(n int) int {
	_ = text(n) or { return 0 }
	_ = maybe(n) or { return 0 }
	_ = text(n) or { '' }
	_ = text(-n) or { 'other' }
	_ = (list(n) or { panic(err) })
	return 1
}

fn main() {
	n := os.args.len + 20
	eprintln('BEGIN propagated')
	for _ in 0 .. 3 {
		propagated(n)!
	}
	eprintln('END propagated')
	eprintln('BEGIN option')
	for _ in 0 .. 3 {
		option(n)?
	}
	eprintln('END option')
	mut total := 0
	eprintln('BEGIN handled')
	for _ in 0 .. 3 {
		total += handled(n)
	}
	eprintln('END handled')
	assert total == 3
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_discarded_unwrapped_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_discarded_unwrapped_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_discarded_unwrapped_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['propagated', 'option', 'handled'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
