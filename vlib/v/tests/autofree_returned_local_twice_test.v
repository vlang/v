import os

// A returned literal moves a local into one part, and clones it for each other part.
const autofree_returned_local_twice_source = "struct Step {
	text string
	desc string
	refs []string
}

fn twice(n int) []Step {
	keys := 'x'.repeat(n)
	list := ['a'.repeat(n), 'b'.repeat(n)]
	return [Step{
		text: keys
		desc: 'on \${keys}'
	}, Step{
		text: keys
		desc: '\${keys}: \${keys.len}'
		refs: list
	}, Step{
		refs: list
	}]
}

fn same(n int) []string {
	s := 's'.repeat(n)
	return [s, s, s]
}

fn first(s string) string {
	return s
}

// first() can give its argument back, so the two fields are not proven to be separate.
fn passed(n int) Step {
	s := 'p'.repeat(n)
	return Step{
		text: s
		desc: first(s)
	}
}

fn run() int {
	mut t := twice(2).len + same(3).len
	for s in twice(3) {
		t += s.text.len + s.desc.len
		for r in s.refs {
			t += r.len
		}
	}
	for s in same(2) {
		t += s.len
	}
	return t
}

fn main() {
	eprintln('BEGIN')
	mut t := 0
	for _ in 0 .. 3 {
		t += run()
	}
	eprintln('END')
	p := passed(3)
	assert p.text == 'ppp' && p.desc == 'ppp'
	assert t == 126, t.str()
	println('ok')
}
"

fn test_autofree_frees_a_returned_literal_with_a_local_in_two_parts() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_local_twice_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_local_twice_source) or { panic(err) }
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
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
