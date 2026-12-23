import os

// With -autofree, a call result that a field is read from is freed after the read when
// its `or` block gives a struct literal (`(f() or { Column{} }).kind`).
const autofree_literal_or_fallback_source = "module main

struct Kind {
	size    int
	charset string
}

struct Column {
	name string
	kind Kind
}

fn column(i int) !Column {
	if i % 2 == 1 {
		return error('no column \${i}')
	}
	return Column{
		name: 'c'.repeat(i + 1)
		kind: Kind{i, 'u'.repeat(i + 1)}
	}
}

fn kind_of(i int) Kind {
	return (column(i) or { Column{} }).kind
}

fn kind_or(i int, fallback string) Kind {
	return (column(i) or {
		Column{
			name: fallback
		}
	}).kind
}

fn main() {
	mut total := 0
	eprintln('BEGIN fallback')
	for i in [0, 2, 4] {
		k := kind_of(i)
		total += k.size + k.charset.len
	}
	eprintln('END fallback')
	// The error path returns the fallback, which is freed too.
	for i in [1, 3] {
		k := kind_of(i)
		total += k.size + k.charset.len
	}
	shared_name := 'n'.repeat(3)
	for i in 0 .. 4 {
		k := kind_or(i, shared_name)
		total += k.size
	}
	assert shared_name == 'nnn'
	assert total == 1 + 5 + 9 + 0 + 2
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_literal_or_fallback() {
	root := os.join_path(os.vtmp_dir(), 'autofree_literal_or_fallback_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_literal_or_fallback_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['fallback'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
