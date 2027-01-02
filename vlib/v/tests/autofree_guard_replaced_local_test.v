import os

// `if name := local {` keeps its own copy if the body gives the local a new value.
const autofree_guard_replaced_local_source = "struct Row {
	name string
	tags []string
}

fn row(n int) Row {
	return Row{
		name: 'name \${n}'
		tags: ['tag \${n}']
	}
}

// This reuses storage that was freed by mistake.
fn reuse() {
	other := ['x'.repeat(6), 'y'.repeat(5)]
	assert other.len == 2
}

fn replace_text(n int) {
	mut found := ?string('text \${n}')
	if text := found {
		found = 'other \${n}'
		reuse()
		assert text == 'text \${n}'
	}
}

fn replace_row(n int) {
	mut found := ?Row(row(n))
	if r := found {
		found = none
		reuse()
		assert r.name == 'name \${n}'
		assert r.tags[0] == 'tag \${n}'
	}
}

fn replace_in_loop() {
	mut found := ?Row(row(0))
	for n in 0 .. 4 {
		if r := found {
			if n % 2 == 1 {
				found = row(n)
				reuse()
			}
			assert r.tags[0].starts_with('tag ')
		}
	}
}

fn main() {
	for n in 0 .. 3 {
		replace_text(n)
		eprintln('BEGIN row')
		replace_row(n)
		eprintln('END row')
		replace_in_loop()
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_guard_replaced_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_guard_replaced_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_guard_replaced_local_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['row'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
