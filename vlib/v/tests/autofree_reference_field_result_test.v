import os

// A caller frees the copy that `fn (p &Person) name() string { return p.text }` returns.
const autofree_reference_field_result_source = "struct Inner {
	text string
}

struct Item {
	text  string
	inner Inner
}

fn (item &Item) name() string {
	return item.text
}

fn (item &Item) nested() string {
	return item.inner.text
}

fn (item &Item) forwarded() string {
	return item.name()
}

fn (item Item) value_name() string {
	return item.text
}

fn short_name(item &Item, n int) string {
	if n == 1 {
		return 'x'
	}
	return item.text
}

// The caller still borrows the string of an `unsafe` return.
fn (item &Item) view() string {
	return unsafe { item.text }
}

fn locals(item &Item, n int) {
	a := item.name()
	b := item.nested()
	c := item.forwarded()
	d := short_name(item, n)
	assert [a.len, b.len, c.len, d.len] == [5, 4, 5, if n == 1 { 1 } else { 5 }]
}

fn temporaries(item &Item) {
	assert item.name().len == 5
	assert item.value_name().len == 5
	assert item.name() == 'aaaaa'
	assert item.nested().to_upper() == 'BBBB'
	println(item.name())
	item.name()
}

fn views(item &Item) {
	a := item.view()
	assert a == item.text
}

fn main() {
	item := Item{'a'.repeat(5), Inner{'b'.repeat(4)}}
	for n in 0 .. 3 {
		eprintln('BEGIN locals')
		locals(&item, n)
		eprintln('END locals')
		eprintln('BEGIN temporaries')
		temporaries(&item)
		eprintln('END temporaries')
		views(&item)
	}
	assert item.text == 'aaaaa' && item.inner.text == 'bbbb'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_reference_field_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_reference_field_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_reference_field_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['temporaries'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
