import os

// A call such as `[a, b].map(it.len)` frees its array literal, so the literal needs its own elements.
const autofree_freed_array_literal_source = "struct Name {
	text string
}

struct Item {
	name  string
	other Name
}

fn double(text string) string {
	return text.repeat(2)
}

fn lengths(first string, second string) []int {
	return [first, second].map(it.len)
}

fn long(first string, second string) []string {
	return [first, second].filter(it.len > 1)
}

fn copies(first string, second string) []string {
	return [first, second].clone()
}

fn reversed(first string, second string) []string {
	return [first, second].reverse()
}

fn repeated(first string, second string) []string {
	return [first, second].repeat(2)
}

fn has_long(item Item) bool {
	return [item.name, item.other.text].any(it.len > 1)
}

fn (item Item) texts() []string {
	return [item.name, item.other.text].map(it + '!')
}

fn use_params(first string, second string) {
	sizes := lengths(first, second)
	assert sizes.len == 2 && sizes[1] == 2
	a := long(first, second)
	assert a.len == 2 && a[0] == first
	b := copies(first, second)
	assert b.len == 2 && b[1] == second
	c := reversed(first, second)
	assert c.len == 2 && c[0] == second
	d := repeated(first, second)
	assert d.len == 4 && d[3] == second
	assert first == 'aa' && second == 'bb'
}

fn use_fields(item Item) {
	assert has_long(item)
	texts := item.texts()
	assert texts.len == 2 && texts[1] == 'bb!'
	assert item.name == 'aa' && item.other.text == 'bb'
}

fn use_local_fields() {
	item := Item{double('a'), Name{double('b')}}
	assert [item.name, item.other.text].all(it.len == 2)
	assert [item.name].count(it.len == 2) == 1
	copied := [item.name, item.other.text].clone()
	assert copied.len == 2 && copied[0] == item.name
	assert item.name == 'aa' && item.other.text == 'bb'
}

// New strings of the same size reuse the memory of a string that was freed too early.
fn use_sorted(first string, second string) {
	list := [first, second].sorted(a > b)
	mut others := []string{}
	for _ in 0 .. 8 {
		others << double('z')
	}
	assert list.len == 2 && list[0] == 'bb' && list[1] == 'aa'
	assert first == 'aa' && second == 'bb'
}

fn main() {
	first := double('a')
	second := double('b')
	item := Item{double('a'), Name{double('b')}}
	eprintln('BEGIN params')
	use_params(first, second)
	eprintln('END params')
	eprintln('BEGIN fields')
	use_fields(item)
	eprintln('END fields')
	eprintln('BEGIN local')
	use_local_fields()
	eprintln('END local')
	use_sorted(first, second)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_freed_array_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_freed_array_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_freed_array_literal_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['params', 'fields', 'local'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
