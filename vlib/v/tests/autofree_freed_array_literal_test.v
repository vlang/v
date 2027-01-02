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

// A slice of a string is already a new string.
fn use_ranges(text string, item Item) {
	sizes := [text[0..1], text[1..], (item.name[1..])].map(it.len)
	assert sizes.len == 3 && sizes[1] == 1
	assert [text[0..1], text].any(it == 'a')
	parts := [text[..1], item.other.text[1..]].filter(it.len == 1)
	assert parts.len == 2 && parts[1] == 'b'
	for part in [text[0..1], text[1..]] {
		assert part == 'a'
	}
	assert text == 'aa' && item.other.text == 'bb'
}

// Only `map` and a loop free the elements of a fixed literal.
fn use_fixed_map(text string, item Item) {
	sizes := [text, item.other.text]!.map(it.len)
	assert sizes[0] == 2 && sizes[1] == 2
	for value in [text, item.other.text]! {
		assert value.len == 2
	}
	assert text == 'aa' && item.other.text == 'bb'
}

fn use_fixed(text string, item Item) {
	assert [text, item.other.text]!.any(it == 'bb')
	assert [text, item.other.text]!.all(it.len == 2)
	assert [text, item.other.text]!.count(it.len == 2) == 2
	assert text == 'aa' && item.other.text == 'bb'
}

fn use_pointers(text &string, item &Item) {
	sizes := [*text, *text].map(it.len)
	assert sizes.len == 2 && sizes[1] == 2
	items := [*item].filter(it.name.len == 2)
	assert items.len == 1 && items[0].name == 'aa'
	for value in [*text, 'k'] {
		assert value.len > 0
	}
	assert *text == 'aa' && item.name == 'aa'
}

fn use_mut_values(mut list []string, mut items []Item) {
	for mut x in list {
		sizes := [x].map(it.len)
		assert sizes.len == 1 && sizes[0] == 2
		twice := [x, 'k'].repeat(2)
		assert twice.len == 4 && twice[2].len == 2
		for y in [x, 'k'] {
			assert y.len > 0
		}
	}
	for mut item in items {
		names := [item].map(it.name + '!')
		assert names.len == 1 && names[0] == 'aa!'
	}
	assert list[0] == 'aa' && list[1] == 'bb'
	assert items[0].name == 'aa' && items[0].other.text == 'bb'
}

// A loop over pointers keeps the pointers.
fn use_pointer_list(list []&Item) {
	for item in list {
		sizes := [item].map(it.name.len)
		assert sizes.len == 1 && sizes[0] == 2
	}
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
	eprintln('BEGIN ranges')
	use_ranges(first, item)
	eprintln('END ranges')
	eprintln('BEGIN fixed_map')
	use_fixed_map(first, item)
	eprintln('END fixed_map')
	eprintln('BEGIN fixed')
	use_fixed(first, item)
	eprintln('END fixed')
	eprintln('BEGIN pointers')
	use_pointers(&first, &item)
	eprintln('END pointers')
	mut list := [double('a'), double('b')]
	mut items := [Item{double('a'), Name{double('b')}}]
	eprintln('BEGIN mut_values')
	use_mut_values(mut list, mut items)
	eprintln('END mut_values')
	pointers := [&item]
	eprintln('BEGIN pointer_list')
	use_pointer_list(pointers)
	eprintln('END pointer_list')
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
		for name in ['params', 'fields', 'local', 'ranges', 'fixed_map', 'pointers', 'mut_values',
			'pointer_list'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
		// Nothing would free a copy of an element here.
		assert !region(out.output, 'fixed').contains('malloc_noscan'), out.output
	}
}

const ownership_freed_array_literal_source = "struct Item {
	name string
	tags []string
}

fn main() {
	n := 1
	first := Item{'a\${n}', ['x\${n}']}
	second := Item{'b\${n}', ['y\${n}']}
	list := [second, first].sorted(a.name < b.name)
	println(list.map(it.name))
	tags := ['x\${n}']
	println([tags].repeat(2))
	// Neither `sorted` on a fixed literal nor a shallow `repeat_to_depth` frees the elements.
	third := Item{'c\${n}', ['z\${n}']}
	println([third]!.sorted(a.name < b.name).len)
	println(unsafe { [third].repeat_to_depth(1, 0) }.len)
	println(third.name)
}
"

fn test_ownership_freed_array_literal() {
	root := os.join_path(os.vtmp_dir(), 'ownership_freed_array_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	flags := ['-no-retry-compilation', '-no-memory-limit', '-nocache', '-ownership', 'run', source]
	os.write_file(source, ownership_freed_array_literal_source) or { panic(err) }
	out := os.exec([@VEXE, ...flags])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == "['a1', 'b1']\n[['x1'], ['x1']]\n1\n1\nc1", out.output
	for name in ['first', 'tags'] {
		code := ownership_freed_array_literal_source.trim_string_right('}\n') +
			'\tprintln(${name})\n}\n'
		os.write_file(source, code) or { panic(err) }
		moved := os.exec([@VEXE, ...flags])
		assert moved.exit_code != 0, moved.output
		assert moved.output.contains('use of moved value: `${name}`'), moved.output
	}
}
