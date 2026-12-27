import os

// `names.map(it.clone())` and `b.bytestr()` make new values. A function that returns one gives
// it to the caller, which must free it also if it only uses the result in an expression.
const autofree_returned_builtin_copy_source = "struct Item {
	name string
}

struct Box {
	items []Item
}

fn (b Box) names() []string {
	return b.items.map(it.name)
}

fn (b Box) copies() []Item {
	return b.items.map(it)
}

fn keys(names []string) []string {
	return names.map(it.clone())
}

fn up(names []string) []string {
	return names.map(it.to_upper())
}

fn same(names []string) []string {
	return names.map(it)
}

fn lens(names []string) []int {
	return names.map(it.len)
}

fn code(n u8) string {
	b := [u8(`4`), u8(`0`) + n]
	return b.bytestr()
}

fn param(b []u8) string {
	return b.bytestr()
}

fn keys_total(names []string) int {
	mut n := 0
	for k in keys(names) {
		n += k.len
	}
	for k in same(names) {
		n += k.len
	}
	n += up(names).len
	n += up(names)[1].len
	n += same(names).join('-').len
	return n
}

fn views_total(names []string) int {
	b := Box{[Item{names[0]}, Item{names[1]}]}
	mut n := b.names().len
	for k in b.names() {
		n += k.len
	}
	n += b.copies().len
	n += b.copies()[1].name.len
	return n + b.items[0].name.len
}

fn text_total(names []string) int {
	mut n := 0
	if code(1).starts_with('41') {
		n++
	}
	if code(2) == '42' {
		n++
	}
	n += code(3).len
	n += param(names[1].bytes()).len
	x := code(4)
	return n + x.len
}

fn lens_total(names []string) int {
	mut n := lens(names).len
	for k in lens(names) {
		n += k
	}
	return n
}

fn main() {
	names := ['a'.repeat(3), 'b'.repeat(4)]
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += keys_total(names)
		total += views_total(names)
		total += text_total(names)
		total += lens_total(names)
	}
	eprintln('END')
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4
	assert names == ['aaa', 'bbbb']
	assert total == 195
	println('ok')
}
"

fn test_autofree_frees_a_returned_map_or_bytestr_that_is_used_directly() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_builtin_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_builtin_copy_source) or { panic(err) }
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
