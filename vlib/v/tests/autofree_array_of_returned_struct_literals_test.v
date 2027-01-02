import os

// A function that only returns a struct literal with parts of its parameters returns a new value.
// So an array of such results owns its elements, and the caller frees the array.
const autofree_returned_literals_source = "struct Item {
	node []u8
	tags []string
	id   i64 = -1
}

struct Table {
	rows [][]string
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn (item Item) part(at int) Item {
	return Item{
		node: item.node[at..at + 1]
		tags: item.tags[at..]
		id:   if item.id < 0 { -1 } else { item.id + at }
	}
}

fn (t Table) row(at int) Item {
	return Item{
		tags: t.rows[at]
	}
}

// parts returns a new array of new items, or an array literal with a copy of item.
fn parts(item Item) []Item {
	if item.node.len < 2 {
		return [item]
	}
	mut out := []Item{cap: item.node.len}
	for at in 0 .. item.node.len {
		out << item.part(at)
	}
	return out
}

fn rows(table Table) []Item {
	mut out := []Item{}
	for at in 0 .. table.rows.len {
		out << table.row(at)
	}
	return out
}

fn run() int {
	item := Item{
		node: [u8(1), 2]
		tags: [text(`a`, 3), text(`b`, 2)]
	}
	small := Item{
		node: [u8(3)]
		tags: [text(`c`, 1)]
	}
	table := Table{[[text(`r`, 2)], [text(`s`, 3)]]}
	a := parts(item)
	b := parts(small)
	c := rows(table)
	return a.len + a[1].tags[0].len + b[0].tags[0].len + c[1].tags[0].len
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 24
	item := Item{
		node: [u8(1), 2]
		tags: [text(`a`, 3), text(`b`, 2)]
	}
	table := Table{[[text(`r`, 2)], [text(`s`, 3)]]}
	{
		a := parts(item)
		c := rows(table)
		assert a[0].tags == ['aaa', 'bb'] && a[1].tags == ['bb'] && c[1].tags == ['sss']
	}
	// These strings take the memory of a string that was freed too early.
	more := [text(`z`, 3), text(`y`, 2), text(`x`, 3), text(`w`, 2)]
	assert more == ['zzz', 'yy', 'xxx', 'ww']
	assert item.tags == ['aaa', 'bb'] && item.node == [u8(1), 2] && table.rows == [['rr'], ['sss']]
	println('ok')
}
"

fn test_autofree_frees_a_returned_array_of_returned_struct_literals() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_literals_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_literals_source) or { panic(err) }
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
