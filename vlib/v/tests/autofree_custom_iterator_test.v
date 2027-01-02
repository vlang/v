import os

// With -autofree, the values that next() of a custom iterator returns to a `for` loop, and an iterator
// that is a temporary value, must be freed. A view of the iterator must not be freed.
const autofree_custom_iterator_source = "import os

struct Row {
	names []string
}

struct Rows {
mut:
	idx  int
	rows []Row
}

fn (mut r Rows) next() ?Row {
	if r.idx >= r.rows.len {
		return none
	}
	r.idx++
	return Row{r.rows[r.idx - 1].names.clone()}
}

struct Cursor {
	rows []Row
mut:
	idx int
}

// The return copies the row.
fn (mut c Cursor) next() ?Row {
	if c.idx >= c.rows.len {
		return none
	}
	c.idx++
	return c.rows[c.idx - 1]
}

struct Keys {
	n int
}

struct Ref {
	keys &Keys
}

struct Keyed {
	keys &Keys
	ref  Ref
	text string
}

fn (k Keyed) clone() Keyed {
	return Keyed{k.keys, k.ref, k.text.clone()}
}

struct KeyedRows {
	rows []Keyed
mut:
	idx int
}

// The clone shares the pointers.
fn (mut k KeyedRows) next() ?Keyed {
	if k.idx >= k.rows.len {
		return none
	}
	defer {
		k.idx++
	}
	return k.rows[k.idx].clone()
}

struct View {
	text string
}

struct Views {
	texts []string
mut:
	idx int
}

// Each call returns a view of a string that the iterator keeps.
fn (mut v Views) next() ?View {
	if v.idx >= v.texts.len {
		return none
	}
	v.idx++
	return unsafe { View{v.texts[v.idx - 1]} }
}

fn make(n int) Rows {
	return Rows{0, [Row{['a\${n}', 'b']}, Row{['c\${n}']}, Row{['d']}]}
}

fn try_make(n int) !Rows {
	if n > 50 {
		return error('big')
	}
	return make(n)
}

fn views(n int) Views {
	return Views{['v\${n}', 'w\${n}'], 0}
}

fn all(n int) int {
	mut total := 0
	for row in make(n) {
		total += row.names[0].len
	}
	for i, row in make(n) {
		total += row.names[0].len + i
	}
	return total
}

fn early(n int) !int {
	for row in try_make(n)! {
		if row.names.len == 1 {
			return row.names[0].len
		}
	}
	return 0
}

fn stop(n int) int {
	mut total := 0
	mut rows := make(n)
	for row in rows {
		if row.names.len == 1 {
			break
		}
		total += row.names[0].len
	}
	for row in rows {
		if row.names[0] == 'd' {
			continue
		}
		total += row.names.len
	}
	return total
}

fn last_view(n int) string {
	mut last := ''
	for view in views(n) {
		last = view.text
	}
	return last
}

fn find_view(n int) View {
	for view in views(n) {
		if view.text.starts_with('w') {
			return view
		}
	}
	return View{}
}

fn elements(rows []Row) int {
	mut total := 0
	mut kept := []Row{}
	for row in Cursor{rows, 0} {
		if row.names.len == 0 {
			continue
		}
		kept << row
		total += row.names[0].len
	}
	for row in kept {
		total += row.names.len
	}
	return total
}

fn shared_pointers(rows []Keyed) int {
	mut total := 0
	keyed_rows := KeyedRows{rows, 0}
	for row in keyed_rows {
		total += row.text.len + row.keys.n + row.ref.keys.n
	}
	return total
}

fn shared_texts(texts []string) int {
	mut total := 0
	for view in Views{texts, 0} {
		total += view.text.len
	}
	return total
}

fn main() {
	texts := ['t'.repeat(os.args.len + 1), 'u'.repeat(os.args.len + 2)]
	rows := [Row{['x'.repeat(2), 'y'.repeat(3)]}, Row{['z'.repeat(4)]}]
	keys := &Keys{2}
	keyed := [Keyed{keys, Ref{keys}, 'k'.repeat(3)}, Keyed{keys, Ref{keys}, 'l'.repeat(4)}]
	eprintln('BEGIN')
	mut total := 0
	for i in 0 .. 3 {
		total += all(i)
		total += early(i) or { 0 }
		total += early(100) or { 5 }
		total += stop(i)
		total += shared_texts(texts)
		total += elements(rows)
		total += shared_pointers(keyed)
	}
	eprintln('END')
	x := last_view(4)
	y := find_view(5)
	more := ['p'.repeat(2), 'q'.repeat(2), 'r'.repeat(2), 's'.repeat(3)]
	assert more.len == 4
	assert x == 'w4'
	assert y.text == 'w5'
	assert texts == ['tt', 'uuu']
	assert rows[0].names == ['xx', 'yyy']
	assert rows[1].names == ['zzzz']
	assert keyed[1].text == 'llll'
	assert keys.n == 2
	assert total == 162
	println('ok')
}
"

fn test_autofree_frees_the_values_of_a_custom_iterator() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_iterator_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_iterator_source) or { panic(err) }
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
