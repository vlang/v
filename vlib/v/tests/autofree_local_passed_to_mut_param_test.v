import os

// A function that only changes its `mut` parameter does not share the storage of the caller's local.
// So a local that is returned after `put(mut data)` still owns its storage.
const autofree_mut_param_source = "struct Row {
	id    string
	input int
mut:
	cost  ?f64
	codes []string
}

struct Keep {
mut:
	rows  []Row
	first Row
}

struct Page {
mut:
	data []u8
	name string
}

fn put(mut data []u8, n int) {
	data[0] = u8(n)
	data[1] = u8(n + 1)
}

fn (mut p Page) set(n int) {
	p.name = 'n'.repeat(n)
}

fn number(exact bool, n int) ![]u8 {
	if exact {
		mut data := []u8{cap: 9}
		data << [u8(1), 2]
		put(mut data, n)
		return data
	}
	if n > 2 {
		mut data := []u8{cap: 3}
		data << 2
		return data
	}
	return error('no number')
}

fn add(mut rows []Row, n int) int {
	if n > 0 {
		add(mut rows, n - 1)
	}
	rows << Row{
		id:    'r'.repeat(n + 1)
		input: n
		codes: ['c'.repeat(n + 1)]
	}
	return rows.len
}

fn inner(a Row, b Row) ?f64 {
	return a.cost? * (b.cost? + b.codes.len)
}

fn set_costs(mut rows []Row, n int, cost ?f64) {
	if n == 0 {
		return
	}
	rows[n - 1].cost = cost
	set_costs(mut rows, rows[n - 1].input, cost)
}

fn store(mut k Keep, mut rows []Row) {
	k.rows = rows
	k.first = rows[0]
}

fn even(mut k Keep, mut rows []Row, n int) {
	if n > 0 {
		odd(mut k, mut rows, n - 1)
	}
}

fn odd(mut k Keep, mut rows []Row, n int) {
	if n > 0 {
		even(mut k, mut rows, n - 1)
	} else {
		k.rows = rows
	}
}

fn page(n int) []u8 {
	mut data := []u8{len: n}
	put(mut data, n)
	return data
}

fn field(n int) Page {
	mut p := Page{
		data: []u8{len: n}
	}
	put(mut p.data, n)
	return p
}

fn method(n int) Page {
	mut p := Page{}
	p.set(n)
	return p
}

fn rows(n int) []Row {
	mut l := []Row{}
	add(mut l, n)
	set_costs(mut l, l.len, 2.0)
	for i in 0 .. l.len {
		if l[i].input > 0 && l[i].id != 'x' {
			set_costs(mut l, l[i].input, inner(l[i], l[l[i].input - 1]))
		}
	}
	return l
}

fn stored(mut k Keep) []Row {
	mut l := [Row{
		id: 's'.repeat(3)
	}]
	store(mut k, mut l)
	return l
}

fn recursive(mut k Keep) []Row {
	mut l := [Row{
		id: 't'.repeat(3)
	}]
	even(mut k, mut l, 3)
	return l
}

fn run() int {
	mut n := page(5).len + int(page(6)[1])
	n += field(4).data.len + method(3).name.len
	for r in rows(3) {
		n += r.id.len + r.codes[0].len
	}
	for exact in [true, false] {
		n += int((number(exact, 5) or { return 0 })[0])
		for b in number(exact, 4) or { return 0 } {
			n += int(b)
		}
	}
	return n + rows(2).len
}

fn main() {
	mut k := Keep{}
	kept := stored(mut k).len
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4 && kept == 1
	assert k.rows[0].id == 'sss' && k.first.id == 'sss'
	mut other := Keep{}
	assert recursive(mut other).len == 1
	again := ['x'.repeat(3), 'y'.repeat(3)]
	assert again.len == 2 && other.rows[0].id == 'ttt'
	assert total == 180
	println('ok')
}
"

fn test_autofree_frees_a_returned_local_that_was_a_mut_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mut_param_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mut_param_source) or { panic(err) }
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
