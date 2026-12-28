import os

// These functions return their struct parameter on one path and another value on another path.
// The `return` copies the parameter, so the caller can free each result.
const autofree_returned_struct_param_source = "import math.big

struct Row {
	cells []string
	size  int
}

struct Plan {
	name  string
	plans []Plan
}

struct Number {
	digits big.Integer
	scale  int
}

struct Holder {
mut:
	row  Row
	rows []Row
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

// The new value has an array from a call.
fn trim(r Row) Row {
	if r.size == 0 {
		return r
	}
	all := text(`t`, r.size)
	return Row{all.split('t'), 0}
}

// The new value has a local array that contains the parameter.
fn join(first Plan, n int) !Plan {
	if n == 0 {
		return first
	}
	if n > 5 {
		return error('too many')
	}
	mut plans := [first]
	for i in 1 .. n {
		plans << Plan{
			name: text(`p`, i)
		}
	}
	return Plan{
		plans: plans
	}
}

// Another path returns a value that something else keeps.
fn pick(r Row, h &Holder, n int) Row {
	if n == 0 {
		return r
	}
	return if n == 1 { h.row } else { h.rows[0] }
}

// big.Integer has its own clone and free.
fn positive(n Number) Number {
	if n.scale >= 0 {
		return n
	}
	return Number{n.digits.abs(), 0}
}

fn run() int {
	mut h := Holder{
		row:  Row{[text(`h`, 3)], 1}
		rows: [Row{[text(`i`, 3)], 1}]
	}
	r := Row{[text(`r`, 3), text(`q`, 2)], 0}
	s := Row{[text(`s`, 3)], 2}
	x := trim(r)
	y := trim(s)
	mut n := x.cells.len + y.cells.len
	for i in 0 .. 3 {
		a := pick(r, h, i)
		n += a.cells[0].len
	}
	h.rows << trim(r)
	p := Plan{
		name: text(`p`, 4)
	}
	for i in [0, 3] {
		q := join(p, i) or { return 0 }
		n += q.plans.len + q.name.len
	}
	assert r.cells == ['rrr', 'qq'] && h.rows[1].cells == r.cells && p.name == 'pppp'
	return n
}

fn numbers() int {
	mut n := 0
	for scale in [-1, 1] {
		a := Number{big.integer_from_int(-7000), scale}
		b := positive(a)
		n += b.digits.bit_len() + a.digits.bit_len()
	}
	return n
}

fn main() {
	assert numbers() == 52
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 63
	println('ok')
}
"

fn test_autofree_copies_a_returned_struct_parameter() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_struct_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_struct_param_source) or { panic(err) }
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
