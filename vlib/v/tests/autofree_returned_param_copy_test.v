import os

// A function that returns its parameter or a new value copies the parameter, so the caller owns
// each result, and frees its argument too.
const autofree_returned_param_source = "struct Row {
	id   string
	tags []string
}

struct Num {
	id     string
	digits []int
}

struct Keep {
mut:
	rows []Row
	num  Num
}

interface Step {
mut:
	execute(rows []Row) ![]Row
}

struct Same {}

fn (mut s Same) execute(rows []Row) ![]Row {
	return rows
}

struct Mark {}

fn (mut m Mark) execute(rows []Row) ![]Row {
	mut out := []Row{}
	for r in rows {
		out << Row{r.id + '!', r.tags}
	}
	return out
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn new_num(id string, digits []int) Num {
	return Num{
		id:     id
		digits: digits
	}
}

fn rounded(n Num, places int) Num {
	if places >= n.digits.len {
		return n
	}
	return new_num(n.id, n.digits[..places])
}

fn first(rows []Row, n int) []Row {
	if n >= rows.len {
		return rows
	}
	mut out := []Row{}
	for i in 0 .. n {
		out << rows[i]
	}
	return out
}

fn replaced(chars []rune, n int) ![]rune {
	if n == 0 {
		return chars
	}
	if n > 5 {
		return error('n is too large')
	}
	mut out := []rune{cap: chars.len}
	out << chars[..1]
	out << `x`
	return out
}

fn execute(mut step Step, is_first bool, rows []Row, result []Row) ![]Row {
	return if is_first { step.execute(rows)! } else { step.execute(result)! }
}

fn finish(mut rows []Row, mut steps []Step) ![]Row {
	if steps.len == 0 {
		return rows
	}
	mut result := []Row{}
	for i in 0 .. steps.len {
		result = execute(mut steps[i], i == 0, rows, result) or { return err }
	}
	return result
}

// These keep what they return, so the caller must not free it twice.
fn kept_rows(rows []Row, n int, mut k Keep) []Row {
	if n == 0 {
		k.rows = rows
		return rows
	}
	mut out := []Row{}
	out << rows[0]
	k.rows = out
	return out
}

fn kept_num(num Num, n int, mut k Keep) Num {
	if n == 0 {
		k.num = num
		return num
	}
	return new_num(k.num.id, k.num.digits)
}

fn run(mut rows []Row, num Num, chars []rune, mut steps []Step) int {
	mut n := 0
	for i in 0 .. 3 {
		some := first(rows, i)
		r := rounded(num, i)
		c := replaced(chars, i) or { return 0 }
		n += some.len + r.id.len + r.digits.len + c.len
	}
	mut none_ := []Step{}
	a := finish(mut rows, mut none_) or { return 0 }
	b := finish(mut rows, mut steps) or { return 0 }
	return n + a[0].id.len + b[0].id.len
}

fn main() {
	mut rows := [Row{text(`a`, 3), [text(`t`, 2)]}, Row{text(`b`, 2), []}]
	num := Num{text(`n`, 3), [1, 2]}
	chars := text(`c`, 3).runes()
	mut steps := [Step(Mark{}), Same{}, Mark{}]
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(mut rows, num, chars, mut steps)
	}
	eprintln('END')
	mut k := Keep{}
	mut m := 0
	for i in 0 .. 2 {
		got := kept_rows(rows, i, mut k)
		num2 := kept_num(num, i, mut k)
		m += got.len + num2.id.len
	}
	// These strings take the memory of a string that was freed too early.
	more := [text(`z`, 3), text(`y`, 2), text(`x`, 3), text(`w`, 2)]
	assert more == ['zzz', 'yy', 'xxx', 'ww']
	assert rows[0].id == 'aaa' && rows[0].tags == ['tt'] && rows[1].id == 'bb'
	assert k.rows.len == 1 && k.rows[0].id == 'aaa' && k.num.id == 'nnn' && num.id == 'nnn'
	assert m == 9 && total == 90
	println('ok')
}
"

fn test_autofree_distinguishes_clone_functions_from_array_clone() ! {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_clone_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'helpers'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "probe" }')!
	os.write_file(os.join_path(root, 'helpers', 'helpers.v'), 'module helpers\npub fn clone(lst []int) []int { return lst }')!
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	mut code := 'import helpers\nfn clone(lst []int) []int { return lst }\n'
	calls := {
		'plain':     'clone(lst)'
		'qualified': 'helpers.clone(lst)'
		'builtin':   'lst.clone()'
	}
	for name, call in calls {
		code += 'fn pick_${name}(lst []int, keep bool) []int {
	if keep { return lst }
	return ${call}
}
'
	}
	os.write_file(source, code + 'fn main() {
	lst := [1, 2]
	println(pick_plain(lst, false).len + pick_qualified(lst, false).len + pick_builtin(lst, true).len)
}')!
	out := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', c_file, source])
	assert out.exit_code == 0, out.output
	generated := os.read_file(c_file)!
	for name, _ in calls {
		signature := ' main__pick_${name}('
		assert generated.contains(signature)
		branch := generated.all_after_last(signature).all_before('\n\t}')
		assert branch.contains('return '), branch
		assert branch.contains('array__clone') == (name == 'builtin'), branch
	}
}

fn test_autofree_copies_a_returned_parameter() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_param_source) or { panic(err) }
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
