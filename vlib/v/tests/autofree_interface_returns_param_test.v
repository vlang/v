import os

const vexe = @VEXE

// The caller of an interface method does not know if the result is its argument, and frees it. So a
// method that an interface can call returns a copy of a parameter.
const interface_param_source = r'struct Row {
	id   string
	tags []string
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
		out << Row{r.id + "!", r.tags}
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

interface Filter {
	one(row Row) Row
}

struct First {}

fn (f First) one(row Row) Row {
	return row
}

struct Copy {}

fn (c Copy) one(row Row) Row {
	return Row{row.id + "?", row.tags}
}

// passed gives the result of the interface method to its own caller.
fn passed(mut step Step, rows []Row) ![]Row {
	return step.execute(rows)!
}

fn run(mut steps []Step, filters []Filter, rows []Row) !int {
	mut n := 0
	for i in 0 .. steps.len {
		a := steps[i].execute(rows)!
		b := passed(mut steps[i], rows)!
		n += a[0].id.len + b[0].id.len
	}
	for filter in filters {
		c := filter.one(rows[0])
		n += c.id.len
	}
	// A direct call of such a method.
	mut same := Same{}
	d := same.execute(rows)!
	return n + d[0].id.len
}

fn main() {
	// The strings are made at run time, because a literal is not freed.
	rows := [Row{text(`a`, 3), [text(`t`, 2)]}]
	mut steps := [Step(Same{}), Mark{}]
	n := run(mut steps, [Filter(First{}), Copy{}], rows)! + run(mut steps, [], rows)!
	// These strings take the memory of a string that was freed too early.
	more := [text(`z`, 3), text(`y`, 2), text(`x`, 3), text(`w`, 2)]
	assert more == ["zzz", "yy", "xxx", "ww"]
	assert rows[0].id == "aaa" && rows[0].tags == ["tt"]
	assert n == 41
	println("ok")
}
'

fn test_autofree_copies_a_parameter_that_an_interface_method_returns() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_interface_param_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, interface_param_source)!
	for jobs in ['1', '4'] {
		binary := os.join_path(dir, 'main_${jobs}')
		os.setenv('VJOBS', jobs, true)
		build := os.execute('${os.quoted_path(vexe)} -autofree -gc none -o ${os.quoted_path(binary)} ${os.quoted_path(source)}')
		assert build.exit_code == 0, build.output
		run := os.execute(os.quoted_path(binary))
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'ok'
	}
}
