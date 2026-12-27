import os

const vexe = @VEXE

// A map, an array and a struct free what they hold, so `m['a'] = row.cells[0]` needs a copy of an
// element of an array that something else frees.
const stored_element_source = r'struct Row {
	name  string
	cells []string
	rows  []Row
}

struct Out {
mut:
	name string
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn in_map(row Row) map[string]string {
	mut m := map[string]string{}
	m["a"] = row.cells[0]
	return m
}

fn in_array(row Row) []string {
	mut list := []string{len: 2}
	for i in 0 .. 2 {
		list[i] = row.cells[i]
	}
	return list
}

fn in_field(cells []string) Out {
	mut out := Out{}
	out.name = cells[0]
	return out
}

fn from_borrowed_local(row Row) Out {
	mut out := Out{}
	first := row.rows[0]
	out.name = first.cells[0]
	return out
}

fn struct_in_array(row Row) []Row {
	mut list := [Row{}]
	list[0] = row.rows[0]
	return list
}

fn use(row Row) int {
	m := in_map(row)
	list := in_array(row)
	out := in_field(row.cells)
	first := from_borrowed_local(row)
	rows := struct_in_array(row)
	return m["a"].len + list[1].len + out.name.len + first.name.len + rows[0].cells[0].len
}

fn main() {
	// The strings are made at run time, because a literal is not freed.
	row := Row{text(`r`, 3), [text(`s`, 2), text(`t`, 2)], [
		Row{text(`u`, 3), [text(`v`, 2)], []},
	]}
	assert use(row) + use(row) == 20
	// These strings take the memory of a string that was freed too early.
	more := [text(`x`, 2), text(`y`, 2), text(`z`, 2), text(`w`, 3)]
	assert row.cells == ["ss", "tt"] && row.rows[0].cells == ["vv"]
	assert row.name == "rrr" && row.rows[0].name == "uuu"
	assert more == ["xx", "yy", "zz", "www"]
	println("ok")
}
'

fn test_autofree_copies_a_stored_element_of_a_borrowed_array() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_stored_element_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, stored_element_source)!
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
