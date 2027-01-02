import os

// A struct whose free() empties its own fields can still be copied.
const autofree_copy_resetting_free_source = "struct Rows {
mut:
	names  []string
	by_key map[string]string
	title  string
	note   ?string
}

fn new_rows(count int) Rows {
	mut rows := Rows{
		title: 'title'.repeat(count)
		note:  'note'.repeat(count)
	}
	for i in 0 .. count {
		rows.names << 'name' + i.str()
		rows.by_key['key' + i.str()] = 'value' + i.str()
	}
	return rows
}

// The struct can be used again after free().
fn (mut rows Rows) free() {
	unsafe {
		rows.names.free()
		rows.by_key.free()
		rows.title.free()
	}
	rows.names = []string{}
	rows.by_key = map[string]string{}
	rows.title = ''
	rows.note = none
}

struct Cursor {
	rows ?Rows
}

fn count(cursor Cursor) !int {
	rows := cursor.rows or { return error('no rows') }
	return rows.names.len + rows.by_key.len + rows.title.len
}

fn main() {
	cursor := Cursor{
		rows: new_rows(arguments().len + 1)
	}
	for _ in 0 .. 3 {
		assert count(cursor)! == 14
	}
	rows := cursor.rows or { return }
	assert rows.names == ['name0', 'name1']
	assert rows.by_key['key1'] == 'value1'
	assert count(Cursor{}) or { -1 } == -1
	println('ok')
}
"

fn test_autofree_copy_resetting_free() {
	root := os.join_path(os.vtmp_dir(), 'autofree_copy_resetting_free_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_copy_resetting_free_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
