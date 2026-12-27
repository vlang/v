import os

// A copy of an array element, the string of a builder, and a `mut` array parameter that a function
// returns are all new values, so a caller that uses the call directly frees them.
const autofree_returned_copy_source = "import strings

struct Row {
	id   string
	tags []string
}

struct Name {
	schema string
	name   string
}

struct Keep {
mut:
	name string
	rows []Row
}

fn element(n int) string {
	parts := ['a'.repeat(n), 'b'.repeat(n + 1)]
	name := parts[1]
	return name
}

fn last(parts []string) string {
	name := parts.last()
	return name
}

fn first_row(rows []Row) Row {
	row := rows.first()
	return row
}

fn direct(rows []Row) Row {
	return rows.last()
}

fn named(parts []string) !Name {
	if parts.len > 2 {
		return error('too many')
	}
	name := parts.last()
	return Name{
		schema: parts[0]
		name:   name
	}
}

fn kept_name(parts []string, mut k Keep) string {
	name := parts[0]
	k.name = name
	return name
}

fn write(mut sb strings.Builder, n int) {
	for _ in 0 .. n {
		sb.write_string('ab')
	}
}

fn text(n int) string {
	mut sb := strings.new_builder(4)
	write(mut sb, n)
	return sb.str()
}

fn twice(n int) string {
	mut sb := strings.new_builder(4)
	write(mut sb, n)
	a := sb.str()
	write(mut sb, n + 1)
	return a + sb.str()
}

fn after(mut rows []Row, n int) []Row {
	if n == 0 {
		return rows
	}
	mut r := []Row{}
	r << Row{
		id: 'n'.repeat(n)
	}
	return r
}

fn after_result(mut rows []Row, n int) ![]Row {
	if n == 0 {
		return rows
	}
	mut r := []Row{}
	r << Row{
		id: 'e'.repeat(n)
	}
	return r
}

fn joined(n int) []Row {
	mut rows := []Row{}
	rows << Row{
		id: 'j'.repeat(2)
	}
	return after(mut rows, n)
}

fn field_or_new(mut k Keep, n int) []Row {
	if n == 0 {
		return k.rows
	}
	mut r := []Row{}
	r << Row{
		id: 'f'.repeat(n)
	}
	return r
}

fn run(rows []Row, names []string) int {
	mut n := element(3).len + last(names).len
	n += first_row(rows).id.len + first_row(rows).tags[1].len + direct(rows).tags[0].len
	name := named(names) or { return 0 }
	n += name.name.len + name.schema.len
	n += text(3).len + text(0).len
	n += joined(0)[0].id.len + joined(3)[0].id.len
	mut mine := [Row{
		id: 'm'.repeat(2)
	}]
	n += after(mut mine, 0).len + after(mut mine, 4).len
	kept := after_result(mut mine, 0) or { return 0 }
	new := after_result(mut mine, 3) or { return 0 }
	return n + mine[0].id.len + kept[0].id.len + new[0].id.len
}

fn main() {
	rows := [Row{'p'.repeat(3), ['t'.repeat(2), 'u'.repeat(3)]}, Row{'q'.repeat(4), ['v'.repeat(5)]}]
	names := ['a'.repeat(3), 'b'.repeat(4)]
	mut k := Keep{
		rows: [Row{
			id: 'k'.repeat(3)
		}]
	}
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(rows, names)
	}
	eprintln('END')
	assert kept_name(names, mut k).len == 3 && twice(2).len == 10
	assert field_or_new(mut k, 0).len == 1 && field_or_new(mut k, 2).len == 1
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4 && k.name == 'aaa' && k.rows[0].id == 'kkk'
	assert names == ['aaa', 'bbbb']
	assert rows[0].id == 'ppp' && rows[1].tags == ['vvvvv']
	assert total == 138
	println('ok')
}
"

fn test_autofree_frees_a_returned_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_copy_source) or { panic(err) }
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
