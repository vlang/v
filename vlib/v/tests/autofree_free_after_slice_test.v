import os

// With -autofree, `unsafe { rows.free() }` frees the elements also when the array was sliced
// before, as the end of a scope does. A slice does not own its elements.
const autofree_free_after_slice_source = "import os

struct Row {
	name string
	tags []string
}

fn make_rows(n int) []Row {
	mut rows := []Row{}
	for i in 0 .. n {
		rows << Row{'n'.repeat(i + 5), ['t'.repeat(i + 5)]}
	}
	return rows
}

@[manualfree]
fn free_after_slice(n int) int {
	mut rows := make_rows(n)
	mut total := 0
	for i in 0 .. rows[1..].len {
		total += rows[i].name.len
	}
	unsafe { rows.free() }
	return total
}

@[manualfree]
fn free_slice(n int) int {
	mut rows := make_rows(n)
	mut tail := rows[1..]
	total := tail[0].name.len
	// The slice does not own the rows.
	unsafe { tail.free() }
	assert rows[1].name.len == total && rows[n - 1].tags[0].len == n + 4
	unsafe { rows.free() }
	return total
}

fn copy_of_slice(n int) []Row {
	mut rows := make_rows(n)
	mut out := rows[1..].clone()
	out << rows[..1]
	unsafe { rows.free() }
	return out
}

fn free_and_reuse(n int) int {
	mut rows := make_rows(n)
	mut total := rows[..2].len
	unsafe { rows.free() }
	rows = make_rows(n)
	total += rows.len
	return total
}

fn free_after_loop(n int) int {
	mut rows := make_rows(n)
	rows << Row{'n'.repeat(n), ['t'.repeat(n)]}
	mut total := rows[1..].len
	for row in rows[1..] {
		total += row.name.len
	}
	unsafe { rows.free() }
	return total
}

fn main() {
	n := os.args.len + 3
	mut total := 0
	eprintln('BEGIN free')
	for _ in 0 .. 3 {
		total += free_after_slice(n) + free_slice(n) + free_and_reuse(n) + free_after_loop(n)
		out := copy_of_slice(n)
		assert out.len == n && out[0].name.len == 6 && out[n - 1].tags[0].len == 5
		total += out.len
	}
	eprintln('END free')
	assert total > 0
	println('ok')
}
"

// The elements that outlive their array are copies, so `rows.free()` and the end of a scope
// free only the elements of `rows`. If the array was sliced and a use of it can share an element,
// then `rows.free()` keeps the elements.
const autofree_retained_elements_source = "import arrays
import os

struct Row {
mut:
	name string
	tags []string
}

struct Box[T] {
mut:
	items []T
}

interface Named {
	name string
}

fn make_rows(n int) []Row {
	mut rows := []Row{}
	for i in 0 .. n {
		rows << Row{'n'.repeat(i + 5), ['t'.repeat(i + 5)]}
	}
	return rows
}

fn make_strings(n int) []string {
	mut names := []string{}
	for i in 0 .. n {
		names << 's'.repeat(i + 5)
	}
	return names
}

fn check(row Row, n int) {
	name := 'n'.repeat(n)
	tag := 't'.repeat(n)
	assert row.name == name && row.tags.len == 1 && row.tags[0] == tag
}

fn slice_or_free(n int) Row {
	mut rows := make_rows(n)
	x := rows[1..][0] or { return Row{} }
	unsafe { rows.free() }
	return x
}

fn index_or_free(n int) Row {
	mut rows := make_rows(n)
	if rows[1..].len == 0 {
		return Row{}
	}
	x := rows[1] or { return Row{} }
	unsafe { rows.free() }
	return x
}

fn index_or_scope(n int) Row {
	rows := make_rows(n)
	x := rows[1..][0] or { return Row{} }
	return x
}

fn index_or_return(n int) Row {
	rows := make_rows(n)
	return rows[1] or { Row{} }
}

fn option_element_or(n int) string {
	mut names := []?string{}
	names << 'a'.repeat(n)
	names << 'b'.repeat(n + 1)
	x := names[1] or { 'none' }
	return x
}

fn deferred_free(n int) Row {
	mut rows := make_rows(n)
	defer { unsafe { rows.free() } }
	return rows[1..][0]
}

fn slice_element_return(n int) Row {
	rows := make_rows(n)
	return rows[1..][0]
}

fn join_rows(a []Row, b []Row) []Row {
	mut out := a.clone()
	out << b
	return out
}

fn join_strings(a []string, b []string) []string {
	mut out := a.clone()
	out << b
	return out
}

fn append_rows(mut out []Row, b []Row) {
	out << b
}

@[manualfree]
fn manual_or(n int) Row {
	mut rows := make_rows(n)
	x := rows[1..][0] or { return Row{} }
	unsafe { rows.free() }
	return x
}

@[manualfree]
fn manual_append(n int) []Row {
	mut rows := make_rows(n)
	mut out := []Row{}
	if rows[1..].len > 0 {
		out << rows
	}
	unsafe { rows.free() }
	return out
}

fn joined_then_free(n int) []Row {
	mut rows := make_rows(n)
	out := join_rows(rows[1..], rows[..1])
	unsafe { rows.free() }
	return out
}

fn joined_whole(n int) []Row {
	rows := make_rows(n)
	return join_rows(rows, rows)
}

fn joined_strings(n int) []string {
	names := make_strings(n)
	return join_strings(names[1..], names)
}

fn appended(n int) []Row {
	rows := make_rows(n)
	mut out := []Row{}
	append_rows(mut out, rows)
	append_rows(mut out, rows)
	return out
}

fn (mut b Box[T]) take() T {
	x := b.items[1..][0]
	unsafe { b.items.free() }
	b.items = []T{}
	return x
}

fn (mut b Box[T]) take_tail() []T {
	mut out := []T{}
	out << b.items[1..]
	unsafe { b.items.free() }
	return out
}

fn retained(n int) {
	a := slice_or_free(n)
	check(a, 6)
	b := index_or_free(n)
	check(b, 6)
	c := index_or_scope(n)
	check(c, 6)
	d := index_or_return(n)
	check(d, 6)
	m := manual_or(n)
	check(m, 6)
	f := deferred_free(n)
	check(f, 6)
	g := slice_element_return(n)
	check(g, 6)
}

fn joined(n int) {
	b := joined_whole(n)
	assert b.len == 2 * n
	check(b[1], 6)
	check(b[n + 1], 6)
	c := joined_strings(n)
	first := 's'.repeat(6)
	second := 's'.repeat(5)
	assert c.len == 2 * n - 1 && c[0] == first && c[n - 1] == second
}

// A call can keep the elements that it gets, so `rows.free()` does not free them after a slice.
fn concat_then_free(n int) []Row {
	mut rows := make_rows(n)
	out := arrays.concat(rows[1..], ...rows[..1])
	unsafe { rows.free() }
	return out
}

@[manualfree]
fn manual_concat(n int) []Row {
	mut rows := make_rows(n)
	tail := unsafe { rows[1..] }
	out := arrays.concat(tail, ...rows[..1])
	unsafe { rows.free() }
	return out
}

fn concat_in_callee(a []Row, b []Row) []Row {
	return arrays.concat(a, ...b)
}

fn concat_through_callee(n int) []Row {
	mut rows := make_rows(n)
	out := concat_in_callee(rows[1..], rows[..1])
	unsafe { rows.free() }
	return out
}

fn last_of[T](values []T) T {
	mut found := []T{}
	for value in values {
		found << value
	}
	return found[found.len - 1]
}

fn generic_loop(n int) Row {
	mut rows := make_rows(n)
	x := last_of(rows[..2])
	unsafe { rows.free() }
	return x
}

fn insert_rows(n int) []Row {
	mut rows := make_rows(n)
	mut out := []Row{}
	if rows[1..].len > 0 {
		out.insert(0, rows)
	}
	unsafe { rows.free() }
	return out
}

fn insert_rows_scope(n int) []Row {
	rows := make_rows(n)
	mut out := []Row{}
	out.insert(0, rows)
	return out
}

@[manualfree]
fn manual_insert_rows(n int) []Row {
	mut rows := make_rows(n)
	mut out := []Row{}
	if rows[1..].len > 0 {
		out.insert(0, rows)
	}
	unsafe { rows.free() }
	return out
}

fn prepend_rows(n int) []Row {
	mut rows := make_rows(n)
	mut out := []Row{}
	if rows[1..].len > 0 {
		out.prepend(rows)
	}
	unsafe { rows.free() }
	return out
}

@[manualfree]
fn manual_prepend_rows(n int) []Row {
	mut rows := make_rows(n)
	mut out := []Row{}
	if rows[1..].len > 0 {
		out.prepend(rows)
	}
	unsafe { rows.free() }
	return out
}

@[manualfree]
fn manual_guard(n int) []Row {
	mut rows := make_rows(n)
	mut out := []Row{}
	if x := rows[1] {
		out << x
	}
	if x := rows[1..][0] {
		out << x
	}
	unsafe { rows.free() }
	return out
}

@[manualfree]
fn manual_guard_value(n int) Row {
	mut rows := make_rows(n)
	mut count := rows[1..].len
	x := if row := rows[count - n + 2] { row } else { Row{} }
	unsafe { rows.free() }
	return x
}

fn shared_with_generic_code(n int) {
	for out in [concat_then_free(n), manual_concat(n), concat_through_callee(n),
		joined_then_free(n)] {
		assert out.len == n
		check(out[0], 6)
		check(out[n - 1], 5)
	}
	x := generic_loop(n)
	check(x, 6)
}

fn inserted(n int) {
	for out in [insert_rows(n), insert_rows_scope(n), manual_insert_rows(n), prepend_rows(n),
		manual_prepend_rows(n)] {
		assert out.len == n
		check(out[0], 5)
		check(out[1], 6)
	}
}

fn guarded(n int) {
	out := manual_guard(n)
	assert out.len == 2
	check(out[0], 6)
	check(out[1], 6)
	x := manual_guard_value(n)
	check(x, 6)
}

fn slice_element(r []Row) ?Row {
	return r[1..][0]
}

fn as_named(r Row) Named {
	return r
}

fn option_of_slice(n int) Row {
	mut rows := make_rows(n)
	assert rows[1..].len > 0
	x := slice_element(rows) or { panic('no element') }
	unsafe { rows.free() }
	return x
}

fn boxed_parameter(n int) string {
	mut rows := make_rows(n)
	assert rows[1..].len > 0
	x := as_named(rows[1])
	unsafe { rows.free() }
	return x.name.clone()
}

fn field_of_or_element(n int) string {
	mut rows := make_rows(n)
	assert rows[1..].len > 0
	x := (rows[1] or { Row{} }).name
	unsafe { rows.free() }
	return x
}

fn mut_guard(n int) int {
	mut rows := make_rows(n)
	assert rows[1..].len > 0
	mut total := 0
	if mut row := rows[1] {
		row.name = 'q'.repeat(n)
		total = row.name.len
	}
	unsafe { rows.free() }
	return total
}

fn dumped_element(n int) Row {
	mut rows := make_rows(n)
	assert rows[1..].len > 0
	x := dump(rows[1])
	unsafe { rows.free() }
	return x
}

fn closure_element(n int) Row {
	mut rows := make_rows(n)
	assert rows[1..].len > 0
	f := fn [rows] () Row {
		return rows[1]
	}
	x := f()
	unsafe { rows.free() }
	return x
}

@[manualfree]
fn manual_loop(n int) []Row {
	mut rows := make_rows(n)
	mut out := []Row{}
	for row in rows[1..] {
		out << row
	}
	unsafe { rows.free() }
	return out
}

@[manualfree]
fn manual_appended_local(n int) Row {
	row := Row{'n'.repeat(n), ['t'.repeat(n)]}
	mut rows := []Row{}
	rows << row
	rows << make_rows(n)
	assert rows[1..].len == n
	unsafe { rows.free() }
	return row
}

fn shared_elements(n int) {
	a := option_of_slice(n)
	check(a, 6)
	b := boxed_parameter(n)
	expected := 'n'.repeat(6)
	assert b == expected
	c := field_of_or_element(n)
	assert c == expected
	assert mut_guard(n) == n
	d := dumped_element(n)
	check(d, 6)
	e := closure_element(n)
	check(e, 6)
	f := manual_loop(n)
	assert f.len == n - 1
	check(f[0], 6)
	g := manual_appended_local(n)
	check(g, n)
}

fn main() {
	n := os.args.len + 3
	eprintln('BEGIN retained')
	for _ in 0 .. 3 {
		retained(n)
	}
	eprintln('END retained')
	eprintln('BEGIN joined')
	for _ in 0 .. 3 {
		joined(n)
	}
	eprintln('END joined')
	// With parallel jobs, the caller does not always free these results.
	e := option_element_or(n)
	expected := 'b'.repeat(n + 1)
	assert e == expected
	m := manual_append(n)
	assert m.len == n
	check(m[1], 6)
	d := appended(n)
	assert d.len == 2 * n
	check(d[1], 6)
	check(d[n + 1], 6)
	// These can leak, but must not free an element that the result still has.
	for _ in 0 .. 3 {
		shared_with_generic_code(n)
		shared_elements(n)
		inserted(n)
		guarded(n)
	}
	// The checker does not see the types of a generic body, so these can leak.
	mut b := Box[Row]{
		items: make_rows(n)
	}
	x := b.take()
	check(x, 6)
	mut t := Box[Row]{
		items: make_rows(n)
	}
	tail := t.take_tail()
	assert tail.len == n - 1
	check(tail[0], 6)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_free_after_slice() {
	check_frees('free_after_slice', autofree_free_after_slice_source, ['free'])
}

fn test_autofree_retained_elements() {
	check_frees('retained_elements', autofree_retained_elements_source, ['retained', 'joined'])
}

// check_frees runs `program` and checks that it frees each allocation of `regions` once.
fn check_frees(name string, program string, regions []string) {
	root := os.join_path(os.vtmp_dir(), 'autofree_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, program) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for part in regions {
			r := region(out.output, part)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${part}: ${out.output}'
		}
	}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		asan := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-cc', 'clang', '-cflags', '-fsanitize=address -g', 'run', source])
		assert asan.exit_code == 0, asan.output
		assert asan.output.contains('ok'), asan.output
	}
}
