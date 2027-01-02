import os

// A numeric array literal in a comparison does not allocate memory that nothing frees.
const autofree_compared_array_literal_source = "enum Color {
	red
	green
}

type Id = int

fn numbers(count int) []int {
	mut list := []int{}
	for i in 1 .. count + 1 {
		list << i
	}
	return list
}

fn compare(count int) {
	list := numbers(count)
	assert list == [1, 2, count]
	assert [1, 2, 3] == list
	assert list != [1, 2, 4]
	assert list != [1, 2]
	assert list.len == 3 && list == [1, 2, 3]
	assert list != []
	same := list == [1, 2, 3]
	assert same
}

fn compare_types(count int) {
	bytes := []u8{len: count, init: u8(index)}
	assert bytes == [u8(0), 1, 2]
	floats := []f64{len: count, init: 0.5}
	assert floats == [0.5, 0.5, 0.5]
	flags := []bool{len: count, init: index == 1}
	assert flags == [false, true, false]
	runes := []rune{len: count, init: `a`}
	assert runes == [`a`, `a`, `a`]
	colors := []Color{len: count, init: Color.green}
	assert colors == [.green, .green, .green]
	assert colors != [Color.green, .red, .green]
	ids := []Id{len: count, init: Id(7)}
	assert ids == [Id(7), 7, 7]
	small := []i16{len: count, init: i16(-1)}
	assert small == [i16(-1), -1, -1]
}

fn main() {
	eprintln('BEGIN compare')
	compare(3)
	compare(3)
	eprintln('END compare')
	eprintln('BEGIN types')
	compare_types(3)
	compare_types(3)
	eprintln('END types')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_compared_array_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_compared_array_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_compared_array_literal_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['compare', 'types'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// -prod removes the asserts, with the operands of their comparisons.
const autofree_removed_assert_source = "struct Counter {
mut:
	n int
}

fn (mut c Counter) bytes() []u8 {
	c.n++
	return [u8(1), 2]
}

fn bad() []u8 {
	panic('evaluated')
}

fn is_true(value bool) bool {
	return value
}

fn removed(mut c Counter) {
	assert bad() == [u8(1), 2]
	assert [u8(1), 2] == bad()
	assert c.bytes() == [u8(1), 2]
	assert [u8(1), 2] == c.bytes()
	assert c.bytes() != [u8(1), 3]
	assert c.n >= 0 && c.bytes() == [u8(1), 2]
	assert c.n < 0 || [u8(1), 2] == c.bytes()
	assert !(c.bytes() == [u8(1), 3])
	assert is_true(c.bytes() == [u8(1), 2])
	assert c.n == 0, 'message \${c.bytes() == [u8(1), 2]}'
}

fn kept(list []u8) bool {
	assert list == [u8(1), 2]
	same := list == [u8(1), 2]
	// The body of a function literal is not a part of the assert.
	call := fn (list []u8) bool {
		return list != [u8(1), 3]
	}
	assert call(list)
	return same && call(list)
}

fn main() {
	mut c := Counter{}
	list := [u8(1), 2]
	removed(mut c)
	eprintln('BEGIN kept')
	same := kept(list)
	eprintln('END kept')
	println('calls: \${c.n}, same: \${same}')
}
"

fn test_autofree_does_not_evaluate_operands_of_removed_assert() {
	root := os.join_path(os.vtmp_dir(), 'autofree_removed_assert_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_removed_assert_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-prod', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('calls: 0, same: true'), out.output
	// The literal of `same` and the one in the function literal.
	assert region(out.output, 'kept').count('free ptr:') == 2, out.output
}
