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
