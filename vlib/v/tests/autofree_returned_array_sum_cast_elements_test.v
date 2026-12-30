import os

// With -autofree, an array or map of values explicitly cast to a sum type is new
// storage that the caller of a function returning it frees, as are elements
// appended to a returned local and an array literal passed as an argument.
const autofree_returned_sum_cast_elements_source = "import os

struct Text {
	text string
}

struct Item {
	name string
}

type Value = Item | Text

fn values(n int) []Value {
	return [Value(Text{'text \${n}'})]
}

fn values_local(n int) []Value {
	x := [Value(Text{'text \${n}'})]
	return x
}

fn values_append(n int) []Value {
	mut x := []Value{}
	x << Value(Text{'text \${n}'})
	return x
}

fn values_map(n int) map[string]Value {
	return {
		'k': Value(Text{'text \${n}'})
	}
}

fn size(a []Value) int {
	return a.len
}

fn main() {
	mut t := 0
	for n in 0 .. 4 {
		eprintln('BEGIN values')
		t += values(n).len
		eprintln('END values')
		eprintln('BEGIN local')
		t += values_local(n).len
		eprintln('END local')
		eprintln('BEGIN append')
		t += values_append(n).len
		eprintln('END append')
		eprintln('BEGIN map')
		t += values_map(n).len
		eprintln('END map')
		eprintln('BEGIN arg')
		t += size([Value(Text{'text \${n}'})])
		eprintln('END arg')
	}
	assert t == 20
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_returned_array_of_sum_cast_elements() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_sum_cast_elements_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_sum_cast_elements_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['values', 'local', 'append', 'map', 'arg'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
