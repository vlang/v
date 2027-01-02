import os

// A function that returns `[Value(Item{...})]` gives its caller the array and the elements.
const autofree_sum_cast_array_element_source = "struct Item {
	name string
	tags []string
}

struct Text {
	text string
}

type Value = Item | Text | string

fn item(n int) Item {
	return Item{
		name: 'name \${n}'
		tags: ['tag \${n}']
	}
}

fn literal(n int) []Value {
	return [Value(Text{'text \${n}'}), Value('string \${n}'), Item{
		name: 'name \${n}'
		tags: ['tag \${n}']
	}]
}

fn local(n int) []Value {
	values := [Value(Text{'text \${n}'})]
	return values
}

fn by_key(n int) map[string]Value {
	return {
		'key': Value(Text{'text \${n}'})
	}
}

fn wrapped(item Item) []Value {
	return [Value(item)]
}

fn size(values []Value) int {
	return values.len
}

fn use_literal(n int) {
	values := literal(n)
	assert values.len == 3
	assert values[0] is Text
	assert values[2] is Item
}

fn use_local(n int) {
	values := local(n)
	assert values.len == 1
}

fn use_map(n int) {
	values := by_key(n)
	assert values.len == 1
}

fn use_argument(n int) {
	assert size([Value(Text{'text \${n}'})]) == 1
}

fn main() {
	for n in 0 .. 3 {
		eprintln('BEGIN literal')
		use_literal(n)
		eprintln('END literal')
		eprintln('BEGIN local')
		use_local(n)
		eprintln('END local')
		eprintln('BEGIN map')
		use_map(n)
		eprintln('END map')
		eprintln('BEGIN argument')
		use_argument(n)
		eprintln('END argument')
		kept := item(n)
		values := wrapped(kept)
		assert values.len == 1
		assert kept.tags[0] == 'tag \${n}'
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_sum_cast_array_element() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_cast_array_element_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_cast_array_element_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['literal', 'local', 'map', 'argument'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
