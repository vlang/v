import os

// With -autofree, a new string or struct argument is freed after the call when the call
// converts it to a sum type, if the callee only reads it.
const autofree_sum_converted_arg_source = "import os

struct Name {
	text string
}

struct Number {
	n    int
	unit string
}

type Any = Name | Number | []int | string

struct Store {
mut:
	items []Any
}

fn size(a Any) int {
	return match a {
		Name { a.text.len }
		Number { a.n + a.unit.len }
		string { 1 }
		[]int { 2 }
	}
}

fn is_name(a Any) bool {
	return a is Name
}

fn new_name(n int) Name {
	return Name{'x'.repeat(n)}
}

fn (n Name) add(a Any, b Any) int {
	return size(a) + size(b) + n.text.len
}

fn (mut st Store) keep(a Any) int {
	st.items << a
	return st.items.len
}

fn main() {
	// Not a constant, because V folds a constant repeat() into a literal.
	n := os.args.len + 1
	mut total := 0
	eprintln('BEGIN converted')
	for _ in 0 .. 3 {
		total += size(Name{'x'.repeat(n)})
		total += size(Any(Name{'x'.repeat(n)}))
		total += size(Any('x'.repeat(n)))
		total += size(new_name(n))
		total += size('x'.repeat(n))
		if is_name(Number{ n: 1, unit: 'x'.repeat(n) }) {
			total += 100
		}
		total += Name{'y'}.add(new_name(n), 'x'.repeat(n))
	}
	eprintln('END converted')
	assert total == 36
	name := new_name(n)
	total += size(name)
	total += size(Any(name))
	assert name.text == 'xx'
	mut st := Store{}
	for i in 0 .. 3 {
		total += st.keep(new_name(n + i))
		total += st.keep('x'.repeat(n + i))
	}
	mut sizes := []int{}
	for item in st.items {
		sizes << if item is string { item.len } else { size(item) }
	}
	assert sizes == [2, 2, 3, 3, 4, 4]
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_sum_converted_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_converted_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_converted_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['converted'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
