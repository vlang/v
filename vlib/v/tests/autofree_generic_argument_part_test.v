import os

// A generic function copies the part of its argument that it returns, so the caller must not copy
// the whole argument too: nothing would free that copy.
const autofree_generic_argument_part_source = "import os

struct Row {
	name string
}

struct List[T] {
	items []T
	one   T
}

struct Outer[T] {
	list List[T]
}

fn first[T](list List[T]) !T {
	return list.items[0]
}

fn one[T](list List[T]) T {
	return list.one
}

fn maybe[T](list List[T], i int) ?T {
	if i >= list.items.len {
		return none
	}
	return list.items[i]
}

fn last[T](list List[T]) T {
	value := list.items[list.items.len - 1]
	return value
}

fn choose[T](list List[T], i int) T {
	return if i == 0 { list.one } else { list.items[i] }
}

fn inner[T](outer Outer[T]) T {
	list := outer.list
	return list.items[0]
}

fn count[T](list List[T]) int {
	return list.items.len
}

fn row(c string, n int) Row {
	return Row{c.repeat(n)}
}

fn run(n int) int {
	list := List[Row]{[row('a', n), row('b', n)], row('c', n)}
	outer := Outer[Row]{List[Row]{[row('d', n)], row('e', n)}}
	mut sum := 0
	for _ in 0 .. 2 {
		a := first(list) or { return 0 }
		assert a.name == 'a'.repeat(n)
		b := one(list)
		assert b.name == 'c'.repeat(n)
		c := maybe(list, 1) or { return 0 }
		assert c.name == 'b'.repeat(n)
		d := last(list)
		assert d.name == 'b'.repeat(n)
		e := choose(list, 0)
		assert e.name == 'c'.repeat(n)
		f := inner(outer)
		assert f.name == 'd'.repeat(n)
		sum += a.name.len + b.name.len + c.name.len + d.name.len + e.name.len + f.name.len
		sum += count(list)
	}
	assert list.items[1].name == 'b'.repeat(n)
	return sum
}

fn main() {
	n := os.args.len + 3
	run(n)
	eprintln('BEGIN')
	mut sum := 0
	for _ in 0 .. 3 {
		sum += run(n)
	}
	eprintln('END')
	assert sum == 3 * 2 * (6 * n + 2)
	println('ok')
}
"

fn test_autofree_generic_argument_part() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_argument_part_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_argument_part_source) or { panic(err) }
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
