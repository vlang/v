import os

// With -autofree, the caller frees the value of every `!T`. A generic function that returns an
// element or a field of its argument must return a copy, because the argument keeps it.
const autofree_generic_result_copy_source = "import os

struct Pair[T] {
	left  T
	right T
}

fn (p &Pair[T]) get(is_left bool) !T {
	if is_left {
		return p.left
	}
	return p.right
}

struct Stack[T] {
mut:
	items []T
}

fn (mut s Stack[T]) pop() !T {
	if s.items.len == 0 {
		return error('empty')
	}
	item := s.items[s.items.len - 1]
	s.items.delete_last()
	return item
}

fn element[T](items []T) !T {
	return items[0]
}

fn local[T](items []T) !T {
	item := items[0]
	if items.len > 9 {
		return error('too long')
	}
	return item
}

fn value[T](items map[string]T) !T {
	return items['k']!
}

fn forward[T](items []T) !T {
	return element[T](items)!
}

fn copied[T](items []T) !T {
	return items[0].clone()
}

fn mixed[T](items []T) !T {
	if items.len > 1 {
		return items[1]
	}
	return items[0].clone()
}

fn reads(names []string, m map[string]string) !int {
	a := element[string](names)!
	b := local[string](names)!
	c := value[string](m)!
	d := forward[string](names)!
	e := copied[string](names)!
	f := mixed[string](names)!
	return a.len + b.len + c.len + d.len + e.len + f.len
}

fn arrays(rows [][]int) !int {
	row := element[[]int](rows)!
	same := local[[]int](rows)!
	return row.len + same.len
}

fn methods(pair Pair[string]) !int {
	left := pair.get(true)!
	right := pair.get(false)!
	return left.len + right.len
}

fn pops(n int) !int {
	mut stack := Stack[string]{}
	stack.items << 'p'.repeat(n)
	stack.items << 'q'.repeat(n + 1)
	last := stack.pop()!
	return last.len * 10 + stack.items.len
}

fn main() {
	// Not a constant, because V folds a constant repeat() into a literal.
	n := os.args.len
	mut total := 0
	eprintln('BEGIN results')
	for _ in 0 .. 3 {
		names := ['w'.repeat(n), 'x'.repeat(n + 1)]
		m := {
			'k': 'm'.repeat(n + 2)
		}
		total += reads(names, m) or { -1000 }
		assert names[0][0] == `w` && names[1][0] == `x`
		assert m['k'].len == n + 2
	}
	eprintln('END results')
	assert total == 27
	total = 0
	eprintln('BEGIN containers')
	for _ in 0 .. 3 {
		rows := [[1, 2].repeat(n), [3].repeat(n)]
		total += arrays(rows) or { -1000 }
		assert rows[0][1] == 2
		pair := Pair[string]{
			left:  'l'.repeat(n)
			right: 'r'.repeat(n + 1)
		}
		total += methods(pair) or { -1000 }
		assert pair.left[0] == `l` && pair.right[0] == `r`
		total += pops(n) or { -1000 }
	}
	eprintln('END containers')
	assert total == 84
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_generic_result_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_result_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_result_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['results', 'containers'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
