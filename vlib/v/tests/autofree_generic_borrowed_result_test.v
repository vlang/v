import os

// The caller frees a struct that a generic function returns, so the function copies a struct that
// its argument still owns.
const autofree_generic_borrowed_result_source = "import os

struct Row {
	name string
	tags []string
}

type Kind = Row | int | string

struct Box[T] {
	value T
	items []T
}

fn (b Box[T]) get() T {
	return b.value
}

fn (b &Box[T]) at(i int) ?T {
	if i >= b.items.len {
		return none
	}
	return b.items[i]
}

fn (b Box[T]) through_local() T {
	items := b.items
	return items[0]
}

fn (b &Box[T]) last_until(n int) T {
	mut found := b.value
	for i in 0 .. n {
		found = b.items[i]
	}
	return found
}

struct Outer[T] {
	box Box[T]
}

fn (o Outer[T]) through_field() ?T {
	box := o.box
	value := box.value
	return value
}

fn first[T](x []T) T {
	return x[0]
}

fn find[T](x []T, f fn (T) bool) ?T {
	for i in 0 .. x.len {
		if f(x[i]) {
			return x[i]
		}
	}
	return none
}

fn forward[T](x []T) ?T {
	return find[T](x, fn [T](v T) bool {
		return true
	})
}

fn best[T](x []T) T {
	mut found := x[0]
	for i in 1 .. x.len {
		if i > 5 {
			found = x[i]
		}
	}
	return found
}

fn pop[T](mut x []T) T {
	v := x[x.len - 1]
	x.delete_last()
	return v
}

fn by_if[T](x []T, n int) T {
	return if n == 0 { x[0] } else if n == 1 { x[1] } else { x[2] }
}

fn by_match[T](x []T, n int) !T {
	return match n {
		0 { x[0] }
		1 { x[1] }
		else { x[2] }
	}
}

fn unchecked[T](x []T) T {
	return unsafe { x[0] }
}

fn lookup[T](m map[string]T, key string) T {
	return m[key] or { panic(key) }
}

fn lookup_one[T](m map[int]T) T {
	return m[1] or { panic('1') }
}

fn row(c string, n int) Row {
	return Row{c.repeat(n), [c.repeat(n + 1)]}
}

fn check(r Row, c u8, n int) int {
	assert r.name.len == n && r.name[0] == c
	assert r.tags.len == 1 && r.tags[0].len == n + 1 && r.tags[0][0] == c
	return r.name.len
}

fn rows(n int) int {
	mut list := [row('a', n), row('b', n), row('c', n), row('d', n)]
	box := Box[Row]{row('e', n), [row('f', n)]}
	outer := Outer[Row]{Box[Row]{row('h', n), []}}
	named := {
		'k': row('g', n)
	}
	mut sum := 0
	for _ in 0 .. 2 {
		one := first(list)
		sum += check(one, `a`, n)
		two := find(list, fn (r Row) bool {
			return r.name[0] == `b`
		}) or { return 0 }
		sum += check(two, `b`, n)
		three := forward(list) or { return 0 }
		sum += check(three, `a`, n)
		four := best(list)
		sum += check(four, `a`, n)
		five := by_if(list, 1)
		sum += check(five, `b`, n)
		six := by_match(list, 2) or { return 0 }
		sum += check(six, `c`, n)
		seven := unchecked(list)
		sum += check(seven, `a`, n)
		eight := box.get()
		sum += check(eight, `e`, n)
		nine := box.at(0) or { return 0 }
		sum += check(nine, `f`, n)
		ten := lookup(named, 'k')
		sum += check(ten, `g`, n)
		eleven := box.through_local()
		sum += check(eleven, `f`, n)
		twelve := box.last_until(1)
		sum += check(twelve, `f`, n)
		thirteen := outer.through_field() or { return 0 }
		sum += check(thirteen, `h`, n)
	}
	last := pop(mut list)
	sum += check(last, `d`, n)
	assert list.len == 3
	for i, c in [`a`, `b`, `c`] {
		sum += check(list[i], u8(c), n)
	}
	return sum
}

// The caller does not free these results, because the map or the array still owns them.
fn borrowed(n int) int {
	names := {
		1: 'n'.repeat(n)
	}
	kinds := [Kind(row('k', n)), Kind('s'.repeat(n))]
	mut sum := 0
	for _ in 0 .. 2 {
		name := lookup_one(names)
		sum += name.len
		kind := first(kinds)
		if kind is Row {
			sum += check(kind, `k`, n)
		}
		other := by_if(kinds, 1)
		if other is string {
			sum += other.len
		}
	}
	assert names[1] == 'n'.repeat(n)
	return sum
}

fn main() {
	n := os.args.len + 3
	rows(n)
	borrowed(n)
	eprintln('BEGIN')
	mut sum := 0
	for _ in 0 .. 3 {
		sum += rows(n) + borrowed(n)
	}
	eprintln('END')
	assert sum == 3 * n * (30 + 6)
	println('ok')
}
"

fn test_autofree_generic_result_of_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_borrowed_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_borrowed_result_source) or { panic(err) }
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
