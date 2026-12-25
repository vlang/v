import os

// With -autofree, a swap of local variables (`a, b = b, a`) cloned each value
// and never freed the old ones. A swap only moves each value to another of the
// variables, so it needs no copy.
const autofree_swap_locals_source = "struct Box {
	name  string
	items []string
}

fn swap_arrays(n int) int {
	mut previous := []int{len: n, init: index}
	mut current := []int{len: n}
	for _ in 0 .. 3 {
		current[0] = previous[0] + 1
		unsafe {
			previous, current = current, previous
		}
	}
	return previous[0] + current.len
}

fn swap_strings(n int) int {
	mut a := 'a'.repeat(n)
	mut b := 'b'.repeat(n + 1)
	for _ in 0 .. 3 {
		a, b = b, a
	}
	return a.len * 10 + b.len
}

fn rotate_structs(n int) int {
	mut x := Box{'x'.repeat(n), ['p'.repeat(n)]}
	mut y := Box{'y'.repeat(n + 1), ['q'.repeat(n)]}
	mut z := Box{'z'.repeat(n + 2), ['r'.repeat(n)]}
	for _ in 0 .. 2 {
		x, y, z = y, z, x
	}
	return x.name.len * 100 + y.name.len * 10 + z.name.len + x.items.len
}

fn total(xs []int) int {
	mut sum := 0
	for x in xs {
		sum += x
	}
	return sum
}

fn swap_and_reassign(n int) []int {
	mut a := []int{len: n, init: index}
	mut b := []int{len: n + 1, init: index}
	mut sum := 0
	for i in 0 .. 4 {
		if i % 2 == 0 {
			unsafe {
				a, b = b, a
			}
		}
		sum += total(a)
		b = []int{len: n, init: i}
	}
	a[0] = sum
	return a
}

fn main() {
	mut t := 0
	eprintln('BEGIN arrays')
	for i in 0 .. 3 {
		t += swap_arrays(i + 2)
	}
	eprintln('END arrays')
	eprintln('BEGIN strings')
	for i in 0 .. 3 {
		t += swap_strings(i + 2)
	}
	eprintln('END strings')
	eprintln('BEGIN structs')
	for i in 0 .. 3 {
		t += rotate_structs(i + 2)
	}
	eprintln('END structs')
	eprintln('BEGIN reassigned')
	for i in 0 .. 3 {
		r := swap_and_reassign(i + 2)
		t += r[0]
	}
	eprintln('END reassigned')
	println(t)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_swap_locals() {
	root := os.join_path(os.vtmp_dir(), 'autofree_swap_locals_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_swap_locals_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['arrays', 'strings', 'structs', 'reassigned'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A swap moves its values only when each local owns its value. A local can also be a view of
// storage that something else owns, such as `mut a := unsafe { g.rows }`. The end of the scope
// must not free the source of such a view.
const autofree_swap_views_source = "struct Grid {
	name string
mut:
	rows []int
}

struct Pair {
	name  string
	items []string
}

fn text(prefix string, n int) string {
	return prefix.repeat(n)
}

fn pair(prefix string, n int) Pair {
	return Pair{text(prefix, n), [text(prefix, n + 1), text(prefix, n + 2)]}
}

fn (g &Grid) field(n int) int {
	mut prev := unsafe { g.rows }
	mut cur := []int{len: n}
	for i in 0 .. 3 {
		for j in 0 .. n {
			cur[j] = prev[j] + i
		}
		unsafe {
			prev, cur = cur, prev
		}
	}
	return prev[0]
}

fn parameter(xs []string) int {
	mut a := unsafe { xs }
	mut b := [text('p', 9)]
	for _ in 0 .. 3 {
		unsafe {
			a, b = b, a
		}
	}
	return a.len + b.len
}

fn element(rows [][]int) int {
	mut a := unsafe { rows[0] }
	mut b := []int{len: 4, init: index}
	unsafe {
		a, b = b, a
	}
	return a.len + b.len
}

fn dereference(p &Pair) int {
	mut a := unsafe { *p }
	mut b := pair('d', 7)
	unsafe {
		a, b = b, a
	}
	return a.name.len + b.name.len
}

fn map_parameter(m map[string]string) int {
	mut a := unsafe { m }
	mut b := {
		text('k', 8): text('v', 8)
	}
	unsafe {
		a, b = b, a
	}
	return a.len + b.len
}

fn conditional(xs []int, ys []int) int {
	mut a := unsafe { xs }
	mut b := unsafe { ys }
	if a.len > b.len {
		unsafe {
			a, b = b, a
		}
	}
	return a.len * 10 + b.len
}

fn slice(xs []int) int {
	mut a := unsafe { xs[1..] }
	mut b := []int{len: 5, init: index}
	unsafe {
		a, b = b, a
	}
	return a.len + b.len
}

fn view_in_one_branch(xs []int, view bool) int {
	mut a := []int{len: 3, init: index}
	mut b := []int{len: 5, init: index}
	if view {
		a = unsafe { xs }
	}
	unsafe {
		a, b = b, a
	}
	return a.len + b.len
}

fn view_later_in_loop(xs []int) int {
	mut a := []int{len: 3, init: index}
	mut b := []int{len: 5, init: index}
	for i in 0 .. 3 {
		unsafe {
			a, b = b, a
		}
		if i == 1 {
			a = unsafe { xs }
		}
	}
	return a.len + b.len
}

// The other direction: something else keeps the value of a local that owned it.
struct Keeper {
mut:
	rows [][]int
	last []int
}

fn (mut k Keeper) keep(n int) int {
	mut a := []int{len: n, init: index + 1}
	mut b := []int{len: n, init: index + 2}
	k.last = unsafe { a }
	for _ in 0 .. 3 {
		k.rows << unsafe { b }
		unsafe {
			a, b = b, a
		}
	}
	return a.len + b.len
}

fn loop_over_swapped(n int) string {
	mut a := [text('m', n), text('n', n), text('o', n)]
	mut out := ''
	for s in a {
		mut b := [text('z', n), text('y', n), text('x', n)]
		unsafe {
			a, b = b, a
		}
		out += s
	}
	return out
}

fn block_scope(n int) string {
	mut a := text('i', n)
	for i in 0 .. 3 {
		mut b := text('j', n + i)
		a, b = b, a
	}
	return a
}

fn static_local(n int) int {
	unsafe {
		mut static kept := ''
		mut b := text('t', n)
		kept, b = b, kept
		return kept.len * 10 + b.len
	}
}

// churn reuses the memory that was freed, so a read of it gives other contents.
fn churn() int {
	mut n := 0
	for size in 1 .. 24 {
		for _ in 0 .. 8 {
			filled := []int{len: size, init: 7777 + index}
			letters := '#'.repeat(size)
			n += filled.len + letters.len
		}
	}
	return n
}

fn main() {
	mut grid := Grid{
		name: 'g'
		rows: []int{len: 4, init: index + 1}
	}
	strings := [text('a', 6), text('b', 7)]
	rows := [[1, 2, 3], [4, 5]]
	source := pair('s', 5)
	table := {
		text('q', 5): text('w', 6)
	}
	long := []int{len: 6, init: index + 1}
	short := []int{len: 2, init: index + 1}
	mut keeper := Keeper{}
	mut calls := []int{}
	for _ in 0 .. 2 {
		calls << grid.field(4)
		calls << parameter(strings)
		calls << element(rows)
		calls << dereference(&source)
		calls << map_parameter(table)
		calls << conditional(long, short)
		calls << slice(long)
		calls << view_in_one_branch(long, true)
		calls << view_in_one_branch(long, false)
		calls << view_later_in_loop(long)
		calls << keeper.keep(3)
		calls << static_local(4)
		churn()
	}
	println(calls)
	println(grid.rows)
	println(strings)
	println(rows)
	println(source)
	println(table)
	println(long)
	println(short)
	println(keeper.last)
	println(keeper.rows)
	println(loop_over_swapped(3))
	println(block_scope(3))
	println('ok')
}
"

const autofree_swap_views_output = "[4, 3, 7, 12, 2, 26, 10, 11, 8, 11, 6, 40, 4, 3, 7, 12, 2, 26, 10, 11, 8, 11, 6, 44]
[1, 2, 3, 4]
['aaaaaa', 'bbbbbbb']
[[1, 2, 3], [4, 5]]
Pair{
    name: 'sssss'
    items: ['ssssss', 'sssssss']
}
{'qqqqq': 'wwwwww'}
[1, 2, 3, 4, 5, 6]
[1, 2]
[1, 2, 3]
[[2, 3, 4], [1, 2, 3], [2, 3, 4], [2, 3, 4], [1, 2, 3], [2, 3, 4]]
mmmyyyxxx
jjjjj
ok"

fn test_autofree_swap_keeps_the_source_of_a_view() {
	root := os.join_path(os.vtmp_dir(), 'autofree_swap_views_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_swap_views_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space().replace('\r\n', '\n').ends_with(autofree_swap_views_output), '${jobs}: ${out.output}'
	}
}
