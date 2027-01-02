import os

// With -autofree, an assignment to an element of a `mut` array parameter saves the parameter in
// a temporary first. The parameter is a pointer in the lowered body only, and the temporary was
// indexed as a pointer. The annotation pass checks that body again when the program has generic
// calls, and rejected it: "pointer indexing is only allowed in `unsafe` blocks".
const autofree_mut_array_param_index_assign_source = "module main

struct Item {
mut:
	name string
}

fn same[T](x T) T {
	return x
}

fn next(mut n []int) int {
	n[0]++
	return 0
}

fn text(s string, n int) string {
	return s.repeat(n)
}

fn fill(mut list []string, n int) []string {
	list[0] = text('c', n)
	return [text('d', n)]
}

fn fill_nested(mut rows [][]string, n int) []string {
	rows[0][1] = text('n', n)
	rows[1] = [text('r', n)]
	return [text('d', n)]
}

fn fill_items(mut items []Item, n int) []string {
	items[0] = Item{text('i', n)}
	items[1].name = text('f', n)
	return [text('d', n)]
}

fn fill_map(mut m map[string]string, n int) []string {
	m[text('k', n)] = text('v', n)
	return [text('d', n)]
}

fn fill_once(mut list []string, mut calls []int, n int) []string {
	list[next(mut calls)] = text('o', n)
	return [text('d', n)]
}

fn grow(mut list []string, n int) string {
	for _ in 0 .. 100 {
		list << text('g', n)
	}
	return text('z', n)
}

fn fill_after_grow(mut list []string, n int) []string {
	list[0] = grow(mut list, n)
	return [text('d', n)]
}

fn main() {
	n := os_args_len() + 2
	mut list := [text('a', n), text('b', n)]
	println(fill(mut list, n))
	println(list)
	mut rows := [[text('a', n), text('b', n)], [text('e', n)]]
	println(fill_nested(mut rows, n))
	println(rows)
	mut items := [Item{text('a', n)}, Item{text('b', n)}]
	println(fill_items(mut items, n))
	println(items.map(it.name))
	mut m := map[string]string{}
	println(fill_map(mut m, n))
	println(m)
	mut calls := [0]
	println(fill_once(mut list, mut calls, n))
	println(list)
	println(calls)
	println(fill_after_grow(mut list, n))
	println(list[0])
	println(list.len)
	println(same(1))
}

fn os_args_len() int {
	return arguments().len
}
"

fn test_autofree_mut_array_param_index_assign() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mut_array_param_index_assign_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mut_array_param_index_assign_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space().split_into_lines() == [
			"['ddd']",
			"['ccc', 'bbb']",
			"['ddd']",
			"[['aaa', 'nnn'], ['rrr']]",
			"['ddd']",
			"['iii', 'fff']",
			"['ddd']",
			"{'kkk': 'vvv'}",
			"['ddd']",
			"['ooo', 'bbb']",
			'[1]',
			"['ddd']",
			'zzz',
			'102',
			'1',
		], '${jobs}: ${out.output}'
	}
}
