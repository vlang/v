import os

// With -autofree, the names in the body of a `map()` were checked again after the check stage, when
// they are not in scope, and reported as undefined.
const methods = r"struct Item {
	n int
}

fn (i Item) pstr(params map[string]string) string {
	return '${i.n}${params['a']}'
}

struct List {
	name  string
	items []Item
}

fn (l List) pstr(params map[string]string) string {
	return '${l.name}(${l.items.map(it.pstr(params)).join(', ')})'
}

fn main() {
	l := List{'x', [Item{1}, Item{2}]}
	println(l.pstr({
		'a': 'b'
	}))
}
"

const nested = r"fn main() {
	n := 5
	b := [[1, 2], [3]]
	println(b.map(it.map(it + n).len).len)
	println(b.map(it.map('${it + n}').join(' ')).join(','))
	f := fn [n] (x int) string {
		return [x].map('${it * n}').join('')
	}
	println(f(3))
}
"

const generics = r"struct Box[T] {
	items []T
}

fn (b Box[T]) texts[T](n int) string {
	return b.items.map('${it}-${n}').join(',')
}

fn count[T](items []T, n int) int {
	return items.map(n + 1).len
}

fn pairs[T](items []T, last T) string {
	return items.map([it, last]).map('${it.len}').join(',')
}

fn chain[T](items []T, n int) []string {
	return items.map('${it}').filter(it.len < n).map(it + '!')
}

type Names = []string

const base = [1, 2].map(it + 1).map('c${it}').join(',')

fn main() {
	println(Box[int]{[1, 2]}.texts(4))
	println(Box[string]{['a', 'b']}.texts(4))
	println(count([1, 2], 3) + count(['x'], 3))
	println(pairs([1, 2], 3) + pairs(['x'], 'y'))
	println(chain([1, 22222], 3).join(',') + chain(['x'], 3).join(','))
	k := 'k'
	println(Names(['q']).map(it + k).join(','))
	fixed := [1, 2]!
	println(fixed.map(it + k.len))
	println(base)
}
"

fn run_autofree(name string, source string) string {
	dir := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	res := os.execute('${os.quoted_path(@VEXE)} -autofree -gc none run ${os.quoted_path(path)}')
	assert res.exit_code == 0, res.output
	return res.output.trim_space().replace('\r\n', '\n')
}

fn test_autofree_checks_a_map_body_only_in_its_scope() {
	assert run_autofree('map_methods', methods) == 'x(1b, 2b)'
	assert run_autofree('map_nested', nested) == '2\n6 7,8\n15'
	assert run_autofree('map_generics', generics) == '1-4,2-4\na-4,b-4\n3\n2,22\n1!x!\nqk\n[2, 3]\nc2,c3'
}
