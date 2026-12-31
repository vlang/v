import os

// A `for mut` variable reads the value of an element that its container frees. With -autofree, a
// generic function that stores or returns such a value must get a copy, because the caller also
// frees the result. The same holds for a `mut` parameter, a field and an element.
const autofree_for_mut_generic_argument_source = "struct Item {
mut:
	values []int
	name   string
}

type Value = []int | string

type Pointed = &Item | string

struct Box[T] {
mut:
	value T
}

struct Keeper[T] {
mut:
	items []T
}

fn (mut k Keeper[T]) put(value T) {
	k.items << value
}

struct Maker {}

fn (m Maker) wrap[T](value T) []T {
	return [value]
}

fn same[T](value T) T {
	return value
}

fn wrap[T](value T) []T {
	return [value]
}

fn box[T](value T) Box[T] {
	return Box[T]{value}
}

fn named[T](value T) map[string]T {
	return {
		'a': value
	}
}

fn optional[T](value T) ?T {
	return value
}

fn checked[T](value T) !T {
	return value
}

fn numbered[T](value T) (T, int) {
	return value, 1
}

fn store[T](mut list []T, value T) {
	list << value
}

fn first_long(mut lists [][]int) [][]int {
	for mut x in lists {
		found := wrap(x)
		if found[0].len > 1 {
			return found
		}
	}
	return []
}

fn mut_parameter(mut x []int) {
	found := wrap(x)
	println(found)
	x << 4
}

fn arrays() {
	m := Maker{}
	mut lists := [[1], [2, 3]]
	mut kept := [][]int{}
	mut last := [][]int{}
	mut keeper := Keeper[[]int]{}
	for mut x in lists {
		a := wrap(x)
		b := box(x)
		c := named(x)
		d := optional(x) or { continue }
		e := checked(x) or { continue }
		f, n := numbered(x)
		g := m.wrap(x)
		h := wrap(dump(x))
		i := if a.len > 0 { wrap(x) } else { wrap(x) }
		mut j := wrap(x)
		j = wrap(same(x))
		j << x
		store(mut kept, x)
		keeper.put(x)
		last = wrap(x)
		wrap(x)
		x = same(x)
		x << 9
		println('\${a} \${b.value} \${c} \${d} \${e} \${f} \${n} \${g} \${h} \${i} \${j}')
	}
	println('\${lists} \${kept} \${last} \${keeper.items}')
	println(first_long(mut lists))
	mut_parameter(mut lists[0])
	for i in 0 .. lists.len {
		a := wrap(lists[i])
		println(a)
	}
	b := Box[[]int]{same(lists[0])}
	for _ in 0 .. 2 {
		a := wrap(b.value)
		println(a)
	}
	for mut x in lists {
		a := wrap(x)
		if a[0].len > 9 {
			continue
		}
		println(a)
		break
	}
	println(lists)
}

fn other_values() {
	mut words := ['ab'.repeat(2)]
	for mut x in words {
		a := wrap(x)
		b, _ := numbered(x)
		x += 'c'
		println('\${a} \${b} \${x}')
	}
	mut maps := [{
		'k': 1
	}]
	for mut x in maps {
		a := wrap(x)
		b := box(x)
		println('\${a} \${b.value} \${x}')
	}
	mut items := [Item{[1], 'x'.repeat(3)}]
	for mut x in items {
		a := wrap(x)
		b := same(x)
		x.values << 2
		println('\${a[0].values} \${b.name} \${x.values}')
	}
	mut values := [Value([1, 2]), Value('y'.repeat(3))]
	for mut x in values {
		a := wrap(x)
		b := box(x)
		println('\${a} \${b.value}')
	}
	mut pointed := [Pointed('z'.repeat(3)), Pointed(&Item{[1], 'p'})]
	for mut x in pointed {
		a := wrap(x)
		b := same(x)
		println('\${a[0] is string} \${b is string}')
	}
	mut nested := [[[1], [2]]]
	for mut x in nested {
		for mut y in x {
			a := wrap(y)
			println(a)
		}
		a := wrap(x)
		println(a)
	}
	mut by_name := {
		'a': [1]
	}
	for _, mut x in by_name {
		a := wrap(x)
		x << 2
		println(a)
	}
	println('\${words} \${maps} \${items[0].values} \${values} \${nested} \${by_name}')
}

fn main() {
	for _ in 0 .. 2 {
		arrays()
		other_values()
	}
}
"

const autofree_for_mut_generic_argument_output = [
	"[[1]] [1] {'a': [1]} [1] [1] [1] 1 [[1]] [[1]] [[1]] [[1], [1]]",
	"[[2, 3]] [2, 3] {'a': [2, 3]} [2, 3] [2, 3] [2, 3] 1 [[2, 3]] [[2, 3]] [[2, 3]] [[2, 3], [2, 3]]",
	'[[1, 9], [2, 3, 9]] [[1], [2, 3]] [[2, 3]] [[1], [2, 3]]',
	'[[1, 9]]',
	'[[1, 9]]',
	'[[1, 9, 4]]',
	'[[2, 3, 9]]',
	'[[1, 9, 4]]',
	'[[1, 9, 4]]',
	'[[1, 9, 4]]',
	'[[1, 9, 4], [2, 3, 9]]',
	"['abab'] abab ababc",
	"[{'k': 1}] {'k': 1} {'k': 1}",
	'[1] xxx [1, 2]',
	'[Value([1, 2])] Value([1, 2])',
	"[Value('yyy')] Value('yyy')",
	'true true',
	'false false',
	'[[1]]',
	'[[2]]',
	'[[[1], [2]]]',
	'[[1]]',
	"['ababc'] [{'k': 1}] [1, 2] [Value([1, 2]), Value('yyy')] [[[1], [2]]] {'a': [1, 2]}",
]

fn test_autofree_copies_a_for_mut_element_that_a_generic_function_keeps() {
	root := os.join_path(os.vtmp_dir(), 'autofree_for_mut_generic_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_for_mut_generic_argument_source) or { panic(err) }
	mut sanitizer_flags := [[]string{}]
	$if macos {
		sanitizer_flags << ['-cc', 'clang', '-cflags', '-fsanitize=address']
	}
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	for flags in sanitizer_flags {
		mut command := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none']
		command << flags
		command << ['run', source]
		out := os.exec(command)
		assert out.exit_code == 0, out.output
		lines := out.output.trim_space().split_into_lines().filter(!it.contains('] x: '))
		mut expected := autofree_for_mut_generic_argument_output.clone()
		expected << autofree_for_mut_generic_argument_output
		assert lines == expected, out.output
	}
}
