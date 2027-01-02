import os
import v.cmdexec

// These programs build with `-b arm64` and must print what the C backend
// prints. They cover values that the SSA builder and the code generator handle
// in more than one way: inside a function a fixed array is the pointer to its
// elements, while rows, array elements, map values and struct fields hold the
// elements themselves.
fn run_arm64(name string, source string) []string {
	return run_arm64_with_module(name, source, '')
}

// run_arm64_with_module also writes `module_source` as the module `shapes`.
fn run_arm64_with_module(name string, source string, module_source string) []string {
	root := os.join_path(os.vtmp_dir(), 'arm64_fixed_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	if module_source != '' {
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'example' }") or { panic(err) }
		os.mkdir(os.join_path(root, 'shapes')) or { panic(err) }
		os.write_file(os.join_path(root, 'shapes', 'shapes.v'), module_source) or { panic(err) }
	}
	output := os.join_path(root, 'main')
	os.write_file(path, source) or { panic(err) }
	compiled := cmdexec.run(@VEXE, ['-b', 'arm64', '-enable-globals', '-o', output,
		if module_source == '' { path } else { root }])
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(output, []string{})
	assert run.exit_code == 0, run.output
	return run.output.trim_space().split_into_lines()
}

fn test_rows_of_nested_fixed_arrays_are_assigned_by_value() {
	$if macos && arm64 {
		assert run_arm64('rows', "struct Matrix {
mut:
	cols [4][4]f32
}

struct Holder {
mut:
	items []Matrix
	deep  [2][3][2]int
}

fn position(x f32) Matrix {
	mut m := Matrix{}
	m.cols[3] = [x, 2, 3, f32(1)]!
	return m
}

fn pair() [2]string {
	return ['a', 'b']!
}

fn main() {
	println(position(5).cols)
	mut c := [3][2]int{}
	i := 1
	mut row := [1, 2]!
	c[i] = row
	row[0] = 9
	c[2] = c[i]
	c[i][1] = 7
	c[0], c[1] = c[1], c[0]
	println(c)
	mut h := Holder{ items: [Matrix{}, Matrix{}] }
	h.items[1].cols[2] = [f32(1), 2, 3, 4]!
	h.deep[1] = [[1, 2]!, [3, 4]!, [5, 6]!]!
	h.deep[0][2] = [7, 8]!
	println(h.items[1].cols)
	println(h.deep)
	mut s := [2][2]string{}
	s[1] = pair()
	s[0] = s[1]
	println(s)
}
") == [
			'[[0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0], [5.0, 2.0, 3.0, 1.0]]',
			'[[1, 7], [0, 0], [1, 2]]',
			'[[0.0, 0.0, 0.0, 0.0], [0.0, 0.0, 0.0, 0.0], [1.0, 2.0, 3.0, 4.0], [0.0, 0.0, 0.0, 0.0]]',
			'[[[0, 0], [0, 0], [7, 8]], [[1, 2], [3, 4], [5, 6]]]',
			"[['a', 'b'], ['a', 'b']]",
		]
	}
}

fn test_default_arrays_and_maps_have_the_stride_of_fixed_array_elements() {
	$if macos && arm64 {
		assert run_arm64('strides', "__global (
	rows [][3]i32
)

struct Inner {
mut:
	rows  [][3]i32
	named map[string][3]i32
}

struct Outer {
mut:
	inner Inner
	list  [2]Inner
}

fn main() {
	rows << [i32(1), 2, 3]!
	rows << [i32(4), 5, 6]!
	println(rows)
	mut o := Outer{}
	o.inner.rows << [i32(1), 2, 3]!
	o.inner.rows << [i32(4), 5, 6]!
	println(o.inner.rows)
	o.list[1].rows << [i32(7), 8, 9]!
	o.list[1].rows << [i32(3), 2, 1]!
	println(o.list[1].rows)
	o.inner.named['a'] = [i32(4), 5, 6]!
	println(o.inner.named['a'][2])
	println(o.inner.named['missing'][2])
	mut groups := map[string][][2]f32{}
	groups['a'] << [f32(1), 2]!
	groups['a'] << [f32(3), 4]!
	println(groups)
	println(groups['missing'].len)
	println([][3]int{len: 2, init: [1, 2, 3]!})
}
") == [
			'[[1, 2, 3], [4, 5, 6]]',
			'[[1, 2, 3], [4, 5, 6]]',
			'[[7, 8, 9], [3, 2, 1]]',
			'6',
			'0',
			"{'a': [[1.0, 2.0], [3.0, 4.0]]}",
			'0',
			'[[1, 2, 3], [1, 2, 3]]',
		]
	}
}

fn test_fixed_array_literals_read_their_own_variable_in_a_loop() {
	$if macos && arm64 {
		assert run_arm64('loops', 'fn main() {
	mut split := [true, false, false]!
	mut steps := 0
	for !split[2] && steps < 10 {
		split = [split[1], split[2], split[0]]!
		steps++
	}
	println(split)
	println(steps)
	mut a := [1, 2]!
	mut old := a
	for i in 0 .. 4 {
		old = a
		a = [a[1], a[0] + i]!
	}
	println(old)
	println(a)
	mut m := [[1, 2]!, [3, 4]!]!
	for _ in 0 .. 3 {
		m = [[m[1][0], m[0][1]]!, [m[0][0], m[1][1]]!]!
	}
	println(m)
}
') == ['[false, false, true]', '1', '[3, 3]', '[3, 6]', '[[3, 2], [1, 4]]']
	}
}

fn test_small_structs_do_not_overwrite_what_follows_them() {
	$if macos && arm64 {
		assert run_arm64('small_structs', 'enum Kind as u8 {
	a
	b
	c
}

struct Three {
	kind  Kind
	two   bool
	cross bool
}

struct Seven {
	bytes [7]u8
}

struct Six {
	a u16
	b u16
	c u16
}

struct Model {
mut:
	kind  Kind
	three Three
	next  u64
	six   Six
	after u16
	seven Seven
	last  u8
}

@[noinline]
fn (mut m Model) bind(three Three, six Six, seven Seven) {
	m.three = three
	m.six = six
	m.seven = seven
}

fn main() {
	mut m := &Model{
		next:  0x1122334455667788
		after: 9
		last:  8
	}
	m.bind(Three{.b, true, true}, Six{1, 2, 3}, Seven{[u8(1), 2, 3, 4, 5, 6, 7]!})
	println(m.next.hex())
	println(m.three == Three{.b, true, true} && m.six == Six{1, 2, 3})
	println(m.seven.bytes)
	println([int(m.after), int(m.last)])
	mut items := []Three{len: 3, init: Three{.c, true, true}}
	items[0] = Three{.b, false, true}
	println(items.map(int(it.kind)))
	println(items.all(it.cross))
}
') == ['1122334455667788', 'true', '[1, 2, 3, 4, 5, 6, 7]', '[9, 8]', '[1, 2, 2]', 'true']
	}
}

fn test_bytes_above_127_of_a_string_are_unsigned() {
	$if macos && arm64 {
		assert run_arm64('bytes', r'fn first_differs(s string, p string) bool {
	first := unsafe { p.str[0] }
	return unsafe { s.str[0] } != first
}

fn main() {
	text := "\xd1\xe8\xeb\xe0 + 5"
	word := "\xd1\xe8\xeb\xe0"
	println(text.contains(word))
	println(text.index(word) or { -1 })
	println(first_differs(text, word))
	data := word.str
	println(unsafe { int(data[1]) })
	println(unsafe { int(*word.str) })
}
') == ['true', '0', 'false', '232', '209']
	}
}

fn test_fields_of_equally_named_structs_in_modules_stay_apart() {
	$if macos && arm64 {
		assert run_arm64_with_module('names', 'module main

import shapes

@[heap]
struct Actor {
mut:
	marker bool
	id     int
	note   ?int
}

struct World {
mut:
	size   int
	actors []&Actor
}

fn main() {
	mut w := &World{}
	w.actors << &Actor{
		id:   4
		note: 5
	}
	println(w.actors[0].id)
	println(w.actors[0].note != none)
	other := shapes.World.make()
	println(other.actors[0].name)
	println(other.first())
}
', "module shapes

pub struct World {
pub mut:
	actors []&Actor
}

pub struct Actor {
pub mut:
	name string
	rank int
}

pub fn World.make() &World {
	return &World{
		actors: [&Actor{
			name: 'shape'
			rank: 7
		}]
	}
}

pub fn (w &World) first() int {
	return w.actors[0].rank
}
") == ['4', 'true', 'shape', '7']
	}
}

// `p += n`, `p++` and `p - q` used bytes, and `p++` changed the value behind a
// pointer variable instead of the pointer.
fn test_pointers_move_by_whole_elements() {
	$if macos && arm64 {
		assert run_arm64('pointer_steps', 'struct Pair {
mut:
	a int
	b f64
}

struct Cursor {
mut:
	at &u32
}

fn bump(mut items []int) {
	for mut item in items {
		item++
	}
	items[0]++
}

fn main() {
	mut values := [u32(10), 11, 12, 13, 14, 15]
	mut pairs := [Pair{1, 1}, Pair{2, 2}, Pair{3, 3}]
	unsafe {
		mut p := &u32(values.data)
		p += 3
		println(*p)
		p -= 2
		println(*p)
		p++
		println(*p)
		p--
		println(*p)
		mut q := &Pair(pairs.data)
		q += 2
		println(q.a)
		q--
		println(q.a)
		println(q - &Pair(pairs.data))
		mut cursor := Cursor{&u32(values.data)}
		cursor.at += 4
		cursor.at++
		println(*cursor.at)
		println(cursor.at - p)
		mut triangle := &u32(values.data)
		for _ in 0 .. 2 {
			triangle[1], triangle[2] = triangle[2], triangle[1]
			triangle += 3
		}
	}
	println(values)
	println(pairs.map(it.a))
	mut items := [1, 2]
	bump(mut items)
	println(items)
}
') == ['13', '11', '12', '11', '3', '2', '1', '15', '4', '[10, 12, 11, 13, 15, 14]', '[1, 2, 3]',
			'[3, 3]']
	}
}

// A later element can change the variable that an earlier one was read from.
fn test_fixed_array_literals_keep_the_value_of_each_element() {
	$if macos && arm64 {
		assert run_arm64('literal_rows', 'struct Big {
mut:
	a int
	b [3]int
	c string
}

struct Holder {
mut:
	row [2]int
}

fn change(mut row [2]int) [2]int {
	row[0] += 10
	return [row[0], 7]!
}

fn change_big(mut big Big) Big {
	big.a++
	big.b[1] = 50
	big.c = "new"
	return big
}

fn change_holder(mut h Holder) [2]int {
	h.row[1] = 99
	return h.row
}

fn change_deep(mut d [2][2]int) [2][2]int {
	d[1][1] = 77
	return d
}

fn main() {
	mut row := [1, 2]!
	rows := [row, change(mut row), row]!
	println(rows)
	mut big := Big{1, [1, 2, 3]!, "old"}
	bigs := [big, change_big(mut big), big]!
	println(bigs[0].b)
	println(bigs[0].c)
	println(bigs[2].b)
	mut h := Holder{[3, 4]!}
	held := [h.row, change_holder(mut h)]!
	println(held)
	mut deep := [[1, 2]!, [3, 4]!]!
	deeps := [deep, change_deep(mut deep)]!
	println(deeps)
	mut turn := [[1, 2]!, [3, 4]!, [5, 6]!]!
	for _ in 0 .. 4 {
		turn = [turn[1], turn[2], turn[0]]!
		println(turn)
	}
	mut list := [row, change(mut row)]
	println(list)
}
') == ['[[1, 2], [11, 7], [11, 2]]', '[1, 2, 3]', 'old', '[1, 50, 3]', '[[3, 4], [3, 99]]',
			'[[[1, 2], [3, 4]], [[1, 2], [3, 77]]]', '[[3, 4], [5, 6], [1, 2]]',
			'[[5, 6], [1, 2], [3, 4]]', '[[1, 2], [3, 4], [5, 6]]', '[[3, 4], [5, 6], [1, 2]]',
			'[[11, 2], [21, 7]]']
	}
}
