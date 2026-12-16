struct CopyItem {
	id   int
	name string
}

struct CopyHolder {
mut:
	buf [4]u8
}

type CopyBytes = []u8
type CopyBuf = [4]u8

const copy_table = [10, 20, 30]!

fn copy_into_fixed_param(mut buf [4]int, src []int) int {
	return copy(mut buf, src)
}

fn copy_into_array_param(mut dst []int, src [3]int) int {
	return copy(mut dst, src)
}

fn copy_generic[T](mut dst []T, src []T) int {
	return copy(mut dst, src)
}

fn copy_make_fixed() [3]int {
	return [7, 8, 9]!
}

fn test_copy_array_to_fixed_array() {
	items := [CopyItem{1, 'a'}, CopyItem{2, 'b'}, CopyItem{3, 'c'}, CopyItem{4, 'd'}, CopyItem{5, 'e'}]
	mut fixed := [4]CopyItem{}
	assert copy(mut fixed, items) == 4
	assert fixed[0] == CopyItem{1, 'a'}
	assert fixed[3] == CopyItem{4, 'd'}
	mut short := [4]CopyItem{}
	assert copy(mut short, items[..2]) == 2
	assert short[1] == CopyItem{2, 'b'}
	assert short[2] == CopyItem{}
}

fn test_copy_any_element_type() {
	mut ints := []int{len: 3}
	assert copy(mut ints, [1, 2, 3, 4]) == 3
	assert ints == [1, 2, 3]
	mut strs := []string{len: 2}
	assert copy(mut strs, ['x', 'y', 'z']) == 2
	assert strs == ['x', 'y']
	mut floats := []f64{len: 2}
	assert copy_generic(mut floats, [1.5, 2.5, 3.5]) == 2
	assert floats == [1.5, 2.5]
	// nested arrays are copied shallowly, like an assignment
	mut nested := [][]int{len: 1}
	assert copy(mut nested, [[1, 2]]) == 1
	assert nested[0] == [1, 2]
}

fn test_copy_bytes() {
	mut buf := []u8{len: 3}
	assert copy(mut buf, [u8(1), 2, 3, 4]) == 3
	assert buf == [u8(1), 2, 3]
	mut dst := []u8{len: 6}
	assert copy(mut dst[2..], [u8(7), 8, 9]) == 3
	assert dst == [u8(0), 0, 7, 8, 9, 0]
}

fn test_copy_writes_through_fixed_array_slices() {
	mut buf := [4]u8{}
	assert copy(mut buf[1..], [u8(1), 2, 3, 4, 5]) == 3
	assert buf == [u8(0), 1, 2, 3]!
	assert copy(mut buf[..2], [u8(9), 9, 9]) == 2
	assert buf == [u8(9), 9, 2, 3]!
	mut h := CopyHolder{}
	assert copy(mut h.buf, [u8(5), 6]) == 2
	assert copy(mut h.buf[2..], h.buf[..2]) == 2
	assert h.buf == [u8(5), 6, 5, 6]!
}

fn test_copy_overlapping() {
	mut a := [1, 2, 3, 4, 5]
	assert copy(mut a[1..], a) == 4
	assert a == [1, 1, 2, 3, 4]
	mut b := [1, 2, 3, 4, 5]
	assert copy(mut b, b[2..]) == 3
	assert b == [3, 4, 5, 4, 5]
	mut f := [1, 2, 3, 4, 5]!
	assert copy(mut f, f[2..]) == 3
	assert f == [3, 4, 5, 4, 5]!
}

fn test_copy_string_source() {
	mut bytes := []u8{len: 3}
	assert copy(mut bytes, 'hello') == 3
	assert bytes == 'hel'.bytes()
	mut fixed := [8]u8{}
	word := 'hi!'
	assert copy(mut fixed, word) == 3
	assert fixed[..3] == 'hi!'.bytes()
	assert fixed[3] == 0
}

fn test_copy_fixed_array_sources() {
	mut dst := []int{len: 5}
	local := [4, 5, 6]!
	assert copy(mut dst, local) == 3
	assert dst == [4, 5, 6, 0, 0]
	assert copy(mut dst[3..], copy_table) == 2
	assert dst == [4, 5, 6, 10, 20]
	assert copy(mut dst, copy_make_fixed()) == 3
	assert dst == [7, 8, 9, 10, 20]
}

fn test_copy_mut_params() {
	mut fixed := [4]int{}
	assert copy_into_fixed_param(mut fixed, [1, 2]) == 2
	assert fixed == [1, 2, 0, 0]!
	mut arr := []int{len: 2}
	assert copy_into_array_param(mut arr, [3, 4, 5]!) == 2
	assert arr == [3, 4]
}

fn test_copy_aliases() {
	mut bytes := CopyBytes([]u8{len: 2})
	assert copy(mut bytes, 'xyz') == 2
	assert bytes[1] == `y`
	mut buf := CopyBuf([4]u8{})
	assert copy(mut buf, [u8(1), 2, 3, 4, 5]) == 4
	assert buf[3] == 4
}

fn test_copy_empty() {
	mut empty := []int{}
	assert copy(mut empty, [1, 2]) == 0
	mut ints := [1, 2]
	assert copy(mut ints, []int{}) == 0
	assert ints == [1, 2]
}

fn fixed_first() {}

fn b() {}

fn c() {}

fn v() {}

fn test_any_all_of_ints() {
	ia := [1, 2, 3]!

	assert ia.any(it > 2)
	assert ia.any(|x| x > 2)
	assert [1, 2, 3]!.any(it > 2)
	assert [1, 2, 3]!.any(|x| x > 2)

	assert !ia.all(it > 1)
	assert !ia.all(|x| x > 1)
	assert ![1, 2, 3]!.all(it > 1)
	assert ![1, 2, 3]!.all(|x| x > 1)

	assert ia.any(it == 2)
	assert ia.any(|x| x == 2)
	assert [1, 2, 3]!.any(it == 2)
	assert [1, 2, 3]!.any(|x| x == 2)

	assert !ia.all(it == 3)
	assert !ia.all(|x| x == 3)
	assert ![1, 2, 3]!.all(it == 3)
	assert ![1, 2, 3]!.all(|x| x == 3)
}

fn test_any_all_of_strings() {
	sa := ['a', 'b', 'c']!

	assert sa.any(it == 'b')
	assert sa.any(|x| x == 'b')
	assert ['a', 'b', 'c']!.any(it == 'b')
	assert ['a', 'b', 'c']!.any(|x| x == 'b')

	assert !sa.all(it == 'c')
	assert !sa.all(|x| x == 'c')
	assert !['a', 'b', 'c']!.all(it == 'c')
	assert !['a', 'b', 'c']!.all(|x| x == 'c')
}

fn test_any_all_of_voidptrs() {
	pa := [voidptr(123), voidptr(45), voidptr(99)]!

	assert pa.any(it == voidptr(45))
	assert pa.any(|x| x == voidptr(45))
	assert [voidptr(123), voidptr(45), voidptr(99)]!.any(it == voidptr(45))
	assert [voidptr(123), voidptr(45), voidptr(99)]!.any(|x| x == voidptr(45))

	assert !pa.all(it == voidptr(123))
	assert !pa.all(|x| x == voidptr(123))
	assert ![voidptr(123), voidptr(45), voidptr(99)]!.all(it == voidptr(123))
	assert ![voidptr(123), voidptr(45), voidptr(99)]!.all(|x| x == voidptr(123))
}

fn test_any_all_of_fns() {
	fa := [fixed_first, b, c]!

	assert fa.any(it == b)
	assert fa.any(|x| x == b)
	assert [fixed_first, b, c]!.any(it == b)
	assert [fixed_first, b, c]!.any(|x| x == b)

	assert !fa.all(it == v)
	assert !fa.all(|x| x == v)
	assert ![fixed_first, b, c]!.all(it == v)
	assert ![fixed_first, b, c]!.all(|x| x == v)
}

fn test_contains_of_ints() {
	ia := [1, 2, 3]!
	mut ii := ia.contains(2)
	dump(ii)
	assert ii
	assert [1, 2, 3]!.contains(2)

	ii = ia.contains(5)
	dump(ii)
	assert !ii
	assert ![1, 2, 3]!.contains(5)
}

fn test_contains_of_strings() {
	sa := ['a', 'b', 'c']!
	mut si := sa.contains('b')
	dump(si)
	assert si
	assert ['a', 'b', 'c']!.contains('b')

	si = sa.contains('v')
	dump(si)
	assert !si
	assert !['a', 'b', 'c']!.contains('v')
}

fn test_contains_of_voidptrs() {
	pa := [voidptr(123), voidptr(45), voidptr(99)]!
	mut pi := pa.contains(voidptr(45))
	dump(pi)
	assert pi
	assert [voidptr(123), voidptr(45), voidptr(99)]!.contains(voidptr(45))

	pi = pa.contains(unsafe { nil })
	dump(pi)
	assert !pi
	assert ![voidptr(123), voidptr(45), voidptr(99)]!.contains(unsafe { nil })
}

fn test_contains_of_fns() {
	fa := [fixed_first, b, c]!
	mut fi := fa.contains(b)
	dump(fi)
	assert fi
	assert [fixed_first, b, c]!.contains(b)

	fi = fa.contains(v)
	dump(fi)
	assert !fi
	assert ![fixed_first, b, c]!.contains(v)
}

fn test_index_of_ints() {
	ia := [1, 2, 3]!
	mut ii := ia.index(2)
	dump(ii)
	assert ii == 1
	assert [1, 2, 3]!.index(2) == 1

	ii = ia.index(5)
	dump(ii)
	assert ii == -1
	assert [1, 2, 3]!.index(5) == -1
}

fn test_index_of_strings() {
	sa := ['a', 'b', 'c']!
	mut si := sa.index('b')
	dump(si)
	assert si == 1
	assert ['a', 'b', 'c']!.index('b') == 1

	si = sa.index('v')
	dump(si)
	assert si == -1
	assert ['a', 'b', 'c']!.index('v') == -1
}

fn test_index_of_voidptrs() {
	pa := [voidptr(123), voidptr(45), voidptr(99)]!
	mut pi := pa.index(voidptr(45))
	dump(pi)
	assert pi == 1
	assert [voidptr(123), voidptr(45), voidptr(99)]!.index(voidptr(45)) == 1

	pi = pa.index(unsafe { nil })
	dump(pi)
	assert pi == -1
	assert [voidptr(123), voidptr(45), voidptr(99)]!.index(unsafe { nil }) == -1
}

fn test_index_of_fns() {
	fa := [fixed_first, b, c]!
	mut fi := fa.index(b)
	dump(fi)
	assert fi == 1
	assert [fixed_first, b, c]!.index(b) == 1

	fi = fa.index(v)
	dump(fi)
	assert fi == -1
	assert [fixed_first, b, c]!.index(v) == -1
}

fn test_fixed_array_map() {
	a := [1, 2, 3]!

	b1 := a.map(it * 2)
	println(b1)
	assert b1 == [2, 4, 6]!
	b10 := [1, 2, 3]!.map(it * 2)
	assert b10 == [2, 4, 6]!
	assert [1, 2, 3]!.map(it * 2) == [2, 4, 6]!

	b11 := a.map(|x| x * 2)
	println(b11)
	assert b11 == [2, 4, 6]!
	b110 := [1, 2, 3]!.map(|x| x * 2)
	assert b110 == [2, 4, 6]!
	assert [1, 2, 3]!.map(|x| x * 2) == [2, 4, 6]!

	b2 := a.map('${it}')
	println(b2)
	assert b2 == ['1', '2', '3']!
	b20 := [1, 2, 3]!.map('${it}')
	assert b20 == ['1', '2', '3']!
	assert [1, 2, 3]!.map('${it}') == ['1', '2', '3']!

	b22 := a.map(|x| '${x}')
	println(b22)
	assert b22 == ['1', '2', '3']!
	b220 := [1, 2, 3]!.map(|x| '${x}')
	assert b220 == ['1', '2', '3']!
	assert [1, 2, 3]!.map(|x| '${x}') == ['1', '2', '3']!

	b3 := a.map(it + 2)
	println(b3)
	assert b3 == [3, 4, 5]!
	b30 := [1, 2, 3]!.map(it + 2)
	assert b30 == [3, 4, 5]!
	assert [1, 2, 3]!.map(it + 2) == [3, 4, 5]!

	b33 := a.map(|x| x + 2)
	println(b33)
	assert b33 == [3, 4, 5]!
	b330 := [1, 2, 3]!.map(|x| x + 2)
	assert b330 == [3, 4, 5]!
	assert [1, 2, 3]!.map(|x| x + 2) == [3, 4, 5]!
}

struct User {
	age  int
	name string
}

fn test_fixed_array_reverse_in_place() {
	mut a := ['hi', '1', '5', '3']!
	a.reverse_in_place()
	assert a == ['3', '5', '1', 'hi']!

	mut nums := [67, -3, 108, 42, 7]!
	nums.reverse_in_place()
	assert nums == [7, 42, 108, -3, 67]!

	mut users := [User{22, 'Peter'}, User{20, 'Bob'}, User{25, 'Alice'}]!
	users.reverse_in_place()
	assert users[0].age == 25
	assert users[1].age == 20
	assert users[2].age == 22
	assert users[0].name == 'Alice'
	assert users[1].name == 'Bob'
	assert users[2].name == 'Peter'
}

fn test_fixed_array_reverse() {
	a := ['hi', '1', '5', '3']!
	b := a.reverse()
	assert a == ['hi', '1', '5', '3']!
	assert b == ['3', '5', '1', 'hi']!
	assert ['hi', '1', '5', '3']!.reverse() == ['3', '5', '1', 'hi']!

	mut nums := [67, -3, 108, 42, 7]!
	n := nums.reverse()
	assert nums == [67, -3, 108, 42, 7]!
	assert n == [7, 42, 108, -3, 67]!
	assert [67, -3, 108, 42, 7]!.reverse() == [7, 42, 108, -3, 67]!

	mut users := [User{22, 'Peter'}, User{20, 'Bob'}, User{25, 'Alice'}]!
	u := users.reverse()

	assert users[0].age == 22
	assert users[1].age == 20
	assert users[2].age == 25
	assert users[0].name == 'Peter'
	assert users[1].name == 'Bob'
	assert users[2].name == 'Alice'

	assert u[0].age == 25
	assert u[1].age == 20
	assert u[2].age == 22
	assert u[0].name == 'Alice'
	assert u[1].name == 'Bob'
	assert u[2].name == 'Peter'

	u2 := [User{22, 'Peter'}, User{20, 'Bob'}, User{25, 'Alice'}]!.reverse()
	assert u2[0].age == 25
	assert u2[1].age == 20
	assert u2[2].age == 22
	assert u2[0].name == 'Alice'
	assert u2[1].name == 'Bob'
	assert u2[2].name == 'Peter'
}

fn test_fixed_array_sort() {
	mut a := ['hi', '1', '5', '3']!
	a.sort()
	assert a == ['1', '3', '5', 'hi']!

	mut nums := [67, -3, 108, 42, 7]!
	nums.sort()
	assert nums == [-3, 7, 42, 67, 108]!

	nums.sort(a < b)
	assert nums == [-3, 7, 42, 67, 108]!

	nums.sort(b < a)
	assert nums == [108, 67, 42, 7, -3]!

	mut users := [User{22, 'Peter'}, User{20, 'Bob'}, User{25, 'Alice'}]!
	users.sort(a.age < b.age)
	assert users[0].age == 20
	assert users[1].age == 22
	assert users[2].age == 25
	assert users[0].name == 'Bob'
	assert users[1].name == 'Peter'
	assert users[2].name == 'Alice'

	users.sort(a.age > b.age)
	assert users[0].age == 25
	assert users[1].age == 22
	assert users[2].age == 20

	users.sort(b.age > a.age)
	assert users[0].age == 20
	assert users[1].age == 22
	assert users[2].age == 25

	users.sort(a.name < b.name)
	assert users[0].name == 'Alice'
	assert users[1].name == 'Bob'
	assert users[2].name == 'Peter'
}

fn test_fixed_array_sort_preserves_relative_order_for_equal_elements() {
	mut source := [User{4, 'B'}, User{4, 'A'}, User{5, 'C'}]!

	mut sorted := source
	sorted.sort(a.age > b.age)
	assert sorted[0].name == 'C'
	assert sorted[1].name == 'B'
	assert sorted[2].name == 'A'

	copy := source.sorted(a.age > b.age)
	assert copy[0].name == 'C'
	assert copy[1].name == 'B'
	assert copy[2].name == 'A'
}

fn test_sorted_immutable_original_should_not_change() {
	a := ['hi', '1', '5', '3']!
	b := a.sorted()
	assert a == ['hi', '1', '5', '3']!
	assert b == ['1', '3', '5', 'hi']!
	assert ['hi', '1', '5', '3']!.sorted() == ['1', '3', '5', 'hi']!
}

fn test_sorted_mutable_original_should_not_change() {
	mut a := ['hi', '1', '5', '3']!
	b := a.sorted()
	assert a == ['hi', '1', '5', '3']!
	assert b == ['1', '3', '5', 'hi']!
	assert ['hi', '1', '5', '3']!.sorted() == ['1', '3', '5', 'hi']!
}

fn test_sorted_reversed() {
	aa := ['hi', '1', '5', '3']!
	bb := aa.sorted(a > b)
	assert aa == ['hi', '1', '5', '3']!
	assert bb == ['hi', '5', '3', '1']!
	assert ['hi', '1', '5', '3']!.sorted(a > b) == ['hi', '5', '3', '1']!
}

fn test_sorted_by_len() {
	a := ['hi', 'abc', 'a', 'zzzzz']!
	c := a.sorted(a.len < b.len)
	assert c == ['a', 'hi', 'abc', 'zzzzz']!
	assert ['hi', 'abc', 'a', 'zzzzz']!.sorted(a.len < b.len) == ['a', 'hi', 'abc', 'zzzzz']!
}

fn test_sort_with_compare_1() {
	mut a := ['hi', '1', '5', '3']!
	a.sort_with_compare(fn (a &string, b &string) int {
		if a < b {
			return -1
		}
		if a > b {
			return 1
		}
		return 0
	})
	assert a == ['1', '3', '5', 'hi']!
}

fn test_sorted_with_compare_1() {
	a := ['hi', '1', '5', '3']!
	b := a.sorted_with_compare(fn (a &string, b &string) int {
		if a < b {
			return -1
		}
		if a > b {
			return 1
		}
		return 0
	})
	assert a == ['hi', '1', '5', '3']!
	assert b == ['1', '3', '5', 'hi']!
	assert ['hi', '1', '5', '3']!.sorted_with_compare(fn (a &string, b &string) int {
		if a < b {
			return -1
		}
		if a > b {
			return 1
		}
		return 0
	}) == ['1', '3', '5', 'hi']!
}

struct Ka {
	s string
	i int
}

fn test_sort_with_compare_2() {
	mut arr := [
		Ka{
			s: 'bbb'
			i: 100
		},
		Ka{
			s: 'aaa'
			i: 101
		},
		Ka{
			s: 'ccc'
			i: 102
		},
	]!
	cmp := fn (a &Ka, b &Ka) int {
		return compare_strings(a.s, b.s)
	}
	arr.sort_with_compare(cmp)
	assert arr[0].s == 'aaa'
	assert arr[0].i == 101
	assert arr[1].s == 'bbb'
	assert arr[1].i == 100
	assert arr[2].s == 'ccc'
	assert arr[2].i == 102
}

fn test_sorted_with_compare_2() {
	arr := [
		Ka{
			s: 'bbb'
			i: 100
		},
		Ka{
			s: 'aaa'
			i: 101
		},
		Ka{
			s: 'ccc'
			i: 102
		},
	]!
	cmp := fn (a &Ka, b &Ka) int {
		return compare_strings(a.s, b.s)
	}
	b := arr.sorted_with_compare(cmp)
	assert arr[0].s == 'bbb'
	assert arr[0].i == 100
	assert arr[1].s == 'aaa'
	assert arr[1].i == 101
	assert arr[2].s == 'ccc'
	assert arr[2].i == 102

	assert b[0].s == 'aaa'
	assert b[0].i == 101
	assert b[1].s == 'bbb'
	assert b[1].i == 100
	assert b[2].s == 'ccc'
	assert b[2].i == 102

	b2 := [
		Ka{
			s: 'bbb'
			i: 100
		},
		Ka{
			s: 'aaa'
			i: 101
		},
		Ka{
			s: 'ccc'
			i: 102
		},
	]!.sorted_with_compare(cmp)

	assert b2[0].s == 'aaa'
	assert b2[0].i == 101
	assert b2[1].s == 'bbb'
	assert b2[1].i == 100
	assert b2[2].s == 'ccc'
	assert b2[2].i == 102
}

fn show_array(name string, a []int) {
	eprintln('${name:10} .flags: ${a.flags:34} | .cap: ${a.cap:2} | .len: ${a.len:2} | .data: ${a.data} | ${a}')
}

fn trace_delete_elements(name string, mut a []int) int {
	a.delete_many(5, 3)
	show_array(name, a)
	a << 55
	show_array(name, a)
	a << 66
	show_array(name, a)
	a << 77
	res := a.cap
	eprintln('                                        <<   ${name:10} .cap: ${a.cap} >>')
	show_array(name, a)
	a << 88
	show_array(name, a)
	a << 99
	show_array(name, a)
	eprintln('-------------------------------')
	return res
}

fn test_array_cap_after_deletion() {
	mut a := [0]
	mut middle_cap := 0

	a = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
	middle_cap = trace_delete_elements('normal', mut a)
	assert middle_cap == 10
	assert a.len == 12
	assert a.cap == 20

	a = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
	unsafe { a.flags.set(.noslices) }
	middle_cap = dump(trace_delete_elements('noslices', mut a))
	assert middle_cap == 10
	assert a.len == 12
	assert a.cap == 20

	a = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
	unsafe { a.flags.set(.noshrink) }
	middle_cap = dump(trace_delete_elements('noshrink', mut a))
	assert middle_cap == 10
	assert a.len == 12
	assert a.cap == 20

	// Note: deleting array elements should not shrink the backing
	// memory block, thus << after the deletion will still have space
	// till .cap is reached.
	a = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
	unsafe { a.flags.set(.noslices | .noshrink) }
	middle_cap = dump(trace_delete_elements('both', mut a))
	assert middle_cap == 10
	assert a.len == 12
	assert a.cap == 20
}

fn fixed_array_on_the_heap(len int, size int) []u8 {
	data := vcalloc(size)
	println(ptr_str(data))
	return unsafe {
		array{
			element_size: 1
			len:          len
			cap:          size
			data:         data
			flags:        .noshrink | .nogrow | .nofree
		}
	}
}

fn test_array_fixed_growth() {
	mut x := fixed_array_on_the_heap(0, 10)
	println(ptr_str(x.data))
	x << 5
	x << 10
	x << 15
	x << 20
	dump(x)
	dump(x.flags)
	assert x[2] == 15
	assert x.flags == .noshrink | .nogrow | .nofree
}

fn test_array_fixed() {
	mut x := fixed_array_on_the_heap(10, 10)
	println(ptr_str(x.data))
	x[2] = 5
	dump(x)
	dump(x.flags)
	assert x[2] == 5
	assert x.flags == .noshrink | .nogrow | .nofree
}

// Guards the single element push fast path in `array.push`/`push_noscan`.
// Single element pushes dispatch the common small element sizes (1/2/4/8/16 bytes) to
// `vmemcpy` with a constant size, and fall back to a runtime sized `vmemcpy` otherwise.
// These tests make sure every size copies the right bytes for awkward element types too:
// low alignment size 8/16 structs, structs with padding, and floats - i.e. types where a
// typed integer copy would impose alignment it does not have or read padding through the
// wrong type. They also check that pushing to a slice view clones the backing buffer
// instead of corrupting the parent array.

struct S16 {
	a u64
	b u64
}

struct S3 {
	a u8
	b u8
	c u8
}

struct S24 {
	a u64
	b u64
	c u64
}

// Pair8 is 8 bytes with only 4 byte alignment (no field needs 8 byte alignment).
struct Pair8 {
	a i32
	b i32
}

// Padded8 is 8 bytes and contains padding: a u8 followed by 3 padding bytes, then a u32.
struct Padded8 {
	a u8
	b u32
}

// LowAlign16 is a 16 byte element with only 1 byte alignment (a fixed byte array field).
// This is the case a 16 byte typed (two u64) copy would mishandle on strict alignment targets.
struct LowAlign16 {
mut:
	data [16]u8
}

// Padded16 is 16 bytes and contains padding: a u8 followed by 3 padding bytes, then three
// u32s. It avoids u64 fields so its size is exactly 16 on every ABI (u64 alignment can be 4
// on some 32-bit targets, which would make a u8+u64 struct 12 bytes instead of 16).
struct Padded16 {
	a u8
	b u32
	c u32
	d u32
}

fn test_push_u8() {
	mut a := []u8{cap: 4}
	for i in 0 .. 300 {
		a << u8(i & 0xff)
	}
	assert a.len == 300
	for i in 0 .. 300 {
		assert a[i] == u8(i & 0xff)
	}
}

fn test_push_u16() {
	mut a := []u16{}
	for i in 0 .. 300 {
		a << u16(i * 7)
	}
	for i in 0 .. 300 {
		assert a[i] == u16(i * 7)
	}
}

fn test_push_int() {
	mut a := []int{}
	for i in 0 .. 300 {
		a << i * 12345
	}
	for i in 0 .. 300 {
		assert a[i] == i * 12345
	}
}

fn test_push_i64() {
	mut a := []i64{}
	for i in 0 .. 300 {
		a << i64(i) * 9876543210
	}
	for i in 0 .. 300 {
		assert a[i] == i64(i) * 9876543210
	}
}

fn test_push_f64() {
	mut a := []f64{}
	for i in 0 .. 100 {
		a << f64(i) + 0.5
	}
	for i in 0 .. 100 {
		assert a[i] == f64(i) + 0.5
	}
}

fn test_push_string() {
	// string is a 16 byte element
	mut a := []string{}
	for i in 0 .. 200 {
		a << 'item_${i}'
	}
	for i in 0 .. 200 {
		assert a[i] == 'item_${i}'
	}
}

fn test_push_struct_16() {
	mut a := []S16{}
	for i in 0 .. 200 {
		a << S16{u64(i), u64(i) * 2}
	}
	for i in 0 .. 200 {
		assert a[i].a == u64(i)
		assert a[i].b == u64(i) * 2
	}
}

fn test_push_struct_odd_size() {
	// 3 byte element exercises the vmemcpy fallback path
	mut a := []S3{}
	for i in 0 .. 200 {
		a << S3{u8(i), u8(i + 1), u8(i + 2)}
	}
	for i in 0 .. 200 {
		assert a[i].a == u8(i)
		assert a[i].b == u8(i + 1)
		assert a[i].c == u8(i + 2)
	}
}

fn test_push_struct_large() {
	// 24 byte element exercises the vmemcpy fallback path
	mut a := []S24{}
	for i in 0 .. 200 {
		a << S24{u64(i), u64(i) * 2, u64(i) * 3}
	}
	for i in 0 .. 200 {
		assert a[i].a == u64(i)
		assert a[i].b == u64(i) * 2
		assert a[i].c == u64(i) * 3
	}
}

fn test_push_to_slice_view_clones() {
	mut a := []int{cap: 10}
	for i in 0 .. 5 {
		a << i
	}
	// a real slice view into a's buffer, with spare capacity after it
	mut s := unsafe { a[1..3] }
	// pushing to a slice view must clone first, not overwrite a[3]
	s << 999
	assert a == [0, 1, 2, 3, 4]
	assert s == [1, 2, 999]
}

fn test_push_to_byte_slice_view_clones() {
	mut a := []u8{cap: 10}
	for i in 0 .. 5 {
		a << u8(i)
	}
	mut s := unsafe { a[1..3] }
	s << u8(200)
	assert a == [u8(0), 1, 2, 3, 4]
	assert s == [u8(1), 2, 200]
}

fn test_push_f32() {
	// f32 is a 4 byte element; the copy must not route it through an integer type
	mut a := []f32{}
	for i in 0 .. 100 {
		a << f32(i) + 0.25
	}
	for i in 0 .. 100 {
		assert a[i] == f32(i) + 0.25
	}
}

fn test_push_pair8_low_alignment() {
	assert sizeof(Pair8) == 8
	mut a := []Pair8{}
	for i in 0 .. 200 {
		a << Pair8{i32(i), i32(i * 3)}
	}
	for i in 0 .. 200 {
		assert a[i].a == i32(i)
		assert a[i].b == i32(i * 3)
	}
}

fn test_push_padded8() {
	assert sizeof(Padded8) == 8
	mut a := []Padded8{}
	for i in 0 .. 200 {
		a << Padded8{u8(i), u32(i) * 7}
	}
	for i in 0 .. 200 {
		assert a[i].a == u8(i)
		assert a[i].b == u32(i) * 7
	}
}

fn test_push_low_alignment_16() {
	assert sizeof(LowAlign16) == 16
	mut a := []LowAlign16{}
	for i in 0 .. 200 {
		mut e := LowAlign16{}
		for j in 0 .. 16 {
			e.data[j] = u8(i + j)
		}
		a << e
	}
	for i in 0 .. 200 {
		for j in 0 .. 16 {
			assert a[i].data[j] == u8(i + j)
		}
	}
}

fn test_push_padded16() {
	assert sizeof(Padded16) == 16
	mut a := []Padded16{}
	for i in 0 .. 200 {
		a << Padded16{u8(i), u32(i) * 99, u32(i) * 7, u32(i) * 13}
	}
	for i in 0 .. 200 {
		assert a[i].a == u8(i)
		assert a[i].b == u32(i) * 99
		assert a[i].c == u32(i) * 7
		assert a[i].d == u32(i) * 13
	}
}

fn a() {}

fn test_array_push_keeps_its_receiver_type_with_a_same_named_function() {
	a()
	mut values := []int{cap: 1}
	values << 1
	values << 2
	assert values == [1, 2]
	// Lower only the header length: ordinary shrinking would detach the buffer.
	mut slice := unsafe { values[..] }
	mut header := unsafe { &array(&slice) }
	header.len = 1
	assert slice.flags.has(.is_slice)
	assert slice.cap > slice.len
	slice << 7
	assert slice == [1, 7]
	assert values == [1, 2]
}
