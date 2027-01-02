import v.tests.testdata.mut_scalar_param

type Name = string

type Num = int

fn grow(mut a Name, b Name) bool {
	a = a + b
	return a == b
}

fn add(mut a Num, b Num) Num {
	a = a + b
	return a
}

fn grow_generic[T](mut a T, b T) T {
	a = a + b
	return a
}

fn test_mut_string_alias_param_infix() {
	mut n := Name('a')
	assert grow(mut n, Name('b')) == false
	assert n == Name('ab')
	mut m := Name('ab')
	assert grow(mut m, Name('b')) == false
	assert m == Name('abb')
}

fn test_mut_int_alias_param_infix() {
	mut n := Num(1)
	assert add(mut n, Num(2)) == Num(3)
	assert n == Num(3)
}

fn test_mut_generic_scalar_param_infix() {
	mut n := 1
	assert grow_generic[int](mut n, 2) == 3
	assert n == 3

	mut s := 'a'
	assert grow_generic[string](mut s, 'b') == 'ab'
	assert s == 'ab'

	mut name := Name('a')
	assert grow_generic[Name](mut name, Name('b')) == Name('ab')
	assert name == Name('ab')
}

type Small = u8
type Size = uint
type Real = f64
type Letter = rune
type Flag = bool
type Wide = u128
type Level = Color

enum Color {
	red
	green
	blue
}

type Tagged = int

fn (a Tagged) + (b Tagged) Tagged {
	return Tagged(int(a) * 10 + int(b))
}

fn sum_num(mut a Num, b Num) Num {
	return a + b
}

fn sum_name(mut a Name, b Name) Name {
	return a + b
}

fn sum[T](mut a T, b T) T {
	return a + b
}

fn test_returned_infix() {
	mut n := Num(1)
	assert sum_num(mut n, Num(2)) == Num(3)
	mut s := Name('a')
	assert sum_name(mut s, Name('b')) == Name('ab')
	mut i := 1
	assert sum(mut i, 2) == 3
	mut t := 'a'
	assert sum(mut t, 'b') == 'ab'
	assert n == Num(1) && s == Name('a') && i == 1 && t == 'a'
}

fn double_num(mut a Num) Num {
	b := a + a
	a = a + Num(1)
	a = a + a
	return b
}

fn double_name(mut a Name) Name {
	b := a + a
	a = a + a
	a = a + 'z'
	return b
}

fn test_declared_and_assigned_infix() {
	mut n := Num(3)
	assert double_num(mut n) == Num(6)
	assert n == Num(8)
	mut s := Name('a')
	assert double_name(mut s) == Name('aa')
	assert s == Name('aaz')
}

fn text_num(mut a Num, b Num) []string {
	return ['${a + b}', '${b + a}', '${a - b}', '${a}', '${-a}', '${~a}', (a * b).str()]
}

fn text_name(mut a Name, b Name) []string {
	return ['${a + b}', '${b + a}', '${a + a}', '${a + 'z'}', '${'z' + a}', '${a}', '${a + b + a}']
}

fn text[T](mut a T, b T) []string {
	return ['${a + b}', '${b + a}', '${a + a}']
}

fn test_interpolated_infix() {
	mut n := Num(5)
	assert text_num(mut n, Num(2)) == ['7', '7', '3', '5', '-5', '-6', '10']
	mut s := Name('a')
	assert text_name(mut s, Name('b')) == ['ab', 'ba', 'aa', 'az', 'za', 'a', 'aba']
	mut i := 5
	assert text(mut i, 2) == ['7', '7', '10']
	mut t := 'a'
	assert text(mut t, 'b') == ['ab', 'ba', 'aa']
}

fn int_ops(mut a Num, b Num) []int {
	return [int(a + b), int(a - b), int(a * b), int(a / b), int(a % b), int(a & b), int(a | b),
		int(a ^ b), int(a << b), int(a >> b), int(a >>> b), int(a ** b)]
}

fn int_ops_reversed(mut a Num, b Num) []int {
	return [int(b + a), int(b - a), int(b * a), int(b / a), int(b % a), int(b & a), int(b | a),
		int(b ^ a), int(b << a), int(b >> a), int(b >>> a), int(b ** a)]
}

fn generic_int_ops[T](mut a T, b T) []T {
	return [a + b, b + a, a - b, b - a, a * b, b * a, a / b, b / a, a % b, b % a, a & b, b & a,
		a | b, b | a, a ^ b, b ^ a, a << b, b << a, a >> b, b >> a, a ** b, b ** a]
}

fn test_integer_operators() {
	mut n := Num(7)
	assert int_ops(mut n, Num(2)) == [9, 5, 14, 3, 1, 2, 7, 5, 28, 1, 1, 49]
	assert int_ops_reversed(mut n, Num(2)) == [9, -5, 14, 0, 2, 2, 7, 5, 256, 0, 0, 128]
	assert n == Num(7)
	mut i := 7
	assert generic_int_ops(mut i, 2) == [9, 9, 5, -5, 14, 14, 3, 0, 1, 2, 2, 2, 7, 7, 5, 5, 28,
		256, 1, 0, 49, 128]
	mut u := u64(7)
	assert generic_int_ops(mut u, u64(2)) == [u64(9), 9, 5, u64(-5), 14, 14, 3, 0, 1, 2, 2, 2,
		7, 7, 5, 5, 28, 256, 1, 0, 49, 128]
}

fn compare_num(mut a Num, b Num) []bool {
	return [a == b, a != b, a < b, a <= b, a > b, a >= b, b == a, b != a, b < a, b <= a, b > a,
		b >= a]
}

fn compare_name(mut a Name, b Name) []bool {
	return [a == b, a != b, a < b, a <= b, a > b, a >= b, b == a, b != a, b < a, b <= a, b > a,
		b >= a]
}

fn compare[T](mut a T, b T) []bool {
	return [a == b, a != b, a < b, a <= b, a > b, a >= b, b == a, b != a, b < a, b <= a, b > a,
		b >= a]
}

const less = [false, true, true, true, false, false, false, true, false, false, true, true]
const equal = [true, false, false, true, false, true, true, false, false, true, false, true]

fn test_comparison_operators() {
	mut n := Num(1)
	assert compare_num(mut n, Num(2)) == less
	assert compare_num(mut n, Num(1)) == equal
	mut s := Name('a')
	assert compare_name(mut s, Name('b')) == less
	assert compare_name(mut s, Name('a')) == equal
	mut i := 1
	assert compare(mut i, 2) == less
	assert compare(mut i, 1) == equal
	mut t := 'a'
	assert compare(mut t, 'b') == less
	assert compare(mut t, 'a') == equal
	mut f := 1.5
	assert compare(mut f, 2.5) == less
	assert compare(mut f, 1.5) == equal
	mut size := Size(1)
	assert compare(mut size, Size(2)) == less
	assert compare(mut size, Size(1)) == equal
	mut letter := Letter(`a`)
	assert compare(mut letter, Letter(`b`)) == less
	assert compare(mut letter, Letter(`a`)) == equal
}

fn small_ops(mut a Small, b Small) []bool {
	return [a + b == 5, b + a == 5, a + b == Small(5), a - b == 247, b - a == 9, a * b == 242,
		a << 1 == 252, a / b == 36, a == 254, 254 == a]
}

fn small_step(mut a Small, b Small) Small {
	a = a + b
	return a * a
}

fn test_small_integer_wraps() {
	mut n := Small(254)
	assert small_ops(mut n, Small(7)).all(it)
	assert small_step(mut n, Small(7)) == Small(25)
	assert n == Small(5)
	mut i := i8(100)
	assert sum(mut i, i8(100)) == i8(-56)
}

fn real_ops(mut a Real, b Real) []f64 {
	return [f64(a + b), f64(b + a), f64(a - b), f64(b - a), f64(a * b), f64(a / b), f64(b / a),
		f64(a ** b), f64(a * 2.0)]
}

fn size_ops(mut a Size, b Size) []bool {
	return [a == b, a == 9, a + b == 18, a / b == 1, a % 2 == 1, a << 1 == 18]
}

fn letter_ops(mut a Letter, b Letter) []bool {
	return [a == `a`, `a` == a, a + 1 == b, a < b, b > a]
}

fn flag_ops(mut a Flag, b Flag) []bool {
	return [a && b, b && a, a || b, b || a, !a, a == b, a != b, a == true]
}

fn level_ops(mut a Level, b Level) []bool {
	return [a == b, a == .red, a != Color.green, a in [.red, .blue], b == a]
}

fn wide_ops(mut a Wide, b Wide) Wide {
	a = a * b + a
	return a - b
}

fn test_other_scalar_types() {
	mut f := Real(4.0)
	assert real_ops(mut f, Real(2.0)) == [6.0, 6.0, 2.0, -2.0, 8.0, 2.0, 0.5, 16.0, 8.0]
	mut size := Size(9)
	assert size_ops(mut size, Size(9)).all(it)
	mut plain_size := uint(9)
	assert sum(mut plain_size, uint(2)) == uint(11)
	mut letter := Letter(`a`)
	assert letter_ops(mut letter, Letter(`b`)).all(it)
	mut flag := Flag(true)
	assert flag_ops(mut flag, Flag(false)) == [false, false, true, true, false, false, true, true]
	mut level := Level(Color.red)
	assert level_ops(mut level, Level(Color.blue)) == [false, true, true, true, false]
	mut wide := Wide(3)
	assert wide_ops(mut wide, Wide(4)) == Wide(11)
	assert wide == Wide(15)
	mut plain_wide := u128(3)
	assert sum(mut plain_wide, u128(4)) == u128(7)
}

fn test_imported_generic_function() {
	mut i := 1
	assert mut_scalar_param.combine(mut i, 2) == 5
	assert i == 3
	assert mut_scalar_param.same(mut i, 3)
	mut s := Name('a')
	assert mut_scalar_param.combine(mut s, Name('b')) == Name('bab')
	assert s == Name('ab')
	assert mut_scalar_param.same(mut s, Name('ab'))
	assert !mut_scalar_param.same(mut s, Name('b'))
}

fn tagged_ops(mut a Tagged, b Tagged) []int {
	return [int(a + b), int(b + a)]
}

fn test_alias_operator_method() {
	mut n := Tagged(1)
	assert tagged_ops(mut n, Tagged(2)) == [12, 21]
}

fn (mut n Num) grow() {
	n = n + 1
	n += 2
	n++
}

fn grow_twice(mut a Num) {
	a.grow()
	a = a * 2
	add(mut a, a)
}

fn to_text(s string) string {
	return s
}

fn name_as_string(mut a Name) string {
	mut values := map[string]string{}
	values[a] = a
	chosen := if a.len > 0 { a } else { Name('empty') }
	return to_text(a) + values['ab'] + chosen
}

fn test_value_uses() {
	mut n := Num(1)
	n.grow()
	assert n == Num(5)
	grow_twice(mut n)
	assert n == Num(36)
	mut s := Name('ab')
	assert name_as_string(mut s) == 'ababab'
}

fn shadowed(mut a Num) int {
	mut total := 0
	for v in [1, 2] {
		total += v + a
	}
	read := fn [a] (b Num) int {
		return int(a + b)
	}
	mut change := fn [mut a] () int {
		a = a + 1
		return int(a)
	}
	a = a + 10
	return total * 10000 + read(Num(1)) * 100 + change()
}

fn test_closures() {
	mut n := Num(5)
	assert shadowed(mut n) == 130606
	assert n == Num(15)
	mut add_twice := fn (mut a Num, b Num) Num {
		a = a + b
		return a + b
	}
	assert add_twice(mut n, Num(1)) == Num(17)
	assert n == Num(16)
}

struct Point {
mut:
	x int
	y int
}

fn (a Point) + (b Point) Point {
	return Point{a.x + b.x, a.y + b.y}
}

fn pointer_params(mut p Point, mut slot &int, value &int) int {
	p = p + Point{1, 1}
	unsafe {
		*slot = *slot + *value
	}
	return *slot * 2
}

fn generic_struct[T](mut a T, b T) bool {
	a = a + b
	return a == b
}

fn same_pointer[T](mut a T, b T) bool {
	return a == b
}

fn test_pointers_and_structs_are_unchanged() {
	mut p := Point{1, 2}
	mut count := 3
	step := 4
	mut slot := &count
	assert pointer_params(mut p, mut slot, &step) == 14
	assert count == 7
	assert p == Point{2, 3}
	assert !generic_struct(mut p, Point{1, 1})
	assert p == Point{3, 4}
	mut first := 1
	mut second := 1
	mut ref := &first
	assert same_pointer[&int](mut ref, &first)
	assert !same_pointer[&int](mut ref, &second)
}

fn test_for_mut_string_binding() {
	mut names := [Name('a'), Name('b')]
	for mut name in names {
		name = name + name
		assert '${name + name}' == to_text(name) + to_text(name)
		assert name < Name('c')
	}
	assert names == [Name('aa'), Name('bb')]
}

type Label = Name

fn (mut n Num) shown() string {
	return n.str()
}

fn (mut n Num) next() int {
	n = n + 1
	return int(n)
}

fn strings(mut n Num, mut f Real, mut b Flag, mut r Letter, mut y Small, mut s Name) []string {
	matched := match n.str() {
		'7' { 'seven' }
		else { 'other' }
	}

	return [n.str(), f.str(), b.str(), r.str(), y.str(), s.str(), n.shown(), matched, (n + 1).str()]
}

fn generic_str[T](mut a T) string {
	return a.str()
}

fn test_str_method() {
	mut n := Num(7)
	mut f := Real(1.5)
	mut b := Flag(true)
	mut r := Letter(`x`)
	mut y := Small(3)
	mut s := Name('ab')
	assert strings(mut n, mut f, mut b, mut r, mut y, mut s) == ['7', '1.5', 'true', 'x', '3',
		'ab', '7', 'seven', '8']
	mut i := 7
	assert generic_str(mut i) == '7'
	mut wide := i64(-9)
	assert generic_str(mut wide) == '-9'
	mut text := 'q'
	assert generic_str(mut text) == 'q'
	mut flag := true
	assert generic_str(mut flag) == 'true'
	mut real := 1.5
	assert generic_str(mut real) == '1.5'
	mut letter := `x`
	assert generic_str(mut letter) == 'x'
	mut small := u8(3)
	assert generic_str(mut small) == '3'
	mut color := Color.blue
	assert generic_str(mut color) == 'blue'
}

fn multi_declaration(mut a Name, mut n Num, mut m Num) string {
	b, c := a, 1
	d, e := n, m
	_, g := n, a
	return b + c.str() + d.str() + e.str() + g
}

fn swap_values[T](mut a T, mut b T) T {
	a, b = b, a
	c, d := a, b
	return c + d
}

fn test_multi_declaration() {
	mut s := Name('x')
	mut n := Num(7)
	mut m := Num(8)
	assert multi_declaration(mut s, mut n, mut m) == 'x178x'
	mut left := 'l'
	mut right := 'r'
	assert swap_values(mut left, mut right) == 'rl'
	assert left == 'r' && right == 'l'
	mut names := ['a', 'b']
	mut joined := ''
	for mut name in names {
		copied, index := name, 1
		second, third := 2, name
		name += 'z'
		joined += copied + index.str() + second.str() + third
	}
	assert joined == 'a12ab12b'
	assert names == ['az', 'bz']
	mut numbers := [1, 2]
	for mut number in numbers {
		first, second := number, number
		number += first + second
	}
	assert numbers == [3, 6]
}

fn parenthesized(mut a Name, b Name, mut n Num) []string {
	x := n
	y := a
	return [(a == b).str(), (a < b).str(), a + a, y + b, (x + 1).str(), (n * n).str(), (-n).str()]
}

fn parenthesized_generic[T](mut a T) T {
	x := a
	y := a + a
	a = a + x
	return y
}

fn test_parenthesized_operands() {
	mut s := Name('x')
	mut n := Num(3)
	assert parenthesized(mut s, Name('y'), mut n) == ['false', 'true', 'xx', 'xy', '4', '9', '-3']
	mut i := 2
	assert parenthesized_generic(mut i) == 4
	assert i == 4
	mut t := 'q'
	assert parenthesized_generic(mut t) == 'qq'
	assert t == 'qq'
}

fn compound(mut n Num, mut s Name, mut l Label) {
	n += 2
	n *= 3
	n -= 1
	n /= 2
	n %= 5
	n <<= 3
	n >>= 1
	n |= 1
	n &= 0xf
	n ^= 2
	n >>>= 1
	s += 'b'
	s += s
	l += 'd'
	l += l
	l = l + l
}

fn test_compound_assignment() {
	mut n := Num(1)
	mut s := Name('a')
	mut l := Label('c')
	compound(mut n, mut s, mut l)
	mut plain := 1
	plain += 2
	plain *= 3
	plain -= 1
	plain /= 2
	plain %= 5
	plain <<= 3
	plain >>= 1
	plain |= 1
	plain &= 0xf
	plain ^= 2
	plain >>>= 1
	assert int(n) == plain
	assert s == 'abab'
	assert l == 'cdcdcdcd'
}

@[flag]
enum Access {
	read
	write
	run
}

fn flag_enum(mut a Access) bool {
	a.set(.write)
	a.clear(.read)
	a |= .run
	a.toggle(.write)
	return a.has(.run) && a == .run
}

fn test_flag_enum_methods() {
	mut a := Access.read
	assert flag_enum(mut a)
	assert a == .run
}

fn string_reads(mut a Name, mut n Num) []string {
	first := a[0]
	range := match n {
		0...9 { 'digit' }
		else { 'number' }
	}

	return [first.str(), a[0].str(), a[..1], a[n - 6..], a.to_upper(), a.len.str(), range,
		sizeof(a).str()]
}

fn test_string_index_and_match_range() {
	mut s := Name('abc')
	mut n := Num(7)
	assert string_reads(mut s, mut n) == ['97', '97', 'a', 'bc', 'ABC', '3', 'digit',
		sizeof(string).str()]
}

fn method_value(mut n Num) int {
	next := n.next
	return next() + int(n)
}

fn test_method_value_keeps_the_receiver() {
	mut n := Num(1)
	assert method_value(mut n) == 4
	assert n == Num(2)
}

fn immutable_capture(mut a Name, mut n Num) fn () string {
	captured := fn [a, n] () string {
		return a + n.str()
	}
	a = a + 'z'
	n = n + 1
	return captured
}

fn test_closure_keeps_the_value() {
	mut s := Name('a')
	mut n := Num(1)
	captured := immutable_capture(mut s, mut n)
	assert captured() == 'a1'
	assert s == Name('az') && n == Num(2)
}

type Parity = int

fn (a Parity) == (b Parity) bool {
	return int(a) % 2 == int(b) % 2
}

fn same_parity(mut a Parity, b Parity) bool {
	return a == b && b == a && !(a != b)
}

fn test_alias_equality_method() {
	mut n := Parity(1)
	assert same_parity(mut n, Parity(3))
	assert !same_parity(mut n, Parity(2))
}
