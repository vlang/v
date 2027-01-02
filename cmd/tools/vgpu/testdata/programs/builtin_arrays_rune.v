struct S_ {
mut:
	a []rune
	f [3]rune
}

const gconst = [rune(4), 5]
const gfix = [rune(4), 5, 6]!

fn C.memset(p voidptr, c i32, n uint) voidptr

fn sum_(xs ...rune) int {
	mut n := 0
	for x in xs {
		n += int(x)
	}
	return n
}

fn mod_(mut xs []rune) {
	xs[0] = 42
	xs << 3
}

fn ret_() []rune {
	return [rune(8), 9]
}

fn case0() {
	mut a := [rune(1), 2, 3]
	a << 4
	a << [rune(5), 6]
	a << a
	println(a.len)
	for x in a { println(x) }
}

fn case1() {
	mut a := []rune{len: 5}
	a[2] = 7
	a[4]++
	a[2] += 3
	for i, x in a { println(int(x) + i * 100) }
}

fn case2() {
	a := []rune{cap: 9}
	println(a.len)
	println(a == []rune{})
}

fn case3() {
	mut a := [5]rune{}
	a[1] = 9
	a[4] = 3
	for x in a { println(x) }
	b := a
	a[1] = 1
	println(b[1])
	println(a == b)
}

fn case4() {
	a := [rune(5), 6, 7, 8, 9]
	for x in a[1..3] { println(x) }
	println(a[2..].len)
	println(a[..2][1])
}

fn case5() {
	a := [rune(5), 6, 7, 8, 9]!
	b := a[1..4]
	for x in b { println(x) }
	println(a[3])
}

fn case6() {
	a := [rune(5), 6, 7]!
	println(rune(7) in a)
	println(rune(1) in a)
}

fn case7() {
	mut a := [rune(5), 6, 7]
	a.insert(1, 9)
	a.prepend(3)
	a.delete(0)
	for x in a { println(x) }
}

fn case8() {
	mut a := [rune(5), 6, 7]
	println(a.pop())
	a.delete_last()
	for x in a { println(x) }
}

fn case9() {
	mut a := [rune(5), 6, 7, 1, 2]
	a.sort()
	for x in a { println(x) }
}

fn case10() {
	mut a := [rune(5), 6, 7, 1, 2]
	a.sort(a > b)
	for x in a { println(x) }
}

fn case11() {
	a := [rune(5), 6, 7]
	b := a.map(it + 1)
	for x in b { println(x) }
}

fn case12() {
	a := [rune(5), 6, 7]
	b := a.map(int(it) * 100)
	for x in b { println(x) }
}

fn case13() {
	a := [3, 4, 5]
	b := a.map(rune(it))
	for x in b { println(x) }
}

fn case14() {
	a := [rune(5), 6, 7]
	b := a.filter(it > 5)
	for x in b { println(x) }
	println(a.any(it == 7))
	println(a.all(it > 5))
}

fn case15() {
	a := [rune(5), 6, 7]
	for x in a.reverse() { println(x) }
}

fn case16() {
	mut a := [rune(5), 6, 7]
	a.reverse_in_place()
	for x in a { println(x) }
}

fn case17() {
	a := [rune(5), 6, 7].repeat(2)
	for x in a { println(x) }
}

fn case18() {
	mut a := [rune(5), 6, 7]
	b := a.clone()
	a[0] = 1
	println(b[0])
	println(a == b)
	println(a != b)
}

fn case19() {
	mut a := [rune(5), 6, 7]
	for mut x in a { x = x + 1 }
	for x in a { println(x) }
}

fn case20() {
	mut a := [rune(5), 6, 7]!
	for mut x in a { x++ }
	for x in a { println(x) }
}

fn case21() {
	a := [rune(5), 6]
	b := [...a, rune(8)]
	for x in b { println(x) }
}

fn case22() {
	a := [rune(5), 6]!
	b := [rune(1), ...a, 8]
	for x in b { println(x) }
}

fn case23() {
	m := {
		'a': rune(3)
		'b': 4
	}
	k := m.values()
	println(k.len)
	println(k[0] + k[1])
}

fn case24() {
	mut m := map[string][]rune{}
	m['a'] << 3
	m['a'] << 4
	println(m['a'][1])
	println(m['a'].len)
}

fn case25() {
	mut s := S_{}
	s.a << 3
	s.a << 5
	s.f[1] = 7
	println(s.a[1])
	println(s.f[1])
	b := s
	s.f[1] = 1
	println(b.f[1])
}

fn case26() {
	mut a := [][]rune{}
	a << [rune(1), 2]
	a << [rune(3)]
	a[1] << 9
	a[0][1] = 8
	println(a[1][1])
	println(a[0][1])
}

fn case27() {
	println(sum_(1, 2, 3))
	println(sum_(...[rune(4), 5]))
	println(sum_())
}

fn case28() {
	println(gconst[1])
	println(gconst.len)
	println(gfix[2])
}

fn case29() {
	a := [rune(5), 6, 7]
	x := a[1] or { 9 }
	y := a[5] or { 9 }
	println(x)
	println(y)
}

fn case30() {
	mut a := [rune(5), 6, 7]
	a.clear()
	a << 2
	println(a.len)
	println(a[0])
}

fn case31() {
	mut a := [rune(5), 6, 7]
	a.trim(2)
	println(a.len)
	a.drop(1)
	println(a[0])
}

fn case32() {
	mut a := [rune(5), 6, 7]
	a.delete_many(0, 2)
	println(a[0])
}

fn case33() {
	mut a := [rune(5), 6, 7]
	mod_(mut a)
	println(a[0])
	println(a.len)
}

fn case34() {
	a := ret_()
	println(a[1])
	println(ret_().len)
}

fn case35() {
	mut a := [rune(5), 6, 7]
	a[0], a[1] = a[1], a[0]
	println(a[0])
	println(a[1])
}

fn case36() {
	mut a := [rune(5), 6, 7]
	b := a.sorted(a > b)
	println(b[0])
	println(a[0])
}

fn case37() {
	mut a := [rune(100), 100]
	a[0] = a[0] + a[1]
	a[1] *= 3
	a[1] <<= 1
	println(a[0])
	println(a[1])
}

fn main() {
	case0()
	case1()
	case2()
	case3()
	case4()
	case5()
	case6()
	case7()
	case8()
	case9()
	case10()
	case11()
	case12()
	case13()
	case14()
	case15()
	case16()
	case17()
	case18()
	case19()
	case20()
	case21()
	case22()
	case23()
	case24()
	case25()
	case26()
	case27()
	case28()
	case29()
	case30()
	case31()
	case32()
	case33()
	case34()
	case35()
	case36()
	case37()
}
