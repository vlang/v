struct P {
	x int
	y string = 'd'
	z []int
}

struct B {
mut:
	a int = 4
}

struct E {
	B
mut:
	c int = 5
	d [3]int
}

type Sum = int | string

enum En {
	a
	b
	c
}

fn bump(mut a []int) int {
	a << 1
	return a.len
}

fn spread(p &P) P {
	return P{
		...p
		x: 9
	}
}

fn spread_ref(p &P) &P {
	return &P{
		...*p
		y: 'r'
	}
}

fn show(p P) {
	println('${p.x} ${p.y} ${p.z.len}')
}

fn form_0() {
	x := []int{len: 3}
	for i in x { println(i) }
}

fn form_1() {
	n := 4
	x := []string{len: n, init: 'ab'}
	for i in x { println(i) }
}

fn form_2() {
	x := []string{len: 2}
	for i in x { println('<${i}>') }
}

fn form_3() {
	x := []string{len: 2, cap: 7}
	for i in x { println('<${i}>') }
}

fn form_4() {
	x := []int{len: 3, cap: 4, init: index * 3}
	for i in x { println(i) }
}

fn form_5() {
	x := []int{cap: 4, len: 2, init: index * 3}
	for i in x { println(i) }
}

fn form_6() {
	x := []u8{len: 3, init: `a`}
	for i in x { println(i) }
}

fn form_7() {
	x := []u8{len: 3, init: 7}
	for i in x { println(i) }
}

fn form_8() {
	x := []u8{len: 3, init: u8(index)}
	for i in x { println(i) }
}

fn form_9() {
	x := []u8{len: 3, init: index}
	for i in x { println(i) }
}

fn form_10() {
	x := []u32{len: 3, init: 7}
	for i in x { println(i) }
}

fn form_11() {
	x := []i64{len: 3, init: -7}
	for i in x { println(i) }
}

fn form_12() {
	x := []f64{len: 3, init: 1.5}
	for i in x { println(i) }
}

fn form_13() {
	x := []f64{len: 3, init: 1}
	for i in x { println(i) }
}

fn form_14() {
	x := []bool{len: 3}
	for i in x { println(i) }
}

fn form_15() {
	x := []bool{len: 3, init: true}
	for i in x { println(i) }
}

fn form_16() {
	x := []bool{len: 3, init: index == 1}
	for i in x { println(i) }
}

fn form_17() {
	x := []rune{len: 2, init: `é`}
	for i in x { println(i) }
}

fn form_18() {
	x := []P{len: 2}
	for i in x { show(i) }
}

fn form_19() {
	x := []P{len: 2, init: P{ x: index }}
	for i in x { show(i) }
}

fn form_20() {
	x := [][]int{len: 2}
	println(x[1].len)
}

fn form_21() {
	x := [][]int{len: 2, init: []int{len: index + 3, init: index}}
	for r in x {
		println(r.len)
		for q in r { println(q) }
	}
}

fn form_22() {
	x := []map[string]int{len: 2}
	println(x[1].len)
}

fn form_23() {
	x := []En{len: 2}
	println(x[1] == .a)
}

fn form_24() {
	x := []En{len: 2, init: .b}
	println(x[1] == .b)
}

fn form_25() {
	x := []En{len: 2, init: En.b}
	println(x[1] == .b)
}

fn form_26() {
	mut c := []int{}
	x := []int{len: 3, init: bump(mut c)}
	println(x[2])
}

fn form_27() {
	x := [3]int{init: index * 2}
	println(x[2])
}

fn form_28() {
	x := [3]u8{init: 2}
	println(x[2])
}

fn form_29() {
	x := []int{len: 0, init: 4}
	println(x.len)
}

fn form_30() {
	x := []int{len: 0}
	println(x.len)
}

fn form_31() {
	index := 7
	x := []int{len: 3, init: index}
	println(x[1] + index)
}

fn form_32() {
	index := 7
	x := []int{len: index, init: index}
	println(x[6])
}

fn form_33() {
	x := []int{len: 3, init: 4}
	println(x[1])
}

fn form_34() {
	x := []int{len: 2, init: if index == 0 { 5 } else { 6 }}
	println(x[1])
}

fn form_35() {
	x := unsafe { []&P{len: 2} }
	println(x.len)
}

fn form_36() {
	x := []int{len: u32(2)}
	println(x.len)
}

fn form_37() {
	x := []int{len: i64(2)}
	println(x.len)
}

fn form_38() {
	x := []int{len: u8(2)}
	println(x.len)
}

fn form_39() {
	x := []int{len: 2, cap: u32(2)}
	println(x.len)
}

fn form_40() {
	x := []Sum{len: 2, init: Sum(3)}
	println(x[1] is int)
}

fn form_41() {
	x := []Sum{len: 2, init: 'a'}
	println(x[1] is string)
}

fn form_42() {
	println([]int{len: 3}.len)
}

fn form_43() {
	bumpx := [1, 2]
	println(([]int{len: bumpx.len}).len)
}

fn form_44() {
	mut x := []string{len: 2}
	x[0] = 'z'
	x << 'q'
	for i in x { println('<${i}>') }
}

fn form_45() {
	p := P{ x: 1, y: 'k', z: [1] }
	show(P{ ...p })
	show(P{ ...p, x: 2 })
	show(P{ ...p, y: 'm', z: [] })
	show(p)
}

fn form_46() {
	p := &P{ x: 1, y: 'k', z: [1] }
	show(P{ ...*p, x: 3 })
}

fn form_47() {
	mut p := P{
		...P{ x: 7 }
		y: 'nl'
	}
	show(p)
}

fn form_48() {
	e := E{ a: 8, c: 9 }
	mut f := E{ ...e, a: 1 }
	println('${e.a} ${e.c} ${f.a} ${f.c}')
}

fn form_49() {
	n := 300
	x := []u8{len: 2, init: n + index}
	println(x[1])
}

fn form_50() {
	n := -1
	x := []u32{len: 2, init: n}
	println(x[1])
}

fn form_51() {
	n := u8(3)
	x := []int{len: 2, init: n}
	println(x[1])
}

fn form_52() {
	n := i64(3)
	x := []int{len: 2, init: n}
	println(x[1])
}

fn form_53() {
	mut x := f64(1)
	x = 3
	println(x)
}

fn form_54() {
	x := f64(1)
	println(x * -3)
}

fn form_55() {
	x := [1.5, 2, -3]
	println(x[1] + x[2])
}

fn form_56() {
	println(0b1011 + 0b1)
}

fn form_57() {
	println(u8(0b1111_0000))
}

fn form_58() {
	println(5e-324 > 0)
}

fn form_59() {
	println(f32(0.1))
}

fn form_60() {
	println(-0.5)
}

fn form_61() {
	println(0.57721566490153286060651209008240243104215933593992)
}

fn main() {
	form_0()
	form_1()
	form_2()
	form_3()
	form_4()
	form_5()
	form_6()
	form_7()
	form_8()
	form_9()
	form_10()
	form_11()
	form_12()
	form_13()
	form_14()
	form_15()
	form_16()
	form_17()
	form_18()
	form_19()
	form_20()
	form_21()
	form_22()
	form_23()
	form_24()
	form_25()
	form_26()
	form_27()
	form_28()
	form_29()
	form_30()
	form_31()
	form_32()
	form_33()
	form_34()
	form_35()
	form_36()
	form_37()
	form_38()
	form_39()
	form_40()
	form_41()
	form_42()
	form_43()
	form_44()
	form_45()
	form_46()
	form_47()
	form_48()
	form_49()
	form_50()
	form_51()
	form_52()
	form_53()
	form_54()
	form_55()
	form_56()
	form_57()
	form_58()
	form_59()
	form_60()
	form_61()
}
