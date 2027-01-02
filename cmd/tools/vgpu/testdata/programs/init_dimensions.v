type Id = u32

const size = 4

const big = size * 2

const total = big + 1

struct V {
mut:
	by_fn map[int][]Id
	buf   [size]u8
	wide  [big]i64
}

struct P {
	x int = 3
}

enum Color {
	red
	green
}

fn show(a []int) {
	println(a.len)
	for x in a {
		println(x)
	}
}

fn sum(a [4]int) int {
	return a[0] + a[3]
}

fn opt(n int) ?int {
	if n > 2 {
		return none
	}
	return n
}

fn side(n int) int {
	println(n)
	return n
}

fn form_0() {
	v := V{}
	x := v.by_fn[3] or { []Id{} }
	println(x.len)
}

fn form_1() {
	mut v := V{}
	v.by_fn[3] = [Id(4)]
	println(v.by_fn[3][0])
}

fn form_2() {
	mut a := []Id{}
	b := [u32(1)]
	a = b
	println(a.len)
}

fn form_3() {
	mut a := [u32(5)]
	b := [Id(1)]
	a = b
	println(a[0])
}

fn form_4() {
	x := [size]u8{}
	println(x.len)
}

fn form_5() {
	x := [big]u8{}
	println(x.len)
}

fn form_6() {
	x := [total]u8{}
	println(x.len)
}

fn form_7() {
	x := [size * 2]u8{}
	println(x.len)
}

fn form_8() {
	x := [2 * 3]u8{}
	println(x.len)
}

fn form_9() {
	x := [size + 1]int{}
	println(x.len)
}

fn form_10() {
	x := [64 * 1024]u8{}
	println(x.len)
}

fn form_11() {
	x := [(1 + 2) * 2]u8{}
	println(x.len)
}

fn form_12() {
	x := [0x10]u8{}
	println(x.len)
}

fn form_13() {
	mut x := [65]i64{}
	x[64] = -5
	println(x[64])
	println(x[0])
}

fn form_14() {
	mut x := [5]u16{}
	x[4] = 7
	println(x[4])
	println(x.len)
}

fn form_15() {
	mut x := [5]i16{}
	x[4] = -7
	println(x[4])
	println(x.len)
}

fn form_16() {
	mut x := [5]i8{}
	x[4] = -7
	println(x[4])
}

fn form_17() {
	mut x := [5]i32{}
	x[4] = -7
	println(x[4])
}

fn form_18() {
	mut x := [5]f64{}
	x[4] = 1.5
	println(x[4])
}

fn form_19() {
	mut x := [5]f32{}
	x[4] = 1.5
	println(x[4])
}

fn form_20() {
	mut x := [5]bool{}
	x[4] = true
	println(x[4])
}

fn form_21() {
	mut x := [5]string{}
	x[4] = 'a'
	println(x[4])
	println(x[1].len)
}

fn form_22() {
	mut x := [5]rune{}
	x[4] = `a`
	println(x[4])
}

fn form_23() {
	mut x := [5]Id{}
	x[4] = 3
	println(x[4])
}

fn form_24() {
	mut x := [5]Color{}
	x[4] = .green
	println(x[4] == .green)
}

fn form_25() {
	mut x := [5]P{}
	println(x[4].x)
}

fn form_26() {
	mut x := [2][3]int{}
	x[1][2] = 4
	println(x[1][2])
}

fn form_27() {
	mut x := [5][]int{}
	x[4] << 4
	println(x[4].len)
}

fn form_28() {
	mut x := unsafe { [2]&P{} }
	println(x.len)
}

fn form_29() {
	mut x := unsafe { [5]voidptr{} }
	println(x[4] == unsafe { nil })
}

fn form_30() {
	x := []&P{}
	println(x.len)
}

fn form_31() {
	x := []voidptr{}
	println(x.len)
}

fn form_32() {
	x := []&char{}
	println(x.len)
}

fn form_33() {
	x := []rune{}
	println(x.len)
}

fn form_34() {
	x := []i16{}
	println(x.len)
}

fn form_35() {
	x := [][][]int{}
	println(x.len)
}

fn form_36() {
	x := [][3]int{}
	println(x.len)
}

fn form_37() {
	x := []map[string]int{}
	println(x.len)
}

fn form_38() {
	x := []map[string][]int{}
	println(x.len)
}

fn form_39() {
	x := []chan int{}
	println(x.len)
}

fn form_40() {
	x := [1, 2, 3]!
	println(x.len)
	println(x[2])
}

fn form_41() {
	x := [i64(1), 2, 3]!
	println(x[2])
}

fn form_42() {
	x := [u8(1), 2, 3]!
	println(x[2])
}

fn form_43() {
	x := [u16(1), 2, 3]!
	println(x[2])
}

fn form_44() {
	x := [1.5, 2, 3]!
	println(x[2])
}

fn form_45() {
	x := ['a', 'b']!
	println(x[1])
}

fn form_46() {
	x := [true, false]!
	println(x[0])
}

fn form_47() {
	x := [Id(1), 2]!
	println(x[1])
}

fn form_48() {
	x := [Color.red, .green]!
	println(x[1] == .green)
}

fn form_49() {
	x := [P{}, P{ x: 1 }]!
	println(x[1].x)
}

fn form_50() {
	x := [&P{}, &P{ x: 1 }]!
	println(x[1].x)
}

fn form_51() {
	x := [[1], [2, 3]]!
	println(x[1].len)
}

fn form_52() {
	x := [`a`, `b`]!
	println(x[1])
}

fn form_53() {
	x := [1, 2, 3, 4]!
	println(sum(x))
}

fn form_54() {
	println(sum([1, 2, 3, 4]!))
}

fn form_55() {
	println(sum([4]int{init: 2}))
}

fn form_56() {
	d := i64(5)
	x := [d, d, 3]!
	println(x[2])
}

fn form_57() {
	d := i64(5)
	x := [d, d]!
	println(x[1])
}

fn form_58() {
	for y in [1, 2, 3]! {
		println(y)
	}
}

fn form_59() {
	for i, y in [i64(1), 2, 3]! {
		println(y + i)
	}
}

fn form_60() {
	v := V{}
	println(v.buf.len)
	println(v.wide.len)
}

fn form_61() {
	mut v := V{}
	v.buf[1] = 3
	v.wide[7] = -3
	println(v.buf[1])
	println(v.wide[7])
}

fn form_62() {
	x := [1.5, 2]
	println(x[1])
}

fn form_63() {
	x := [1, u8(2)]
	println(x[1])
}

fn form_64() {
	x := [1, `a`]
	println(x[1])
}

fn form_65() {
	x := [`a`, 1]
	println(x[1])
}

fn form_66() {
	x := [[]int{}, [1]]
	println(x[1].len)
}

fn form_67() {
	x := [[1, 2], [3]]
	println(x[0][1])
}

fn form_68() {
	x := [[[1]], [[2], [3]]]
	println(x[1][1][0])
}

fn form_69() {
	x := [P{}, P{ x: 2 }]
	println(x[1].x)
}

fn form_70() {
	x := [&P{}, &P{ x: 2 }]
	println(x[1].x)
}

fn form_71() {
	x := [1 + 2, 3 * 4]
	println(x[1])
}

fn form_72() {
	x := [-1, 2]
	println(x[0])
}

fn form_73() {
	x := [1, -2]
	println(x[1])
}

fn form_74() {
	x := [1, -2]
	println(x[0])
}

fn form_75() {
	x := [1, 2]
	println(x.len)
}

fn form_76() {
	show([])
}

fn form_77() {
	show([1, 2])
}

fn form_78() {
	show([
		1
		2
	])
}

fn form_79() {
	show([1, 2, 3][1..])
}

fn form_80() {
	mut x := [1, 2]
	x = []
	println(x.len)
}

fn form_81() {
	x := [1, 2, 3]
	println(x.len)
}

fn form_82() {
	x := [i32(1), i64(2)]
	println(x[1])
}

fn form_83() {
	x := [i64(1), i32(2)]
	println(x[1])
}

fn form_84() {
	x := [f32(1.5), 2.5]
	println(x[1])
}

fn form_85() {
	x := [if size > 2 { 1 } else { 2 }, 5]
	println(x[0])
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
	form_62()
	form_63()
	form_64()
	form_65()
	form_66()
	form_67()
	form_68()
	form_69()
	form_70()
	form_71()
	form_72()
	form_73()
	form_74()
	form_75()
	form_76()
	form_77()
	form_78()
	form_79()
	form_80()
	form_81()
	form_82()
	form_83()
	form_84()
	form_85()
}
