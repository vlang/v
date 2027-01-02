struct Box {
mut:
	items []int
}

fn (mut b Box) cut(n int) { b.items.trim(n) }

fn cut(mut a []int, n int) { a.trim(n) }

fn show(a []int) {
	println('${a.len}:')
	for x in a { println(x) }
}

fn form_0() {
	mut a := [1, 2, 3]
	a.trim(1)
	show(a)
}

fn form_1() {
	mut a := [1, 2, 3]
	a.trim(3)
	show(a)
}

fn form_2() {
	mut a := [1, 2, 3]
	a.trim(5)
	show(a)
}

fn form_3() {
	mut a := [1, 2, 3]
	a.trim(0)
	show(a)
	a << 7
	show(a)
}

fn form_4() {
	mut a := ['a', 'b']
	n := 1
	a.trim(n)
	println(a.join(' '))
}

fn form_5() {
	mut a := [1, 2, 3]
	b := a
	a.trim(1)
	show(a)
	show(b)
}

fn form_6() {
	mut a := [1, 2, 3]
	a << 4
	b := a.clone()
	a.trim(1)
	show(a)
	show(b)
}

fn form_7() {
	mut a := [1, 2, 3]
	a.trim(u8(1))
	show(a)
}

fn form_8() {
	mut b := Box{ items: [1, 2, 3] }
	b.items.trim(2)
	show(b.items)
}

fn form_9() {
	mut b := Box{ items: [1, 2, 3] }
	b.items.trim(b.items.len - 1)
	show(b.items)
}

fn form_10() {
	mut b := Box{ items: [1, 2, 3] }
	defer { show(b.items) }
	defer { b.items.trim(1) }
	println(b.items.len)
}

fn form_11() {
	mut b := [Box{ items: [1, 2, 3] }]
	b[0].items.trim(2)
	show(b[0].items)
}

fn form_12() {
	mut b := [[1, 2, 3], [4, 5]]
	b[1].trim(1)
	show(b[1])
}

fn form_13() {
	mut m := {
		'a': [1, 2, 3]
	}
	m['a'].trim(1)
	show(m['a'])
}

fn form_14() {
	mut b := Box{ items: [1, 2, 3] }
	b.cut(1)
	show(b.items)
}

fn form_15() {
	mut a := [1, 2, 3]
	cut(mut a, 1)
	show(a)
}

fn form_16() {
	mut a := [1, 2, 3]
	a.grow_cap(10)
	show(a)
}

fn form_17() {
	mut a := [1, 2, 3]
	unsafe { a.grow_len(2) }
	println(a.len)
}

fn form_18() {
	mut a := [1, 2, 3]
	unsafe { a.grow_len(2) }
	show(a)
}

fn form_19() {
	mut a := ['a']
	unsafe { a.grow_len(2) }
	println(a.len)
	a[1] = 'x'
	a[2] = 'y'
	println(a.join(' '))
}

fn form_20() {
	mut a := []int{cap: 10}
	unsafe { a.grow_len(2) }
	a[0] = 3
	a[1] = 4
	show(a)
}

fn form_21() {
	mut a := [1, 2, 3]
	unsafe { a.grow_len(0) }
	show(a)
}

fn form_22() {
	mut b := Box{ items: [1, 2, 3] }
	unsafe { b.items.grow_len(2) }
	b.items[4] = 8
	println(b.items[4])
}

fn form_23() {
	mut b := Box{ items: [1, 2, 3] }
	unsafe { b.items.grow_cap(2) }
	show(b.items)
}

fn form_24() {
	mut a := [1, 2, 3]
	a.drop(1)
	show(a)
}

fn form_25() {
	mut a := [1, 2, 3]
	a.drop(5)
	show(a)
}

fn form_26() {
	mut a := [1, 2, 3]
	a.drop(0)
	show(a)
}

fn form_27() {
	mut a := [1, 2, 3]
	a.drop(-1)
	show(a)
}

fn form_28() {
	mut b := Box{ items: [1, 2, 3] }
	b.items.drop(2)
	show(b.items)
}

fn form_29() {
	mut a := [1, 2, 3, 4, 5]
	a.delete_many(1, 2)
	show(a)
}

fn form_30() {
	mut a := [1, 2, 3, 4, 5]
	a.delete_many(1, 0)
	show(a)
}

fn form_31() {
	mut b := Box{ items: [1, 2, 3] }
	b.items.delete_many(0, 2)
	show(b.items)
}

fn form_32() {
	mut a := [1, 2, 3]
	a.insert(1, [7, 8])
	show(a)
}

fn form_33() {
	mut a := [1, 2, 3]
	a.prepend([7, 8])
	show(a)
}

fn form_34() {
	s := 'abcdef'
	println(s#[1..3])
}

fn form_35() {
	s := 'abcdef'
	println(s#[-2..])
}

fn form_36() {
	s := 'abcdef'
	println(s#[..-2])
}

fn form_37() {
	s := 'abcdef'
	println(s#[-20..20])
}

fn form_38() {
	s := 'abcdef'
	println(s#[4..2] == '')
}

fn form_39() {
	s := 'abcdef'
	println(s#[-4..-2])
}

fn form_40() {
	s := 'abcdef'
	println(s#[..])
}

fn form_41() {
	s := 'abcdef'
	println(s#[9..].len)
}

fn form_42() {
	s := 'abcdef'
	x := -2
	println(s#[x..].len)
}

fn form_43() {
	a := [1, 2, 3, 4]
	show(a#[1..3])
}

fn form_44() {
	a := [1, 2, 3, 4]
	show(a#[-2..])
}

fn form_45() {
	a := [1, 2, 3, 4]
	show(a#[..-1])
}

fn form_46() {
	a := [1, 2, 3, 4]
	show(a#[-9..9])
}

fn form_47() {
	a := [1, 2, 3, 4]
	show(a#[3..1])
}

fn form_48() {
	a := [1, 2, 3, 4]
	println(a#[-3..-1].len)
}

fn form_49() {
	mut r := []string{}
	s := 'hello'
	r << s#[1..3]
	println(r[0])
}

fn form_50() {
	println('hello'#[1..3].len)
}

fn form_51() {
	mut a := [1, 2, 3]
	a.trim(i32(1))
	show(a)
}

fn form_52() {
	mut a := [1, 2, 3]
	a.trim(`a`)
	show(a)
}

fn form_53() {
	mut a := [Box{ items: [1] }, Box{}]
	a.trim(1)
	show(a[0].items)
}

fn form_54() {
	mut a := [Box{ items: [1] }]
	unsafe { a.grow_len(1) }
	println(a[1].items.len)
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
}
