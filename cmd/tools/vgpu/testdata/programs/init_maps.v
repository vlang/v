struct P {
	x int = 3
	s string
}

struct H {
	m map[string]int
	n map[int]string = {
		1: 'one'
	}
	p P
}

enum Color {
	red
	green
}

type Alias = int

const cm = {
	'a': 1
	'b': 2
}

const cs = {
	1: 'x'
	2: 'y'
}

const key = 'k'

fn show(m map[string]int) {
	for k, v in m {
		println(k)
		println(v)
	}
	println(m.len)
}

fn count(m map[string]string) int {
	return m.len
}

fn take(p P) {
	println(p.x)
	println(p.s)
}

fn side(x int) int {
	println('side')
	return x
}

fn ret() map[string]int {
	return {
		'r': 5
	}
}

fn form_0() {
	show({
		'a': 1
		'b': 2
	})
}

fn form_1() {
	show({
		'a': 1
		'b': 2
	})
}

fn form_2() {
	show({
		'a': 1
		'b': 2
	})
}

fn form_3() {
	show({})
}

fn form_4() {
	show(ret())
}

fn form_5() {
	show(cm)
}

fn form_6() {
	show({
		...cm
		'c': 3
	})
}

fn form_7() {
	show({
		...cm
		'a': 3
	})
}

fn form_8() {
	show({
		...cm
		'c': 3
	})
}

fn form_9() {
	show({
		...cm
	})
}

fn form_10() {
	m := cm.clone()
	show({
		...m
		'b': 9
	})
	show(m)
}

fn form_11() {
	mut m := {
		'a': 1
	}
	m['b'] = 2
	show(m)
}

fn form_12() {
	mut m := {
		...cm
	}
	m['b'] = 9
	show(m)
	show(cm)
}

fn form_13() {
	m := {
		3: 'c'
	}
	println(m[3])
}

fn form_14() {
	m := {
		u32(1): 'a'
	}
	println(m[u32(1)])
}

fn form_15() {
	m := {
		u64(1): 'a'
		2:      'b'
	}
	println(m[2])
}

fn form_16() {
	m := {
		i64(1): 'a'
		2:      'b'
	}
	println(m[2])
}

fn form_17() {
	m := {
		i32(1): 5
		2:      6
	}
	println(m[2])
}

fn form_18() {
	m := {
		'a': true
		'b': false
	}
	println(m['a'])
	println(m['c'])
}

fn form_19() {
	m := {
		'a': `x`
	}
	println(m['a'])
}

fn form_20() {
	m := {
		'a': 1.5
		'b': 2
	}
	println(m['b'])
}

fn form_21() {
	m := {
		'a': u8(1)
		'b': 2
	}
	println(m['b'])
}

fn form_22() {
	m := {
		'a': [1, 2]
		'b': []int{}
	}
	println(m['a'].len)
}

fn form_23() {
	m := {
		'a': [1, 2]
		'b': []
	}
	println(m['a'].len)
	println(m['b'].len)
}

fn form_24() {
	m := {
		'a': {
			'b': 3
		}
	}
	println(m['a']['b'])
}

fn form_25() {
	m := {
		'a': {
			'b': 3
		}
		'c': {}
	}
	println(m['a']['b'])
	println(m['c'].len)
}

fn form_26() {
	m := {
		'a': P{ x: 1 }
		'b': P{}
	}
	println(m['a'].x)
	println(m['b'].x)
}

fn form_27() {
	m := {
		'a': &P{ x: 1 }
	}
	println(m['a'] or { return }.x)
}

fn form_28() {
	m := {
		key: 1
	}
	println(m['k'])
	println(m['key'])
}

fn form_29() {
	key2 := 'z'
	m := {
		key2: 1
	}
	println(m['z'])
	println(m['key2'])
}

fn form_30() {
	foo := 5
	m := {
		foo: 1
	}
	println(m[5])
}

fn form_31() {
	m := {
		(key + 'x'): 1
	}
	println(m['kx'])
}

fn form_32() {
	m := {
		key + 'x': 1
	}
	println(m['kx'])
}

fn form_33() {
	m := {
		'a' + 'b': 1 + 2
	}
	println(m['ab'])
}

fn form_34() {
	m := {
		'${key}x': 1
	}
	println(m['kx'])
}

fn form_35() {
	m := {
		side(1): side(2)
		side(3): side(4)
	}
	println(m.len)
}

fn form_36() {
	h := H{
		m: {
			'a': 1
		}
	}
	show(h.m)
	println(h.n[1])
}

fn form_37() {
	h := H{
		m: {
			'a': 1
		}
		n: {}
	}
	show(h.m)
	println(h.n.len)
}

fn form_38() {
	h := H{
		m: {
			'a': 1
			'b': 2
		}
		n: {
			4: 'q'
		}
	}
	show(h.m)
	println(h.n[4])
}

fn form_39() {
	h := H{ p: P{ x: 1 } }
	println(h.p.x)
}

fn form_40() {
	take(P{ ...P{ x: 2 }, s: 'a' })
}

fn form_41() {
	mut m := {
		'a': 1
	}
	m = {}
	show(m)
}

fn form_42() {
	mut m := {
		'a': 1
	}
	m = {
		'b': 1
	}
	show(m)
}

fn form_43() {
	m := {
		'a': 1
	}.len
	println(m)
}

fn form_44() {
	println({
		'a': 1
	}['a'])
}

fn form_45() {
	println({
		'a': 1
		'b': 2
	}.len)
}

fn form_46() {
	println(({
		'a': 1
		'b': 2
	}).len)
}

fn form_47() {
	println('a' in {
		'a': 1
	})
}

fn form_48() {
	for k, v in {
		'a': 1
		'b': 2
	} {
		println(k)
		println(v)
	}
}

fn form_49() {
	println(cs[1])
}

fn form_50() {
	println(cs[3] or { 'none' })
}

fn form_51() {
	println('a' in cm)
}

fn form_52() {
	x := if cm.len > 1 {
		{
			'a': 1
		}
	} else {
		{
			'b': 2
		}
	}
	show(x)
}

fn form_53() {
	m := map[string]int{}
	show(m)
}

fn form_54() {
	m := {
		'a': 1 // c
		// d
		'b': 2
	}
	show(m)
}

fn form_55() {
	m := {
		'a': if cm.len > 1 { 4 } else { 5 }
	}
	show(m)
}

fn form_56() {
	m := {
		'a': cm['a'] or { 5 }
		'b': cm['z'] or { 5 }
	}
	show(m)
}

fn form_57() {
	println(count({
		'a': 'b'
	}))
}

fn form_58() {
	m := [{
		'a': 1
	}, {
		'b': 2
	}]
	show(m[1])
}

fn form_59() {
	m := {
		-1: 'a'
		1:  'b'
	}
	println(m[-1])
}

fn form_60() {
	m := {
		'a': 1
		'b': 2
	}
	println(m.len)
}

fn form_61() {
	mut m := map[string]u8{}
	m = {
		'a': 5
	}
	println(m['a'])
}

fn form_62() {
	mut m := map[string]f64{}
	m = {
		'a': 5
	}
	println(m['a'])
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
}
