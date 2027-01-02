struct Data {
mut:
	a f32
	b int
	c string
}

type DataRef = &Data

fn eq(a &Data, b &Data) bool { return a == b }

fn peq(a &Data, b &Data) bool { return a == b }

fn aeq(a DataRef, b DataRef) bool { return a == b }

fn ceq(a &Data, b &Data) bool {
	compare := fn [a, b] () bool {
		return a == b
	}
	return compare()
}

struct S {
	value int
}

fn ident(s &S) &S { return s }

fn snap(mut state &S) fn () &S {
	return fn [state] () &S {
		return ident(state)
	}
}

fn snap2(mut state &S) fn () &S {
	return fn [state] () &S {
		return state
	}
}

fn main() {
	a := Data{}
	b := Data{}
	println('${eq(a, b)} ${eq(a, a)}')
	println('${peq(a, b)} ${peq(a, a)}')
	println('${aeq(&a, &b)} ${aeq(&a, &a)}')
	println('${ceq(a, b)} ${ceq(a, a)}')
	compare := fn (left &Data, right &Data) bool {
		return left == right
	}
	println('${compare(a, b)} ${compare(a, a)}')
	ac := fn (left DataRef, right DataRef) bool {
		return left == right
	}
	println('${ac(&a, &b)} ${ac(&a, &a)}')
	mut state := &S{ value: 7 }
	first := state
	cb := snap(mut state)
	cb2 := snap2(mut state)
	state = &S{ value: 9 }
	println('${voidptr(cb()) == voidptr(first)} ${cb().value} ${state.value}')
	println('${voidptr(cb2()) == voidptr(first)} ${cb2().value} ${state.value}')
	mut buf := []u8{len: 2}
	p := unsafe { &u8(&buf) }
	unsafe {
		p[0] = `A`
	}
	println(buf)
	println(voidptr(&buf) != voidptr(p))
	mut words := [u16(1), 2]
	unsafe {
		bytes := byteptr(&words)
		println('${bytes[0]} ${*&u16(&words)} ${voidptr(&u16(&words)) == voidptr(words.data)}')
	}
}
