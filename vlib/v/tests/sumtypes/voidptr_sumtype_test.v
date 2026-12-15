type MySum = string | voidptr

fn t(a MySum) MySum {
	return dump(a)
}

fn test_voidptr_sumtype_variant() {
	a := 'foo'
	assert t(a) == MySum('foo')

	b := voidptr(0x100)
	assert t(b) == MySum(voidptr(0x100))
}

struct EventA {
	a u32
}

struct EventB {
	b u32
}

type Event = EventA | EventB

fn test_sumtype_cast_from_voidptr() {
	some_ptr := voidptr(&Event(EventA{ a: 1234 }))
	event := unsafe { &Event(some_ptr) }

	d1 := unsafe { &EventA(event) }
	assert d1.a == 1234

	d2 := unsafe { &EventB(event) }
	assert d2.b == 1234
}
