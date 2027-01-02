module main

struct P {
	x int
}

struct Q {
	name string
}

type Kind = P | Q | int

struct H {
	kind &Kind = empty
}

const q_e = Q{
	name: 'e'
}

const empty_value = Kind(q_e)

const empty = &empty_value

fn val(k Kind) string {
	return match k {
		P { 'P${k.x}' }
		Q { 'Q${k.name}' }
		int { 'i${k}' }
	}
}

fn ref(k &Kind) string {
	return 'r' + val(*k)
}

fn same(a &Kind, b &Kind) bool {
	return voidptr(a) == voidptr(b)
}

fn nested(k &Kind) string {
	if k is Q {
		return '${k.name} ${val(k)} ${same(k, empty)}'
	}
	return ref(k)
}

fn wrap(n int) &Kind {
	return &Kind(n)
}

fn name_len(q &Q) int {
	return q.name.len
}

fn main() {
	h := H{}
	println(val(h.kind))
	println(ref(h.kind))
	println(nested(h.kind))
	println(nested(Kind(4)))
	println(val(wrap(7)))
	println(same(h.kind, empty))
	p := P{
		x: 3
	}
	boxed := &Kind(p)
	println(val(boxed) + ref(boxed))
	k := Kind(Q{
		name: 'four'
	})
	if k is Q {
		println(name_len(k))
	}
	ptr := voidptr(boxed)
	println(val(unsafe { &Kind(ptr) }))
}
