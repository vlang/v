enum Color {
	red
	blue
}

fn (c Color) label() string {
	return c.str()
}

type MyBool = bool

fn (b MyBool) label() string {
	return b.str()
}

interface Labeled {
	label() string
}

type BoolOrColor = bool | Color

fn test_address_of_and_pointer_casts() {
	b := true
	c := Color.blue
	ch := char(65)

	pb := &b
	pc := &c
	pch := &ch
	assert *pb == true
	assert *pc == .blue
	assert *pch == char(65)

	pb2 := &bool(pb)
	pc2 := &Color(pc)
	pch2 := &char(pch)
	assert *pb2 == true
	assert *pc2 == .blue
	assert *pch2 == char(65)

	vb := voidptr(&b)
	vc := voidptr(&c)
	vch := voidptr(&ch)
	unsafe {
		assert *&bool(vb) == true
		assert *&Color(vc) == .blue
		assert *&char(vch) == char(65)
	}
}

fn test_unsafe_scalar_pointer_casts_compile() {
	b := true
	c := Color.blue
	ch := char(65)

	pb := unsafe { &bool(b) }
	ppb := unsafe { &&bool(b) }
	pc := unsafe { &Color(c) }
	ppc := unsafe { &&Color(c) }
	pch := unsafe { &char(ch) }

	assert u64(pb) == 1
	assert u64(ppb) == 1
	assert u64(pc) == 1
	assert u64(ppc) == 1
	assert u64(pch) == 65
}

fn test_sumtype_and_interface_pointer_boxing() {
	b := true
	c := Color.blue
	mb := MyBool(true)

	sb := &BoolOrColor(b)
	sc := &BoolOrColor(c)
	assert *sb == BoolOrColor(true)
	assert *sc == BoolOrColor(Color.blue)

	ic := &Labeled(c)
	ib := &Labeled(mb)
	assert ic.label() == 'blue'
	assert ib.label() == 'true'
}
