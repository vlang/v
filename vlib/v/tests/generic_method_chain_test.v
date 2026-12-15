// Each link of a generic method chain used to make the checker and markused
// resolve every earlier link again, so compile time and memory doubled with
// each link. 32 links ran out of memory before the fix.
struct Chain {
	n int
}

fn (c Chain) add[P](p P) Chain {
	return Chain{
		n: c.n + 1
	}
}

struct ChainP0 {}

struct ChainP1 {}

struct ChainP2 {}

struct ChainP3 {}

struct ChainP4 {}

struct ChainP5 {}

struct ChainP6 {}

struct ChainP7 {}

struct ChainP8 {}

struct ChainP9 {}

struct ChainP10 {}

struct ChainP11 {}

struct ChainP12 {}

struct ChainP13 {}

struct ChainP14 {}

struct ChainP15 {}

struct ChainP16 {}

struct ChainP17 {}

struct ChainP18 {}

struct ChainP19 {}

struct ChainP20 {}

struct ChainP21 {}

struct ChainP22 {}

struct ChainP23 {}

struct ChainP24 {}

struct ChainP25 {}

struct ChainP26 {}

struct ChainP27 {}

struct ChainP28 {}

struct ChainP29 {}

struct ChainP30 {}

struct ChainP31 {}

fn test_long_generic_method_chain() {
	c := Chain{}.add(ChainP0{}).add(ChainP1{}).add(ChainP2{}).add(ChainP3{}).add(ChainP4{}).add(ChainP5{}).add(ChainP6{}).add(ChainP7{}).add(ChainP8{}).add(ChainP9{}).add(ChainP10{}).add(ChainP11{}).add(ChainP12{}).add(ChainP13{}).add(ChainP14{}).add(ChainP15{}).add(ChainP16{}).add(ChainP17{}).add(ChainP18{}).add(ChainP19{}).add(ChainP20{}).add(ChainP21{}).add(ChainP22{}).add(ChainP23{}).add(ChainP24{}).add(ChainP25{}).add(ChainP26{}).add(ChainP27{}).add(ChainP28{}).add(ChainP29{}).add(ChainP30{}).add(ChainP31{})
	assert c.n == 32
}
