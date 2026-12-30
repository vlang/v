module main

import generics

struct Inner {
mut:
	n int
}

// The name of the interface is a part of the flags of the struct, next to the one for generic structs.
struct Holder implements generics.Counter {
	inner shared Inner
}

fn (h Holder) count() int {
	return rlock h.inner {
		h.inner.n
	}
}

fn test_shared_field_of_a_struct_that_implements_an_interface_of_the_module() {
	h := Holder{}
	lock h.inner {
		h.inner.n = 4
	}
	assert generics.Counter(h).count() == 4
}
