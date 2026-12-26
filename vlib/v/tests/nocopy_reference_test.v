@[nocopy]
struct NoCopy {
	val u32
}

struct Holder {
	ptr   &NoCopy = unsafe { nil }
	inner NoCopy
}

fn make_nocopy() NoCopy {
	return NoCopy{
		val: 1
	}
}

fn make_holder() Holder {
	return Holder{
		inner: make_nocopy()
	}
}

fn make_literal_holder() Holder {
	return Holder{
		inner: NoCopy{
			val: 2
		}
	}
}

fn use_closure(c &NoCopy) u32 {
	f := fn [c] () u32 {
		return c.val
	}
	return f()
}

fn test_nocopy_pointer_field_rvalue_init_and_capture() {
	h := make_holder()
	assert h.inner.val == 1
	l := make_literal_holder()
	assert l.inner.val == 2
	assert use_closure(&h.inner) == 1
}
