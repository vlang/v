// A union literal sets one member. The defaults declared for the other
// members share its storage and must not overwrite it.
struct UnionDefaultTarget {
	value int
}

union UnionWithDefaults {
	first  &int                = unsafe { nil }
	second &UnionDefaultTarget = unsafe { nil }
	number u32
}

struct EmbedsUnionWithDefaults {
	UnionWithDefaults
	kind int
}

fn test_direct_union_literal_keeps_the_provided_member() {
	target := &UnionDefaultTarget{
		value: 7
	}
	payload := UnionWithDefaults{
		second: target
	}
	assert voidptr(unsafe { payload.second }) == voidptr(target)
	assert unsafe { payload.second.value } == 7
}

fn test_embedded_union_literal_keeps_the_promoted_member() {
	target := &UnionDefaultTarget{
		value: 9
	}
	name := EmbedsUnionWithDefaults{
		kind:   2
		second: target
	}
	assert voidptr(unsafe { name.second }) == voidptr(target)
	number := EmbedsUnionWithDefaults{
		kind:   3
		number: 5
	}
	assert unsafe { number.number } == 5
}

fn test_empty_union_literal_is_zero() {
	payload := UnionWithDefaults{}
	assert unsafe { payload.number } == 0
}
