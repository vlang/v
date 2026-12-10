@[comptime]
fn enum_increment(value int) int {
	return value + 1
}

enum ForwardFirst {
	value = enum_increment(int(ForwardMiddle.value))
}

enum ForwardMiddle {
	value = int(ForwardLast.next)
}

enum ForwardLast {
	start      = 40
	next
	from_first = enum_increment(int(ForwardFirst.value))
}

fn test_comptime_enum_forward_references() {
	assert int(ForwardFirst.value) == 42
	assert int(ForwardLast.from_first) == 43
}
