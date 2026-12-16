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
	assert $comptime(int(ForwardFirst.value)) == 42
	assert $comptime(int(ForwardLast.from_first)) == 43
	assert int(ForwardFirst.value) == 42
	assert int(ForwardLast.from_first) == 43
}

enum ReenteredFirst {
	first  = enum_increment(int(ReenteredSecond.value))
	second = 40
	third
}

enum ReenteredSecond {
	value = int(ReenteredFirst.third)
}

fn test_comptime_enum_reentry_via_independent_member() {
	assert $comptime(int(ReenteredFirst.first)) == 42
	assert $comptime(int(ReenteredSecond.value)) == 41
}

enum Earlier {
	start = enum_increment(int(Later.name))
}

enum Later {
	begin = 40
	name
}

fn test_comptime_enum_member_named_name() {
	assert int(Earlier.start) == 42
	assert int(Later.name) == 41
	assert $comptime(int(Earlier.start)) == 42
	assert $comptime(int(Later.name)) == 41
	assert $comptime(typeof(Later.begin).name) == 'Later'
	assert $comptime(typeof(Later.name).name) == 'Later'
}
