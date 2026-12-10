@[comptime]
fn enum_conditional(value int) int {
	if value > 0 {
		return 1
	}
	return 2
}

@[comptime]
fn enum_loop(value int) int {
	mut result := value
	for result < 3 {
		result++
	}
	return result
}

@[comptime]
fn enum_compound(value int) int {
	mut result := value
	result += 1
	return result
}

@[comptime]
fn enum_local_branch(value int) int {
	result := if value > 0 { 1 } else { 2 }
	return result
}

@[comptime]
fn enum_multiple_assignment(value int) int {
	mut first := value
	mut second := 2
	first, second = second, first
	return first
}

@[comptime]
fn enum_indexed_assignment(value int) int {
	mut items := [value, 2]
	items[0] = 4
	return items[0]
}

@[_allow_multiple_values]
enum ComptimeBody {
	conditional         = enum_conditional(1)
	loop                = enum_loop(1)
	compound            = enum_compound(1)
	local_branch        = enum_local_branch(-1)
	multiple_assignment = enum_multiple_assignment(1)
	indexed_assignment  = enum_indexed_assignment(1)
}

fn test_comptime_enum_function_bodies() {
	assert int(ComptimeBody.conditional) == 1
	assert int(ComptimeBody.loop) == 3
	assert int(ComptimeBody.compound) == 2
	assert int(ComptimeBody.local_branch) == 2
	assert int(ComptimeBody.multiple_assignment) == 2
	assert int(ComptimeBody.indexed_assignment) == 4
}
