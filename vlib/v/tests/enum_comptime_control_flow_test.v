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
fn enum_local(value int) int {
	result := if value > 0 { value + 1 } else { value - 1 }
	return result
}

@[comptime]
fn enum_multiple_assignment(value int) int {
	mut first := value
	mut second := value + 1
	first, second = second, first
	return first
}

@[comptime]
fn enum_indexed_assignment(value int) int {
	mut items := [value, 2]
	items[0] += 1
	return items[0]
}

enum ComptimeControlFlow {
	conditional         = enum_conditional(1)
	loop                = enum_loop(2)
	compound            = enum_compound(3)
	local               = enum_local(4)
	multiple_assignment = enum_multiple_assignment(6)
	indexed_assignment  = enum_indexed_assignment(8)
	next
}

fn test_comptime_enum_helpers_support_control_flow_and_mutation() {
	assert int(ComptimeControlFlow.conditional) == 1
	assert int(ComptimeControlFlow.loop) == 3
	assert int(ComptimeControlFlow.compound) == 4
	assert int(ComptimeControlFlow.local) == 5
	assert int(ComptimeControlFlow.multiple_assignment) == 7
	assert int(ComptimeControlFlow.indexed_assignment) == 9
	assert int(ComptimeControlFlow.next) == 10
}
