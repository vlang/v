struct MutCallbackHolder {
mut:
	value int
}

fn with_mut_callback[T](callback fn (mut T), mut value T) {
	callback(mut value)
}

fn assign_callback_value(mut value MutCallbackHolder) {
	value.value = 11
}

fn forward_mut_callback[T](callback fn (mut T), mut value T) {
	with_mut_callback(callback, mut value)
}

fn test_inferred_mut_callback_updates_a_struct() {
	mut value := MutCallbackHolder{}
	with_mut_callback(fn (mut value MutCallbackHolder) {
		value.value = 9
	}, mut value)
	assert value.value == 9
}

fn test_inferred_mut_callback_updates_a_heap_struct() {
	mut value := &MutCallbackHolder{}
	with_mut_callback(fn (mut value MutCallbackHolder) {
		value.value = 13
	}, mut value)
	assert value.value == 13
}

fn test_named_mut_callback_and_forwarding() {
	mut value := MutCallbackHolder{}
	with_mut_callback(assign_callback_value, mut value)
	assert value.value == 11
	value.value = 0
	forward_mut_callback(assign_callback_value, mut value)
	assert value.value == 11
}

fn test_mut_callback_preserves_an_explicit_pointer_parameter() {
	mut value := &MutCallbackHolder{}
	with_mut_callback(fn (mut value &MutCallbackHolder) {
		value.value = 17
	}, mut value)
	assert value.value == 17
}

fn test_mut_callback_infers_array_elements() {
	mut values := [1]
	with_mut_callback(fn (mut values []int) {
		values << 2
	}, mut values)
	assert values == [1, 2]
}
