struct CallbackState {
mut:
	value int
}

fn update_with[T](callback fn (mut T), mut value T) {
	callback(mut value)
}

fn test_mut_callback_updates_its_caller() {
	mut state := CallbackState{}
	update_with(fn (mut value CallbackState) {
		value.value = 42
	}, mut state)
	assert state.value == 42
}
