import context
import forwardcallbacks

fn callback_answer(mut _ context.Context) !int {
	return 42
}

fn test_forwarded_function_array_keeps_callback_pointer() {
	jobs := [forwardcallbacks.Callback[int](callback_answer)]
	assert forwardcallbacks.forward[int](jobs)
}
