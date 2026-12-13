module coroutines

import goroutines

// Called by the generated thread wrapper before touching its signal stack.
@[export: '__v_coroutine_active'; markused]
fn coroutine_active() bool {
	return goroutines.in_local_coroutine()
}

@[export: '__v_coroutine_try_spawn'; markused]
fn coroutine_try_spawn(start fn (voidptr) voidptr, arg voidptr) bool {
	return goroutines.try_spawn_local(start, arg)
}
