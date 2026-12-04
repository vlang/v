module closure

import goroutines

@[inline]
fn coroutine_closure_lifetime_slot() &voidptr {
	return goroutines.current_closure_lifetime_slot()
}
