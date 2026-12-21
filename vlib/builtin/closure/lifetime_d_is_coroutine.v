module closure

import goroutines

@[inline]
fn coroutine_closure_lifetime_slot() &voidptr {
	return unsafe { goroutines.current_closure_lifetime_slot() }
}
