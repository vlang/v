module loop

pub enum ErrorKind {
	closed
	canceled
}

pub enum CallbackAction as i32 {
	disarm
	rearm
}

pub struct InnerLoop {
pub mut:
	n int
}

pub struct Loop {
pub mut:
	inner InnerLoop
}

pub type InnerCallback = fn (ud voidptr, l &InnerLoop, r ?ErrorKind) CallbackAction

pub type Callback = fn (ud voidptr, l &Loop, r ?ErrorKind) CallbackAction

fn Loop.from_inner(l &InnerLoop) &Loop {
	// Timer.run borrows Loop.inner from a Loop that stays alive for the callback.
	// Loop.inner is the first field, so l and the enclosing Loop share an address.
	return unsafe { &Loop(l) }
}

pub struct Timer {}

fn (t &Timer) run_inner(mut l InnerLoop, ud voidptr, r ?ErrorKind, cb InnerCallback) CallbackAction {
	return cb(ud, &l, r)
}

// run adapts cb to the inner callback type. The closure context stores cb, whose
// C typedef must be declared before that context struct.
pub fn (t &Timer) run(mut l Loop, ud voidptr, r ?ErrorKind, cb Callback) CallbackAction {
	api_cb := fn [cb] (ud_inner voidptr, l_inner &InnerLoop, r_inner ?ErrorKind) CallbackAction {
		return cb(ud_inner, Loop.from_inner(l_inner), r_inner)
	}
	return t.run_inner(mut l.inner, ud, r, api_cb)
}
