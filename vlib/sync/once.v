module sync

import sync.stdatomic

pub struct Once {
mut:
	m RwMutex
pub:
	count u64
}

// new_once return a new Once struct.
pub fn new_once() &Once {
	mut once := &Once{}
	once.m.init()
	return once
}

// do executes the function `f()` only once, regardless of how many goroutines
// call it concurrently. When do returns, f() has completed.
// Note: if f() calls do on the same Once, it will deadlock.
pub fn (mut o Once) do(f fn ()) {
	if stdatomic.load_u64(&o.count) < 1 {
		o.do_slow(f)
	}
}

fn (mut o Once) do_slow(f fn ()) {
	o.m.lock()
	if o.count < 1 {
		f()
		stdatomic.store_u64(&o.count, 1)
	}
	o.m.unlock()
}

// do_with_param executes the function `f(param)` only once, regardless of how
// many goroutines call it concurrently. When do_with_param returns, f(param)
// has completed.
// Note: if f() calls do_with_param on the same Once, it will deadlock.
//
// It is a workaround for passing closures to do on Windows, where they are not
// implemented yet: pass the captured data explicitly. i.e. instead of:
// ```v
//    once.do(fn [mut sb] () {
//        sb.write_string('done')
//    })
// ```
//
// ... you can use:
// ```v
//    mut sb := strings.new_builder(16)
//    once.do_with_param(fn (p voidptr) {
//        mut sb := unsafe { &strings.Builder(p) }
//        sb.write_string('done')
//    }, &sb)
// ```
pub fn (mut o Once) do_with_param(f fn (voidptr), param voidptr) {
	if stdatomic.load_u64(&o.count) < 1 {
		o.do_slow_with_param(f, param)
	}
}

fn (mut o Once) do_slow_with_param(f fn (p voidptr), param voidptr) {
	o.m.lock()
	if o.count < 1 {
		f(param)
		stdatomic.store_u64(&o.count, 1)
	}
	o.m.unlock()
}
