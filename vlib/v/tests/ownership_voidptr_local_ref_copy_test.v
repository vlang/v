// vtest vflags: -d ownership -gc none

struct Ctx36004 {
	data voidptr
}

struct Worker36004 {
	ctx Ctx36004
mut:
	data voidptr
}

fn (mut w Worker36004) park() {
	x := &w.ctx
	w.data = x.data
}

fn test_copy_voidptr_field_through_local_ref() {
	mut w := Worker36004{}
	w.park()
	assert w.data == unsafe { nil }
}
