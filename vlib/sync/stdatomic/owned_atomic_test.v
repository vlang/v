// vtest ownership
// vtest vflags: -ownership
module main

import sync.stdatomic

fn test_owned_atomic_scope() {
	for i in 0 .. 10 {
		owner := stdatomic.new_owned_atomic(i)
		a := owner.get()
		assert a.load() == i
		a.add(1)
		assert owner.get().load() == i + 1
	}
}

fn test_owned_atomic_early_release() {
	mut owner := stdatomic.new_owned_atomic(true)
	assert owner.get().load()
	owner.drop()
	owner.drop()
}

fn test_owned_atomic_borrows_pointer_payload() {
	value := 7
	ptr := voidptr(&value)
	{
		owner := stdatomic.new_owned_atomic(ptr)
		assert owner.get().load() == ptr
	}
	assert value == 7
}
