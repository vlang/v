// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_semaphore_scope() {
	for _ in 0 .. 10 {
		owner := sync.new_owned_semaphore()
		sem := owner.get()
		assert voidptr(sem) == voidptr(owner.get())
		sem.post()
		sem.wait()
		assert !sem.try_wait()
	}
}

fn test_owned_semaphore_early_release() {
	mut owner := sync.new_owned_semaphore()
	owner.drop()
	owner.drop()
}
