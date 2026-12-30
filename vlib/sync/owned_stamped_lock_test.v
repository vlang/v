// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_stamped_lock_scope() {
	owner := sync.new_owned_stamped_lock()
	mut value := owner.get()
	stamp := value.try_optimistic_read()
	assert value.validate(stamp)
	value.write_lock()
	value.write_unlock()
	assert !value.validate(stamp)
}

fn test_owned_stamped_lock_early_drop() {
	mut owner := sync.new_owned_stamped_lock()
	owner.drop()
	owner.drop()
}
