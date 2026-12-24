import arena
import context

fn ordinary_read() u64 {
	return u64(context.allocator.handle)
}

@[contextless]
fn contextless_read() u64 {
	return u64(context.allocator.handle)
}

@[contextless]
fn contextless_calls_helper() u64 {
	return ordinary_read()
}

fn test_contextless_boundary_does_not_observe_ambient_override() {
	mut a := arena.new(arena.Config{})
	defer { a.free() }
	with
	a.allocator()
	{
		assert ordinary_read() != 0
		assert contextless_read() == 0
		assert contextless_calls_helper() == 0
		// The boundary restores the caller's context when it returns.
		assert ordinary_read() != 0
	}
	assert ordinary_read() == 0
}
