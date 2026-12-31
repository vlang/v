// vtest ownership
// vtest vflags: -ownership -gc none

struct AssertDrop implements Drop {
mut:
	drops &int
}

fn (mut owner AssertDrop) drop() {
	// The counter outlives the inner block.
	unsafe {
		*owner.drops += 1
	}
}

fn test_assert_with_deferred_block_preserves_scope_drop() {
	defer {
		// This nested scope needs a cleanup slot when the defer runs normally.
		if true {}
	}
	mut drops := 0
	{
		owner := AssertDrop{ drops: &drops }
		assert *owner.drops == 0
	}
	assert drops == 1
}
