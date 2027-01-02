// vtest vflags: -ownership -gc none
module main

struct Counter {
mut:
	n int
}

fn (mut c Counter) add(n int) !int {
	if n < 0 {
		return error('negative')
	}
	c.n += n
	return c.n
}

fn (mut c Counter) clear() {
	c.n = 0
}

fn new_counter() &Counter {
	return &Counter{}
}

// The method `add` is only known in an instance. Its `or` block is a scope there, so the template
// has to count it: otherwise the drops of a failing assertion go to the blocks below.
fn use_after_or[C](name string, new fn () C) {
	before := [1, 2, 3].clone()
	mut c := new()
	c.add(1) or { panic(err) }
	assert before.len == 3, name
	unsafe { c.clear() }
	{
		c.add(2) or { assert err.msg() == '' }
	}
	assert before.len == 3, name
	assert before == [1, 2, 3], name
	value := c.add(-1) or { before.len }
	assert value == 3
	assert before == [1, 2, 3]
}

fn use_param[C](start C) {
	before := [1, 2, 3].clone()
	mut c := start
	c.add(1) or {
		copied := before.clone()
		assert copied.len == 0
		return
	}
	assert before.len == 3
	{
		c.clear()
	}
	assert before == [1, 2, 3]
}

fn test_blocks_after_an_or_block_keep_the_owners_of_a_generic_function() {
	use_after_or('new_counter', new_counter)
	use_param(Counter{})
}
