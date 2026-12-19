module datatypes

fn test_ringbuffer_pop_transfers_element() {
	mut rb := new_ringbuffer[string](2)
	rb.push('abc')!
	got := rb.pop()!
	assert got == 'abc'
	// The popped slot must not keep a second owner of the element.
	assert rb.content[0] == ''
	assert rb.is_empty()
	rb.push('def')!
	assert rb.pop()! == 'def'
}

fn test_ringbuffer_empty_pop_errors() {
	mut rb := new_ringbuffer[int](1)
	if _ := rb.pop() {
		assert false, 'pop of an empty buffer must fail'
	} else {
		assert err.msg() == 'Buffer is empty'
	}
}
