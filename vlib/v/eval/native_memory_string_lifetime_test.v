module eval

@[noinline]
fn check_collected_string_reference(e &Eval, iteration int) {
	mut bytes := []u8{len: 128, init: u8(33 + iteration % 90)}
	for i in 0 .. 8 {
		bytes[i] = u8(65 + ((iteration >> (i * 4)) & 15))
	}
	text := bytes.bytestr()
	reference := e.string_reference(text)
	copied := e.copied_reference_string(reference, text.len) or { panic(err) }
	assert copied == text, 'string pointer cache returned stale contents at iteration ${iteration}: expected ${text}, got ${copied}'
}

fn test_eval_string_pointer_cache_survives_garbage_collection() {
	mut e := create()
	// With -no-prealloc -gc boehm, each collection can recycle an unretained
	// input buffer. The byte invariant also applies when collection is disabled.
	for iteration in 0 .. 4096 {
		check_collected_string_reference(&e, iteration)
		if iteration % 32 == 31 {
			gc_collect()
		}
	}
}
