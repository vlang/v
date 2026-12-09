module arena

struct StableArrayPanic {
mut:
	message string
	failure ?AllocationFailure
}

fn try_stable_push(mut values StableArray[int], mut outcome StableArrayPanic) {
	defer {
		if message := recover() {
			outcome.message = message
			outcome.failure = allocation_failure()
		}
	}
	values.push(1)
}

fn test_length_overflow_panics_before_allocating_or_writing() {
	// Reach the boundary without allocating max_int elements.
	mut values := StableArray[int]{ length: max_int }
	mut outcome := StableArrayPanic{}
	try_stable_push(mut values, mut outcome)
	// recover() returns an owned copy for this ordinary panic.
	defer { unsafe { outcome.message.free() } }
	assert outcome.message == 'arena: StableArray length overflow'
	assert values.len() == max_int
	assert values.pages.len == 0
	assert isnil(values.storage.handle)
	values.free()
	assert values.len() == 0
}

fn test_failed_first_push_does_not_strand_a_page() {
	// Budget exactly one page, including its platform-specific allocation headers.
	mut probe := new(chunk_size: 1, limits: ChunkLimits{})
	probe.push()
	page := []StableArraySlot[int]{cap: stable_array_page_len[int]()}
	probe.pop()
	assert probe.owns(page.data)
	budget := (probe.chunk_usage() or { panic('missing probe budget') }).live_bytes
	probe.free()

	mut values := StableArray[int]{
		storage: new(chunk_size: 1, limits: ChunkLimits{ max_live_bytes: budget })
	}
	defer { values.free() }
	for _ in 0 .. 2 {
		mut outcome := StableArrayPanic{}
		try_stable_push(mut values, mut outcome)
		assert (outcome.failure or { panic('expected allocation failure') }) == .chunk_limit
		assert values.pages.len == 0 && values.len() == 0
		assert values.storage.used() < stable_array_page_bytes
	}
}
