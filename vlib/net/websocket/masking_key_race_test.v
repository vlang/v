module websocket

// Frames can be written from several threads, so the helpers that generate masking
// keys, handshake nonces and client ids (`new_client`) must not share the global `rand` generator.
// Run with `v -race test` to check for data races.

const race_iterations = 2000

fn make_random_values(results chan int) {
	mut n := 0
	for _ in 0 .. race_iterations {
		if (create_masking_key() or { []u8{} }).len == 4 {
			n++
		}
		if (get_nonce(16) or { '' }).len == 16 {
			n++
		}
		c := new_client('ws://127.0.0.1:1') or { continue }
		if c.id.len == 36 {
			n++
		}
	}
	results <- n
}

fn test_random_helpers_are_thread_safe() {
	results := chan int{cap: 4}
	mut threads := []thread{}
	for _ in 0 .. 4 {
		threads << spawn make_random_values(results)
	}
	threads.wait()
	for _ in 0 .. 4 {
		n := <-results
		assert n == race_iterations * 3
	}
}

fn test_new_uuid_v4_format() ! {
	id := new_uuid_v4()!
	assert id.len == 36
	assert id[8] == `-` && id[13] == `-` && id[18] == `-` && id[23] == `-`
	assert id[14] == `4`
	assert id[19] in [`8`, `9`, `a`, `b`]
	assert new_uuid_v4()! != id
}

fn test_get_nonce_length_and_charset() ! {
	n := get_nonce(16)!
	assert n.len == 16
	for c in n {
		assert c.is_alnum()
	}
}
