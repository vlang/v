module metal

$if macos && arm64 {
	#flag -framework Foundation
	#flag -framework Metal
	#flag -fobjc-arc
	#include "@VMODROOT/vlib/compute/job/metal/metal.m"

	fn C.compute_job_launch(shader &char, entry &char, n int, data &&u8, sizes &u32,
		threads &u32, state &u32, message &char) int

	// metal_launch compiles `shader`, binds `buffers` at indices 0..n-1 and a
	// zero-initialized 1024-u32 state buffer at index n, dispatches `entry`
	// with `threads` (padded to three dimensions), and fills `state` in place.
	fn metal_launch(shader string, entry string, buffers [][]u8, threads []u32,
		mut state []u32) ! {
		if buffers.len == 0 {
			return error('metal: no buffers')
		}
		if state.len != 1024 {
			return error('metal: state must have 1024 entries, got ${state.len}')
		}
		mut data := []&u8{}
		mut sizes := []u32{}
		for i, buffer in buffers {
			if buffer.len == 0 {
				return error('metal: buffer ${i} has zero size')
			}
			data << buffer.data
			sizes << u32(buffer.len)
		}
		if threads.len > 3 {
			return error('metal: threads must have at most 3 entries, got ${threads.len}')
		}
		for count in threads {
			if count == 0 {
				return error('metal: threads must be at least 1')
			}
		}
		mut dispatch_threads := threads.clone()
		for dispatch_threads.len < 3 {
			dispatch_threads << 1
		}
		mut message := [4096]u8{}
		// The Metal bridge takes pointers into the arrays above; taking their
		// addresses requires unsafe.
		result := unsafe {
			C.compute_job_launch(&char(shader.str), &char(entry.str), buffers.len,
				&data[0], &sizes[0], &dispatch_threads[0], &state[0],
				&char(&message[0]))
		}
		if result == 0 {
			// The Metal bridge always NUL-terminates this buffer; split at
			// the first NUL byte instead of using unsafe cstring handling.
			mut end := message.len
			for i, byte in message {
				if byte == 0 {
					end = i
					break
				}
			}
			return error(message[..end].bytestr())
		}
	}
}
