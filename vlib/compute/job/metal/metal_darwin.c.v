module metal

$if macos && arm64 {
	#flag -framework Foundation
	#flag -framework Metal
	#flag -fobjc-arc
	#include "@VMODROOT/vlib/compute/job/metal/metal.m"

	fn C.compute_job_launch(shader &char, entry &char, n int, data &&u8, sizes &u32,
		threads &u32, state &u32, message &char, tex_count int, tex_data &&u8,
		tex_sizes &u32, tex_meta &u32, sampler_count int, sampler_meta &u32) int

	// metal_launch compiles `shader`, binds `buffers` at indices 0..n-1 and a
	// zero-initialized 1024-u32 state buffer at index n, dispatches `entry`
	// with `threads` (padded to three dimensions), and fills `state` in place.
	// Staged textures are bound at n+1.. and sampler states after them;
	// `tex_meta` carries width, height, format_code and 0 per texture, and
	// `sampler_meta` carries filter_code and address_code per sampler.
	fn metal_launch(shader string, entry string, buffers [][]u8, threads []u32,
		mut state []u32, tex_data [][]u8, tex_meta []u32, sampler_meta []u32) ! {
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
		mut tex_ptrs := []&u8{}
		mut tex_sizes := []u32{}
		for i, tex in tex_data {
			if tex.len == 0 {
				return error('metal: texture ${i} has zero size')
			}
			tex_ptrs << tex.data
			tex_sizes << u32(tex.len)
		}
		if tex_meta.len != tex_data.len * 4 {
			return error('metal: texture metadata has ${tex_meta.len} entries, expected ${tex_data.len * 4}')
		}
		if sampler_meta.len % 2 != 0 {
			return error('metal: sampler metadata must contain filter/address pairs')
		}
		mut message := [4096]u8{}
		// The Metal bridge takes pointers into the arrays above; taking their
		// addresses requires unsafe.
		result := unsafe {
			C.compute_job_launch(&char(shader.str), &char(entry.str), buffers.len,
				&data[0], &sizes[0], &dispatch_threads[0], &state[0],
				&char(&message[0]), tex_data.len,
				if tex_ptrs.len > 0 { &tex_ptrs[0] } else { voidptr(0) },
				if tex_sizes.len > 0 { &tex_sizes[0] } else { voidptr(0) },
				if tex_meta.len > 0 { &tex_meta[0] } else { voidptr(0) },
				sampler_meta.len / 2,
				if sampler_meta.len > 0 { &sampler_meta[0] } else { voidptr(0) })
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
