// v_realloc does not know the old size. Under -prealloc it must still keep the
// old contents (C callbacks such as stbi's realloc rely on it), and growing the
// last allocation of a block must not read past the end of that block.
// vtest vflags: -prealloc -gc none
import os

fn runtime_len(base int) int {
	return base + os.args.len - os.args.len
}

fn test_v_realloc_keeps_contents_under_prealloc() {
	mut p := unsafe { malloc(runtime_len(16)) }
	unsafe { vmemset(p, 5, 16) }
	for size in [64, 4096, 1 << 20, 32 << 20] {
		p = unsafe { v_realloc(p, runtime_len(size)) }
		unsafe {
			assert p[0] == 5
			assert p[15] == 5
		}
	}
	assert unsafe { v_realloc(nil, runtime_len(8)) } != unsafe { nil }
}

fn test_v_realloc_of_the_tail_of_a_block_stays_in_bounds() {
	$if prealloc {
		// Fill the current block up to its last bytes, then grow the tail
		// allocation far beyond the block: copying `n` bytes would read past it.
		free_bytes := int(prealloc_current_chunk_capacity())
		if free_bytes > 32 {
			_ := unsafe { malloc(free_bytes - 32) }
		}
		tail := unsafe { malloc(16) }
		unsafe { vmemset(tail, 3, 16) }
		grown := unsafe { v_realloc(tail, runtime_len(64 << 20)) }
		unsafe {
			assert grown[0] == 3
			assert grown[15] == 3
		}
	}
}
