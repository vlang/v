// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module internal

// This file is part of the wasm backend's file family, so every backend
// compiles it. The WASI import and the call below only exist on wasm32; other
// targets keep their rand_*.c.v implementation.
$if wasm32 {
	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.random_get(buf &u8, buf_len u32) int
}

// read fills the buffer with entropy from the WASI host's random_get.
pub fn read(mut buffer []u8) ! {
	$if wasm32 {
		if buffer.len == 0 {
			return
		}
		errno := unsafe { WASM.random_get(&buffer[0], u32(buffer.len)) }
		if errno != 0 {
			return error('crypto.rand.read: random_get failed with errno ${errno}')
		}
	} $else {
		_ = buffer
		return error('crypto.rand.read is not implemented on this target')
	}
}
