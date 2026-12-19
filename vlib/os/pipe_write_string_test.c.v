// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

fn test_write_string_roundtrips_through_a_pipe() {
	mut p := pipe()!
	defer {
		p.close()
	}
	payload := 'hello pipe'
	assert p.write_string(payload)! == payload.len
	mut buf := []u8{len: payload.len}
	assert p.read(mut buf)! == payload.len
	assert buf.bytestr() == payload
}
