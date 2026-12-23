// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module internal

fn C.setvbuf(stream &C.FILE, buffer &char, mode i32, size uint) i32

// read fills `buffer` with random bytes from /dev/urandom, on the systems without
// a dedicated implementation, like Haiku or Emscripten. It needs a free file descriptor.
pub fn read(mut buffer []u8) ! {
	if buffer.len == 0 {
		return
	}
	source := C.fopen(c'/dev/urandom', c'rb')
	if source == unsafe { nil } {
		return error('crypto.rand.read: can not open /dev/urandom')
	}
	// Without a stdio buffer, no random bytes are left behind in freed memory.
	C.setvbuf(source, unsafe { nil }, C._IONBF, 0)
	bytes_read := C.fread(buffer.data, 1, uint(buffer.len), source)
	C.fclose(source)
	if bytes_read != uint(buffer.len) {
		return &ReadError{}
	}
}
