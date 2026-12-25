// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module internal

#include <stdlib.h>

fn C.arc4random_buf(p &u8, n uint)

// read fills `buffer` with random bytes from the OS.
pub fn read(mut buffer []u8) ! {
	C.arc4random_buf(buffer.data, buffer.len)
}
