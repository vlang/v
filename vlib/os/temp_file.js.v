// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

import crypto.rand.internal

fn temp_file_suffix() !string {
	return internal.bytes(16)!.hex()
}
