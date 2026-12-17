// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

// Keep Unix os consumers independent of the platform headers used by crypto.rand.
fn temp_file_suffix() !string {
	mut source := open('/dev/urandom')!
	defer { source.close() }
	mut bytes := []u8{len: 16}
	if source.read(mut bytes)! != bytes.len {
		return error('os.create_temp_file: incomplete random data')
	}
	return bytes.hex()
}
