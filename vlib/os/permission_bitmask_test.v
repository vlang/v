// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

fn test_file_permission_bitmask() {
	assert FilePermission{}.bitmask() == 0
	assert FilePermission{ read: true }.bitmask() == 4
	assert FilePermission{ write: true }.bitmask() == 2
	assert FilePermission{ execute: true }.bitmask() == 1
	assert FilePermission{ read: true, execute: true }.bitmask() == 5
	assert FilePermission{ read: true, write: true, execute: true }.bitmask() == 7
}

fn test_file_mode_bitmask_is_the_owner_group_others_mask() {
	assert FileMode{}.bitmask() == 0
	mode := FileMode{
		owner:  FilePermission{ read: true, write: true, execute: true }
		group:  FilePermission{ read: true, execute: true }
		others: FilePermission{ read: true }
	}
	// 7 for the owner, 5 for the group and 4 for the others: 0o754, a mask that
	// os.chmod accepts directly.
	assert mode.bitmask() == 0o754
	assert FileMode{
		owner:  FilePermission{ read: true, write: true }
		group:  FilePermission{ read: true, write: true }
		others: FilePermission{ read: true, write: true }
	}.bitmask() == 0o666
}
