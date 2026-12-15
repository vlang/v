module i2c

fn assert_address_ok(address u8) {
	if _ := validate_address(address) {
		assert true
	} else {
		assert false, 'expected 0x${address:02x} to be accepted: ${err.msg()}'
	}
}

fn assert_address_error(address u8, expected_fragment string) {
	if _ := validate_address(address) {
		assert false, 'expected 0x${address:02x} to be rejected'
	} else {
		assert err.msg().contains(expected_fragment), 'unexpected error for 0x${address:02x}: ${err.msg()}'
	}
}

fn assert_transfer_ok(write []u8, read_len int) {
	if _ := validate_transfer(write, read_len) {
		assert true
	} else {
		assert false, 'expected transfer (${write.len}, ${read_len}) to be accepted: ${err.msg()}'
	}
}

fn assert_transfer_error(write []u8, read_len int, expected_fragment string) {
	if _ := validate_transfer(write, read_len) {
		assert false, 'expected transfer (${write.len}, ${read_len}) to be rejected'
	} else {
		assert err.msg().contains(expected_fragment), 'unexpected error: ${err.msg()}'
	}
}

fn test_validate_address_accepts_usable_7bit_addresses() {
	for address in [u8(0x03), u8(0x08), u8(0x50), u8(0x77)] {
		assert_address_ok(address)
	}
}

fn test_validate_address_rejects_reserved_low_addresses() {
	for address in [u8(0x00), u8(0x01), u8(0x02)] {
		assert_address_error(address, 'reserved')
	}
}

fn test_validate_address_rejects_high_addresses() {
	for address in [u8(0x78), u8(0x7f), u8(0xff)] {
		assert_address_error(address, 'not a 7-bit address')
	}
}

fn test_transfer_message_count() {
	assert transfer_message_count(1, 0) == 1
	assert transfer_message_count(0, 1) == 1
	assert transfer_message_count(1, 1) == 2
	assert transfer_message_count(0, 0) == 0
}

fn test_validate_transfer_accepts_write_only() {
	assert_transfer_ok([u8(0x01), 0x02], 0)
}

fn test_validate_transfer_accepts_read_only() {
	assert_transfer_ok([]u8{}, 4)
}

fn test_validate_transfer_accepts_write_then_read() {
	assert_transfer_ok([u8(0x01)], 2)
}

fn test_validate_transfer_accepts_max_message_length() {
	assert_transfer_ok([]u8{len: int(max_transfer_len)}, 0)
	assert_transfer_ok([]u8{}, int(max_transfer_len))
}

fn test_validate_transfer_rejects_empty_transfer() {
	assert_transfer_error([]u8{}, 0, 'needs a write buffer')
}

fn test_validate_transfer_rejects_negative_read_length() {
	assert_transfer_error([u8(0x01)], -1, 'must not be negative')
}

fn test_validate_transfer_rejects_oversized_write() {
	assert_transfer_error([]u8{len: int(max_transfer_len) + 1}, 0, 'exceeds')
}

fn test_validate_transfer_rejects_oversized_read() {
	assert_transfer_error([]u8{}, int(max_transfer_len) + 1, 'exceeds')
}

fn test_read_reg_rejects_non_positive_length() {
	mut bus := Bus{}
	for len in [0, -1] {
		if _ := bus.read_reg(0x50, 0x00, len) {
			assert false, 'expected length ${len} to be rejected'
		} else {
			assert err.msg().contains('must be positive'), err.msg()
		}
	}
}

fn test_write_reg_validates_address_before_io() {
	mut bus := Bus{}
	if _ := bus.write_reg(0x00, 0x01, [u8(0x00)]) {
		assert false, 'expected the reserved address to be rejected'
	} else {
		assert err.msg().contains('reserved'), err.msg()
	}
}

fn test_open_rejects_empty_path() {
	if _ := open('') {
		assert false, 'expected an empty path to be rejected'
	} else {
		assert err.msg().contains('must not be empty'), err.msg()
	}
}

fn test_open_error_path() {
	$if linux {
		// There is no I2C hardware in the test environment, so a missing device
		// must fail cleanly instead of crashing.
		if _ := open('/dev/v-i2c-does-not-exist') {
			assert false, 'expected opening a missing device to fail'
		} else {
			assert err.msg().contains('cannot open'), err.msg()
		}
	} $else {
		if _ := open('/dev/i2c-1') {
			assert false, 'expected open to be unsupported on this platform'
		} else {
			assert err.msg().contains('only Linux'), err.msg()
		}
	}
}

fn test_close_unopened_bus() {
	mut bus := Bus{}
	if _ := bus.close() {
		assert false, 'expected closing an unopened bus to fail'
	} else {
		$if linux {
			assert err.msg().contains('already closed'), err.msg()
		} $else {
			assert err.msg().contains('only Linux'), err.msg()
		}
	}
}

fn test_incomplete_transfer() ! {
	check_transfer_count(2, 2)!
	for count in [0, 1] {
		check_transfer_count(count, 2) or {
			assert err.msg().contains('incomplete transfer')
			continue
		}
		assert false
	}
}

fn test_single_message_transfer_count() ! {
	check_transfer_count(1, 1)!
	check_transfer_count(0, 1) or {
		assert err.msg().contains('completed 0 of 1')
		return
	}
	assert false, 'zero completed messages must fail a single-message transfer'
}
