module can

fn test_standard_frame_can_id() {
	f := CanFrame{
		id:   0x123
		data: [u8(1), 2]
	}
	assert f.can_id() == 0x123
}

fn test_extended_frame_can_id() {
	f := CanFrame{
		id:       0x1ABCDEF
		extended: true
	}
	assert f.can_id() == 0x8000_0000 | 0x1ABCDEF
}

fn test_remote_and_error_flags() {
	f := CanFrame{
		id:       0x1
		extended: true
		remote:   true
		error:    true
	}
	assert f.can_id() == 0x8000_0000 | 0x4000_0000 | 0x2000_0000 | 0x1
}

fn test_frame_from_can_id_standard() {
	f := frame_from_can_id(0x123, [u8(7), 8])
	assert f.id == 0x123
	assert !f.extended
	assert !f.remote
	assert !f.error
	assert f.data == [u8(7), 8]
}

fn test_frame_from_can_id_extended() {
	f := frame_from_can_id(0x8000_0000 | 0x1FFFFFFF, [])
	assert f.id == 0x1FFF_FFFF
	assert f.extended
}

fn test_frame_from_can_id_masks_small_and_large_ids() {
	// without the EFF flag only the 11-bit SFF mask applies
	assert frame_from_can_id(0x1234_5678, []).id == 0x678
	// with the EFF flag the 29-bit EFF mask applies
	assert frame_from_can_id(0x8000_0000 | 0xFFFF_FFFF, []).id == 0x1FFF_FFFF
}

fn test_frame_from_can_id_flags() {
	f := frame_from_can_id(0x4000_0000 | 0x2000_0000 | 0x5, [])
	assert f.id == 0x5
	assert f.remote
	assert f.error
	assert !f.extended
}

fn test_frame_from_can_id_copies_data() {
	mut data := [u8(1), 2, 3]
	f := frame_from_can_id(0x1, data)
	data[0] = 9
	assert f.data == [u8(1), 2, 3]
}

fn test_roundtrip_can_id() {
	for f in [
		CanFrame{ id: 0x7FF },
		CanFrame{ id: 0x1FFFFFFF, extended: true },
		CanFrame{ id: 0x42, remote: true },
		CanFrame{ id: 0x10, extended: true, error: true, data: [u8(0xFF)] },
	] {
		back := frame_from_can_id(f.can_id(), f.data)
		assert back.id == f.id
		assert back.extended == f.extended
		assert back.remote == f.remote
		assert back.error == f.error
		assert back.data == f.data
	}
}

fn test_validate_accepts_limits() {
	CanFrame{ id: 0x7FF }.validate()!
	CanFrame{
		id:       0x1FFFFFFF
		extended: true
		data:     [u8(0), 1, 2, 3, 4, 5, 6, 7]
	}.validate()!
}

fn test_validate_rejects_standard_id_overflow() {
	if _ := CanFrame{ id: 0x800 }.validate() {
		assert false, 'a standard id above 0x7FF must be rejected'
	} else {
		assert err.msg().contains('standard id')
	}
}

fn test_validate_rejects_extended_id_overflow() {
	if _ := CanFrame{
		id:       0x2000_0000
		extended: true
	}.validate() {
		assert false, 'an extended id above 0x1FFFFFFF must be rejected'
	} else {
		assert err.msg().contains('extended id')
	}
}

fn test_validate_rejects_long_payload() {
	if _ := CanFrame{
		id:   1
		data: [u8(0), 1, 2, 3, 4, 5, 6, 7, 8]
	}.validate() {
		assert false, 'a payload above 8 bytes must be rejected'
	} else {
		assert err.msg().contains('classic CAN limit')
	}
}

fn test_unopened_bus_has_no_descriptor() {
	bus := Bus{}
	assert bus.fd == -1
}

fn test_error_class_mask_without_extended_flag() ! {
	frame := frame_from_can_id(0x3fff_ffff, [])
	assert frame.error
	assert !frame.extended
	assert frame.id == 0x1fff_ffff
	frame.validate()!
	assert frame.can_id() == 0x3fff_ffff
}

fn test_unopened_bus_operations() {
	mut bus := Bus{}
	closed := $if linux { 'can: bus is closed' } $else { 'can: only Linux SocketCAN is supported' }
	if _ := bus.send(CanFrame{}) {
		assert false
	} else {
		assert err.msg() == closed
	}
	if _ := bus.receive() {
		assert false
	} else {
		assert err.msg() == closed
	}
	if _ := bus.close() {
		assert false
	} else {
		$if linux {
			assert err.msg() == 'can: bus is already closed'
		} $else {
			assert err.msg() == closed
		}
	}
}

fn test_open_fails_with_a_clear_error() {
	$if linux {
		// No CAN hardware is available in the test environment; an unknown
		// interface must still fail with a can-prefixed error.
		if _ := open('definitely-not-a-can-interface') {
			assert false, 'open must fail for an unknown interface'
		} else {
			assert err.msg().starts_with('can:')
		}
	} $else {
		if _ := open('can0') {
			assert false, 'open must fail outside Linux'
		} else {
			assert err.msg() == 'can: only Linux SocketCAN is supported'
		}
	}
}
