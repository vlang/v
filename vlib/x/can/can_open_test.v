module can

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
