// vtest vflags: -gc none
struct SmartcastTextError {
	text string
}

fn (e SmartcastTextError) msg() string {
	return e.text
}

fn (e SmartcastTextError) code() int {
	return 1
}

fn fail_with_text_error() ! {
	return SmartcastTextError{'failed'}
}

fn test_free_smartcast_error_without_concrete_free_method() {
	mut freed := false
	fail_with_text_error() or {
		if err is SmartcastTextError {
			assert err.text == 'failed'
			unsafe { err.free() }
			freed = true
		}
	}
	assert freed
}

fn test_free_error_without_smartcast() {
	mut freed := false
	fail_with_text_error() or {
		unsafe { err.free() }
		freed = true
	}
	assert freed
}
