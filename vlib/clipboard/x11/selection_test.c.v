// vtest build: linux && clipboard_x11_test?
module x11

import os

fn test_selection_failure_and_recovery() ! {
	// Only claim a selection on an isolated test server.
	if os.getenv('V_CLIPBOARD_TEST_DISPLAY') == '' || os.getenv('DISPLAY') != os.getenv('V_CLIPBOARD_TEST_DISPLAY') {
		return
	}
	mut owner := new_clipboard()
	mut reader := new_clipboard()
	defer {
		reader.free()
		owner.free()
	}
	assert owner.check_availability() && reader.check_availability()
	assert owner.set_text('first')
	first := reader.get_text()
	assert first == 'first'
	assert owner.set_text('')
	assert reader.get_text() == ''
	assert owner.set_text('second')
	assert reader.get_text() == 'second'
	assert first == 'first'
	owner.clear()
	assert reader.get_text() == ''
}

fn test_free_releases_clipboard_resources() {
	mut cb := new_clipboard()
	cb.free()
	assert !cb.check_availability()
	assert cb.window == 0
	assert isnil(cb.mutex)
	assert isnil(cb.paste_mu)
	cb.free()
	// The pointer API leaves the outer allocation to the caller.
	unsafe { free(cb) }
}
