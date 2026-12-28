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
