// vtest vflags: -autofree -gc none
fn fail(i int) ! {
	return error_with_code('failed ${i}', 5)
}

fn test_ierror_str_with_code() {
	for i in 0 .. 5 {
		fail(i) or {
			s := err.str()
			assert s.contains('failed')
			assert s.contains('code: 5')
		}
	}
}

struct BorrowedMessage {
	text   string
	status int
}

@[manualfree]
fn (e BorrowedMessage) msg() string {
	return e.text
}

fn (e BorrowedMessage) code() int {
	return e.status
}

fn read_message_twice(err IError, expected string) {
	for _ in 0 .. 2 {
		rendered := err.str()
		assert rendered == expected
	}
}

fn test_ierror_str_keeps_borrowed_messages_alive() {
	for code in [0, 7] {
		failure := BorrowedMessage{'borrowed'.repeat(3), code}
		expected := if code == 0 {
			'borrowedborrowedborrowed'
		} else {
			'borrowedborrowedborrowed; code: 7'
		}
		read_message_twice(failure, expected)
		assert failure.text == 'borrowedborrowedborrowed'
	}
}

fn test_ierror_str_keeps_static_message_alive() {
	read_message_twice(BorrowedMessage{'fixed', 9}, 'fixed; code: 9')
	read_message_twice(error_sentinel, 'error')
	assert error_sentinel.msg() == 'error'
}
