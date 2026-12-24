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
