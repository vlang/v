// vtest vflags: -autofree -gc none
// https://github.com/vlang/v/issues/35530: appending a borrowed array parameter
// to a local that is returned copies the element bytes, so the elements need
// independent owners before the caller frees both arrays.

fn joined(held []string) []string {
	mut row := []string{}
	row << held
	return row
}

fn test_returned_array_appended_parameter_is_independent() {
	held := ['h3']
	r := joined(held)
	assert r == ['h3']
	assert held == ['h3']
}
