module eval

struct RuntimeExit {
	Error
	status int
}

fn (err RuntimeExit) msg() string {
	return 'interpreted program exited with code ${err.status}'
}

// exit_code returns the status supplied to exit by the last interpreted program.
// A program that returns normally has status zero.
pub fn (e &Eval) exit_code() int {
	return e.runtime_exit_code
}

// exit_status reports whether the last interpreted program called exit, and its status.
// Unlike exit_code, it distinguishes exit(0) from a normal return.
pub fn (e &Eval) exit_status() (bool, int) {
	return e.runtime_exited, e.runtime_exit_code
}
