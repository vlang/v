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
