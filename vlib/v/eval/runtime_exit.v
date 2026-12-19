module eval

struct RuntimeExit {
	Error
	status int
}

fn (err RuntimeExit) msg() string {
	return 'interpreted program exited with code ${err.status}'
}

// RuntimePanic stops the interpreted program when it calls panic. It propagates through
// `or` blocks like a C panic does.
struct RuntimePanic {
	Error
	message string
}

fn (err RuntimePanic) msg() string {
	return err.message
}

// exit_code returns the status supplied to exit by the last interpreted program.
// A program that returns normally has status zero.
pub fn (e &Eval) exit_code() int {
	return e.runtime_exit_code
}

// panic_message returns the message passed to panic by the last interpreted program, or none
// when the program did not panic.
pub fn (e &Eval) panic_message() ?string {
	return e.runtime_panic_message
}
