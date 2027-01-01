module db

// ErrNoRows is the shared error returned by `Driver.exec_one` when a query
// succeeds but returns no rows. All built-in drivers return it, so portable
// callers can tell an empty result from a query failure with
// `err is db.ErrNoRows` instead of inspecting backend-specific messages.
pub struct ErrNoRows {
	Error
}

// msg returns the error message. It never suspends.
@[nosuspend]
pub fn (err ErrNoRows) msg() string {
	return 'db: no rows in result set'
}

// code returns a stable code for ErrNoRows. It never suspends.
@[nosuspend]
pub fn (err ErrNoRows) code() int {
	return 1
}
