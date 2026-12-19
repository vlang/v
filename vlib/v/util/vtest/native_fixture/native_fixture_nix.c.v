module native_fixture

// process_has_ended reports whether no process has the id `pid`. Only kill()'s ESRCH says so;
// success, EPERM (another account's process) and any other failure all answer false.
fn process_has_ended(pid int) bool {
	if pid <= 0 || pid > max_i32 {
		return false
	}
	// Signal 0 sends nothing: kill() only checks that the process exists and may be signalled.
	return C.kill(i32(pid), 0) != 0 && C.errno == C.ESRCH
}
