module native_fixture

fn C.OpenProcess(desired_access u32, inherit_handle bool, process_id u32) voidptr

const process_query_limited_information = u32(0x1000)
const error_invalid_parameter = u32(87)
const still_active = u32(259)

// process_has_ended reports whether no running process has the id `pid`. It says so only when
// OpenProcess refuses the id as invalid, or the process it opens has an exit code other than
// STILL_ACTIVE (one that exited with 259 reads as running). Access denied and any other failure
// answer false.
fn process_has_ended(pid int) bool {
	if pid <= 0 || pid > max_i32 {
		return false
	}
	handle := C.OpenProcess(process_query_limited_information, false, u32(pid))
	if isnil(handle) {
		return C.GetLastError() == error_invalid_parameter
	}
	defer {
		C.CloseHandle(handle)
	}
	return has_exit_code(handle)
}

// has_exit_code reports whether the process behind `handle` has an exit code other than
// STILL_ACTIVE. It answers false when the handle may not read the exit code.
fn has_exit_code(handle voidptr) bool {
	mut code := u32(0)
	// GetExitCodeProcess writes a DWORD through the pointer; code is one.
	if !C.GetExitCodeProcess(handle, unsafe { &C.DWORD(&code) }) {
		return false
	}
	return code != still_active
}
