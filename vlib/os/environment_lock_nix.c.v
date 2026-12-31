@[has_globals]
module os

$if !((freestanding || syscalls) && !(macos && arm64) && !v_bare_system_environment) ? {
	@[typedef]
	struct C.pthread_mutex_t {}

	// os_env_mutex serializes access to the process environment. The C
	// library's getenv/setenv/unsetenv mutate and return pointers into a
	// process-wide table that is not safe to change while another thread
	// reads it.
	@[cinit]
	__global os_env_mutex C.pthread_mutex_t = C.PTHREAD_MUTEX_INITIALIZER

	fn os_env_lock() {
		C.pthread_mutex_lock(&os_env_mutex)
	}

	fn os_env_unlock() {
		C.pthread_mutex_unlock(&os_env_mutex)
	}
} $else {
	fn os_env_lock() {}

	fn os_env_unlock() {}
}
