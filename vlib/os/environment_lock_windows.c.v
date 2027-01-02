@[has_globals]
module os

// os_env_lock serializes access to the process environment. The C library's
// _wgetenv/_wputenv and GetEnvironmentStringsW use a process-wide table that
// is not safe to change while another thread reads it.
@[cinit]
__global os_env_mutex C.SRWLOCK = C.SRWLOCK_INIT

fn os_env_lock() {
	C.AcquireSRWLockExclusive(&os_env_mutex)
}

fn os_env_unlock() {
	C.ReleaseSRWLockExclusive(&os_env_mutex)
}
