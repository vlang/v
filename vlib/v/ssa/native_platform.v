module ssa

// native_platform_constant returns the native runtime constants for the host
// ABI used by direct code generation.
// has_native_platform_constant reports whether the builder knows the value of
// `C.name` for `target` without asking the C compiler.
pub fn has_native_platform_constant(name string, target TargetData) bool {
	if name in ['environ', 'errno', 'FLT_EPSILON', 'DBL_EPSILON'] {
		return true
	}
	native_platform_constant(name, target) or { return false }
	return true
}

fn native_platform_constant(name string, target TargetData) ?i64 {
	if target.is_linux() {
		if target.arch == 'arm64' {
			if value := native_linux_arm64_constant(name) {
				return value
			}
		}
		return native_linux_constant(name)
	}
	return native_darwin_constant(name)
}

// native_linux_arm64_constant returns the value of a constant on Linux arm64 where it is not
// the one that native_linux_constant gives, which is that of Linux amd64. The kernel's
// arch/arm64/include/uapi/asm/fcntl.h gives these two open flags other bits than
// include/uapi/asm-generic/fcntl.h does: the amd64 values are O_DIRECT and O_LARGEFILE there.
fn native_linux_arm64_constant(name string) ?i64 {
	match name {
		'O_DIRECTORY' { return i64(0x4000) }
		'O_NOFOLLOW' { return i64(0x8000) }
		else { return none }
	}
}

fn native_linux_constant(name string) ?i64 {
	match name {
		'PTHREAD_CREATE_JOINABLE', 'PTHREAD_PROCESS_PRIVATE' { return i64(0) }
		'PTHREAD_CREATE_DETACHED', 'PTHREAD_PROCESS_SHARED' { return i64(1) }
		'PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP' { return i64(2) }
		'PATH_MAX' { return i64(4096) }
		'CLOCK_MONOTONIC' { return i64(1) }
		'AT_FDCWD' { return i64(-100) }
		'AT_REMOVEDIR' { return i64(512) }
		'EBADF' { return i64(9) }
		'EIO' { return i64(5) }
		'LOCK_SH' { return i64(1) }
		'LOCK_EX' { return i64(2) }
		'LOCK_NB' { return i64(4) }
		'LOCK_UN' { return i64(8) }
		'MADV_DONTNEED' { return i64(4) }
		'POLLERR' { return i64(8) }
		'POLLHUP' { return i64(16) }
		'SIGCONT' { return i64(18) }
		'SIGPIPE' { return i64(13) }
		'SIG_IGN' { return i64(1) }
		'_SC_AVPHYS_PAGES' { return i64(86) }
		'EAGAIN' { return i64(11) }
		'ETIMEDOUT' { return i64(110) }
		'O_NONBLOCK', 'O_NDELAY' { return i64(2048) }
		'O_ASYNC' { return i64(8192) }
		'O_CREAT' { return i64(64) }
		'O_EXCL' { return i64(128) }
		'O_NOCTTY' { return i64(256) }
		'O_TRUNC' { return i64(512) }
		'O_APPEND' { return i64(1024) }
		'O_DSYNC' { return i64(4096) }
		'O_DIRECTORY' { return i64(65536) }
		'O_NOFOLLOW' { return i64(131072) }
		'O_CLOEXEC' { return i64(524288) }
		'O_SYNC', 'O_FSYNC' { return i64(1052672) }
		'MAP_ANON', 'MAP_ANONYMOUS' { return i64(32) }
		'RTLD_LOCAL' { return i64(0) }
		'RTLD_GLOBAL' { return i64(256) }
		'RAND_MAX' { return i64(2147483647) }
		'FIONREAD' { return i64(21531) }
		'SIGSTOP' { return i64(19) }
		'BRKINT' { return i64(2) }
		'SIG_ERR' { return i64(-1) }
		'WNOHANG' { return i64(1) }
		'TIOCGWINSZ' { return i64(0x5413) }
		'_SC_PAGESIZE', '_SC_PAGE_SIZE' { return i64(30) }
		'_SC_NPROCESSORS_CONF' { return i64(83) }
		'_SC_NPROCESSORS_ONLN' { return i64(84) }
		'_SC_PHYS_PAGES' { return i64(85) }
		else { return native_darwin_constant(name) }
	}
}

// native_darwin_constant resolves macros used by the native compiler's OS runtime.
// These values follow the Darwin ABI and compiler-owned runtime compatibility declarations,
// independently of the bootstrap OS.
fn native_darwin_constant(name string) ?i64 {
	return match name {
		'O_RDONLY', 'F_OK', 'PROT_NONE', 'SEEK_SET', 'CLOCK_REALTIME', 'STDIN_FILENO', 'NULL',
		'memory_order_relaxed', 'PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP' {
			i64(0)
		}
		'O_WRONLY', 'X_OK', 'PROT_READ', 'SEEK_CUR', 'RTLD_LAZY', 'EPERM',
		'PTHREAD_CREATE_JOINABLE', 'POLLIN', 'STDOUT_FILENO', 'FD_CLOEXEC' {
			i64(1)
		}
		'O_RDWR', 'W_OK', 'PROT_WRITE', 'MAP_PRIVATE', 'SEEK_END', 'RTLD_NOW',
		'ENOENT', 'PTHREAD_CREATE_DETACHED', 'PTHREAD_PROCESS_PRIVATE', 'STDERR_FILENO', 'F_SETFD',
		'_IONBF', 'memory_order_acquire', 'BRKINT' {
			i64(2)
		}
		'O_ACCMODE', 'ESRCH', 'memory_order_release' { i64(3) }
		'O_NONBLOCK', 'O_NDELAY', 'R_OK', 'PROT_EXEC', 'RTLD_LOCAL', 'EINTR', 'memory_order_acq_rel' {
			i64(4)
		}
		'memory_order_seq_cst' { i64(5) }
		'CLOCK_MONOTONIC' { i64(6) }
		'O_APPEND', 'RTLD_GLOBAL' { i64(8) }
		'SIGKILL' { i64(9) }
		'ECHILD' { i64(10) }
		'SIGTERM' { i64(15) }
		'ENOMEM' { i64(12) }
		'EACCES' { i64(13) }
		'O_SHLOCK' { i64(16) }
		'EEXIST', 'SIGSTOP' { i64(17) }
		'ENOTDIR' { i64(20) }
		'EINVAL' { i64(22) }
		'_SC_PAGESIZE', '_SC_PAGE_SIZE' { i64(29) }
		'O_EXLOCK', 'EPIPE', 'POLLNVAL' { i64(32) }
		'ERANGE' { i64(34) }
		'EAGAIN' { i64(35) }
		'_SC_NPROCESSORS_CONF' { i64(57) }
		'_SC_NPROCESSORS_ONLN' { i64(58) }
		'ETIMEDOUT' { i64(60) }
		'O_ASYNC' { i64(64) }
		'O_SYNC', 'O_FSYNC', 'S_IWUSR' { i64(128) }
		'_SC_PHYS_PAGES' { i64(200) }
		'O_NOFOLLOW', 'S_IRUSR' { i64(256) }
		'O_CREAT' { i64(512) }
		'O_TRUNC', 'PATH_MAX' { i64(1024) }
		'O_EXCL' { i64(2048) }
		'MAP_ANON', 'MAP_ANONYMOUS', 'S_IFIFO' { i64(4096) }
		'S_IFCHR' { i64(8192) }
		'S_IFDIR' { i64(16384) }
		'S_IFBLK' { i64(24576) }
		'S_IFREG', 'O_EVTONLY' { i64(32768) }
		'S_IFLNK' { i64(40960) }
		'S_IFSOCK' { i64(49152) }
		'S_IFMT' { i64(61440) }
		'O_NOCTTY' { i64(131072) }
		'O_DIRECTORY' { i64(1048576) }
		'O_SYMLINK' { i64(2097152) }
		'O_DSYNC' { i64(4194304) }
		'O_CLOEXEC' { i64(16777216) }
		'RAND_MAX' { i64(2147483647) }
		'EOF', 'MAP_FAILED' { i64(-1) }
		else { return none }
	}
}

// native_errno_addr accesses the host libc's thread-local errno.
fn (mut b Builder) native_errno_addr() ValueID {
	ptr_i32 := b.m.type_store.get_ptr(b.i32_type)
	symbol := if b.m.target.is_linux() { '__errno_location' } else { '__error' }
	if symbol !in b.fn_ids {
		b.register_extern(symbol, ptr_i32, [])
	}
	return b.emit_runtime_call(symbol, ptr_i32, [])
}
