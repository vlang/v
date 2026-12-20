module builtin

// bf.v is the Linux member of the uniform freestanding os-syscall surface
// (`bf_*`): the os module calls these on every freestanding target, and each
// *_bare directory shapes its own kernel ABI into the same signatures with
// errno values normalized to the Linux numbers. Definitions are visible only
// in freestanding builds, because the driver adds *_bare directories just for
// those (and for the non-C backends, builtin/freestanding.c.v mirrors the same
// surface natively). Every wrapper sits on linux_bare's private sys_* entry
// points, reuses its errno decode, and retries nothing: interrupted syscalls
// restart inside bb_read/bf_write/bf_nanosleep where the callers of zstd
// expect it, so the checker sees plain errno values.

$if freestanding || syscalls {

	// Linux syscall numbers, per architecture. arm64 (asm-generic) has no legacy
	// path calls: mkdir, unlink, rmdir, rename and readlink take their *at forms there,
	// which the functions below select with $if arm64.
	$if arm64 {
		const bf_nr_read = u64(63)
		const bf_nr_fcntl = u64(25)
		const bf_nr_clock_gettime = u64(113)
		const bf_nr_write = u64(64)
		const bf_nr_close = u64(57)
		const bf_nr_lseek = u64(62)
		const bf_nr_openat = u64(56)
		const bf_nr_getdents64 = u64(61)
		const bf_nr_statx = u64(291)
		const bf_nr_getcwd = u64(17)
		const bf_nr_chdir = u64(49)
		const bf_nr_nanosleep = u64(101)
		const bf_nr_mkdirat = u64(34)
		const bf_nr_unlinkat = u64(35)
		const bf_nr_renameat = u64(38)
		const bf_nr_readlinkat = u64(78)
		const bf_nr_ftruncate = u64(46)
		const bf_nr_fchmodat = u64(53)
		const bf_nr_ioctl = u64(29)
		const bf_nr_thr_self = u64(178)
		const bf_nr_getppid = u64(173)
		const bf_nr_uname = u64(160)
		const bf_nr_statfs = u64(43)
		const bf_nr_clone = u64(220) // arm64 has no fork: clone(SIGCHLD, 0, 0, 0, 0)
		const bf_nr_execve = u64(221)
		const bf_nr_wait4 = u64(260)
		const bf_nr_pipe2 = u64(59)
		const bf_nr_dup3 = u64(24)
		const bf_nr_kill = u64(129)
		const bf_nr_setpgid = u64(154)
		const bf_nr_setsid = u64(157)
		const bf_nr_exit_group = u64(94)
	} $else $if i386 {
		// i386 (int 0x80) numbers, from arch/x86/entry/syscalls/syscall_32.tbl.
		// lseek, ftruncate and clock_gettime use their 64-bit forms below.
		const bf_nr_read = u64(3)
		const bf_nr_fcntl = u64(221) // fcntl64
		const bf_nr_clock_gettime = u64(403) // clock_gettime64
		const bf_nr_clock_gettime32 = u64(265)
		const bf_nr_write = u64(4)
		const bf_nr_close = u64(6)
		const bf_nr_lseek = u64(19) // 32-bit offset; bf_lseek uses _llseek for 64-bit
		const bf_nr_llseek = u64(140)
		const bf_nr_openat = u64(295)
		const bf_nr_getdents64 = u64(220)
		const bf_nr_statx = u64(383)
		const bf_nr_getcwd = u64(183)
		const bf_nr_chdir = u64(12)
		const bf_nr_nanosleep = u64(162)
		const bf_nr_mkdir = u64(39)
		const bf_nr_unlink = u64(10)
		const bf_nr_rmdir = u64(40)
		const bf_nr_rename = u64(38)
		const bf_nr_readlink = u64(85)
		const bf_nr_ftruncate64 = u64(194)
		const bf_nr_fchmodat = u64(306)
		const bf_nr_ioctl = u64(54)
		const bf_nr_thr_self = u64(224)
		const bf_nr_getppid = u64(64)
		const bf_nr_uname = u64(122)
		const bf_nr_statfs = u64(99)
		const bf_nr_fork = u64(2)
		const bf_nr_execve = u64(11)
		const bf_nr_wait4 = u64(114)
		const bf_nr_pipe2 = u64(331)
		const bf_nr_dup3 = u64(330)
		const bf_nr_kill = u64(37)
		const bf_nr_setpgid = u64(57)
		const bf_nr_setsid = u64(66)
		const bf_nr_exit_group = u64(252)
	} $else {
		const bf_nr_read = u64(0)
		const bf_nr_fcntl = u64(72)
		const bf_nr_clock_gettime = u64(228)
		const bf_nr_write = u64(1)
		const bf_nr_close = u64(3)
		const bf_nr_lseek = u64(8)
		const bf_nr_openat = u64(257)
		const bf_nr_getdents64 = u64(217)
		const bf_nr_statx = u64(332)
		const bf_nr_getcwd = u64(79)
		const bf_nr_chdir = u64(80)
		const bf_nr_nanosleep = u64(35)
		const bf_nr_mkdir = u64(83)
		const bf_nr_unlink = u64(87)
		const bf_nr_rmdir = u64(84)
		const bf_nr_rename = u64(82)
		const bf_nr_readlink = u64(89)
		const bf_nr_ftruncate = u64(77)
		const bf_nr_fchmodat = u64(268)
		const bf_nr_ioctl = u64(16)
		const bf_nr_thr_self = u64(186)
		const bf_nr_getppid = u64(110)
		const bf_nr_uname = u64(63)
		const bf_nr_statfs = u64(137)
		const bf_nr_fork = u64(57)
		const bf_nr_execve = u64(59)
		const bf_nr_wait4 = u64(61)
		const bf_nr_pipe2 = u64(293)
		const bf_nr_dup3 = u64(292)
		const bf_nr_kill = u64(62)
		const bf_nr_setpgid = u64(109)
		const bf_nr_setsid = u64(112)
		const bf_nr_exit_group = u64(231)
	}

	const bf_at_fdcwd = u32(4294967196) // -100 as u32, seen by the kernel register
	const bf_at_removedir = u64(0x200) // AT_REMOVEDIR, for unlinkat on arm64

	// bf_futex_wait blocks while an aligned word equals expected. timeout_ns is
	// relative; negative values wait indefinitely. The word must remain alive
	// until every waiter returns. The wait is process-private and may return
	// spuriously. Publish changes with atomic accesses before waking waiters.
	// Its normalized error is 0, EINTR(4), EAGAIN(11), ETIMEDOUT(110),
	// or another kernel error. It does not change either errno state.
	pub fn bf_futex_wait(word &u32, expected u32, timeout_ns i64) int {
		mut duration := FSysTimespec{}
		mut timeout := unsafe { nil }
		if timeout_ns >= 0 {
			duration.tv_sec = isize(timeout_ns / 1_000_000_000)
			duration.tv_nsec = isize(timeout_ns % 1_000_000_000)
			timeout = voidptr(&duration)
		}
		rc := bf_futex_raw(word, 128, expected, timeout, unsafe { nil }, 0)
		return if rc < 0 { int(-rc) } else { 0 }
	}

	// bf_futex_wake wakes at most count process-private waiters on an aligned
	// word, returning the number woken and a normalized error. It does not change
	// either errno state. Pass a positive count; the word must remain alive.
	pub fn bf_futex_wake(word &u32, count int) (int, int) {
		if count <= 0 || count > 0x7fffffff {
			return -1, 22
		}
		rc := bf_futex_raw(word, 129, u32(count), unsafe { nil }, unsafe { nil }, 0)
		if rc < 0 {
			return -1, int(-rc)
		}
		return int(rc), 0
	}

	// bf_signed reads a raw sys_callN result as the kernel's signed return value.
	// On i386 sys_callN returns a 32-bit register, which reaches the u64 parameter
	// zero extended, so -errno must be sign extended back from 32 bits.
	@[inline; no_profile; no_trace]
	fn bf_signed(rc u64) i64 {
		$if i386 {
			return i64(i32(u32(rc)))
		} $else {
			return i64(rc)
		}
	}

	// The idea here is to ride linux_bare: sys_callN are this build's asm
	// trampolines. Their errno returns in kernel form; bf_ semantics accept both
	// so that the os routes never open the errno question again.
	@[no_profile; no_trace]
	fn bf_split_int(rc u64) (int, int) {
		v := bf_signed(rc)
		if v < 0 {
			return -1, int(-v)
		}
		return int(v), 0
	}

	// bf_last_errno_cell stores the last error the bf wrappers normalized,
	// the freestanding reading for os.last_error and the SSA errno access.
	__global bf_last_errno_cell = int(0)

	pub fn bf_last_errno() int {
		return bf_last_errno_cell
	}
	@[no_profile; no_trace]
	fn bf_errno_of(rc u64) int {
		v := bf_signed(rc)
		e := if v < 0 { int(-v) } else { 0 }
		bf_last_errno_cell = e
		return e
	}

	@[no_profile; no_trace]
	fn bf_descriptor_control(fd int, command int, value int) (int, int) {
		return bf_split_int(sys_call3(bf_nr_fcntl, u64(fd), u64(command), u64(value)))
	}

	fn bf_clock_tai(stamp &FSysTaiTimespec) int {
		$if i386 {
			// clock_gettime64 fills the 64-bit timespec; kernels before 5.1 only
			// have the 32-bit form, whose result is widened here.
			err := bf_errno_of(sys_call2(bf_nr_clock_gettime, 11, u64(stamp)))
			if err != 38 { // ENOSYS
				return err
			}
			mut old := [i32(0), i32(0)]!
			old_err := bf_errno_of(sys_call2(bf_nr_clock_gettime32, 11, u64(voidptr(&old[0]))))
			if old_err == 0 {
				unsafe {
					*stamp = FSysTaiTimespec{i64(old[0]), i64(old[1])}
				}
			}
			return old_err
		} $else {
			return bf_errno_of(sys_call2(bf_nr_clock_gettime, 11, u64(stamp)))
		}
	}

	@[no_profile; no_trace]
	pub fn bf_openat(path &u8, flags u64, mode u64) (int, int) {
		$if i386 {
			// O_LARGEFILE, which 64-bit kernels imply, lets i386 reach offsets past 2 GiB.
			return bf_split_int(sys_call4(bf_nr_openat, u64(bf_at_fdcwd), u64(path), flags | 0o100000,
				mode))
		} $else {
			return bf_split_int(sys_call4(bf_nr_openat, u64(bf_at_fdcwd), u64(path), flags, mode))
		}
	}

	// bf_read keeps the read going through EINTR (signal handlers, futex wakeups),
	// which bare zstd expects.
	// O_DIRECTORY is 0o200000 on amd64, but 0o40000 on arm64, where 0o200000
	// is O_DIRECT (rejected with EINVAL by tmpfs).
	const bf_o_directory = $if arm64 { u64(0o40000) } $else { u64(0o200000) }

	// bf_openat_dir opens `path` as a directory (O_DIRECTORY) for bf_readdir.
	pub fn bf_openat_dir(path &u8) (int, int) {
		return bf_openat(path, bf_o_directory, u64(0)) // O_RDONLY is 0
	}

	pub fn bf_read(fd int, buf &u8, count int) (int, int) {
		for {
			nr, e := bf_split_int(sys_call3(bf_nr_read, u64(fd), u64(buf), u64(count)))
			if e == 4 { // EINTR
				continue
			}
			return nr, e
		}
	}

	@[no_profile; no_trace]
	pub fn bf_write(fd int, buf &u8, count int) (int, int) {
		for {
			nw, e := bf_split_int(sys_call3(bf_nr_write, u64(fd), u64(buf), u64(count)))
			if e == 4 { // EINTR
				continue
			}
			return nw, e
		}
	}

	@[no_profile; no_trace]
	pub fn bf_close(fd int) int {
		return bf_errno_of(sys_call1(bf_nr_close, u64(fd)))
	}

	pub fn bf_lseek(fd int, offset i64, whence i64) (i64, int) {
		$if i386 {
			// _llseek takes the offset as high and low halves and stores the
			// 64-bit result, so files past 2 GiB keep working.
			mut result := i64(0)
			rc := sys_call5(bf_nr_llseek, u64(fd), u64(offset) >> 32, u64(offset) & 0xffffffff,
				u64(voidptr(&result)), u64(whence))
			v := bf_signed(rc)
			if v < 0 {
				return i64(-1), int(-v)
			}
			return result, 0
		} $else {
			rc := sys_call3(bf_nr_lseek, u64(fd), u64(offset), u64(whence))
			v := i64(rc)
			if v < 0 {
				return i64(-1), int(-v)
			}
			return v, 0
		}
	}

	pub fn bf_getcwd(buf &u8, size int) (int, int) {
		rc := sys_call2(bf_nr_getcwd, u64(buf), u64(size))
		return bf_split_int(rc)
	}

	@[no_profile; no_trace]
	pub fn bf_chdir(path string) int {
		return bf_errno_of(sys_call1(bf_nr_chdir, u64(path.str)))
	}

	pub fn bf_mkdir(path string, mode u64) int {
		$if arm64 {
			return bf_errno_of(sys_call3(bf_nr_mkdirat, u64(bf_at_fdcwd), u64(path.str), mode))
		} $else {
			return bf_errno_of(sys_call2(bf_nr_mkdir, u64(path.str), mode))
		}
	}

	pub fn bf_unlink(path string) int {
		$if arm64 {
			return bf_errno_of(sys_call3(bf_nr_unlinkat, u64(bf_at_fdcwd), u64(path.str), 0))
		} $else {
			return bf_errno_of(sys_call1(bf_nr_unlink, u64(path.str)))
		}
	}

	pub fn bf_rmdir(path string) int {
		$if arm64 {
			return bf_errno_of(sys_call3(bf_nr_unlinkat, u64(bf_at_fdcwd), u64(path.str), bf_at_removedir))
		} $else {
			return bf_errno_of(sys_call1(bf_nr_rmdir, u64(path.str)))
		}
	}

	pub fn bf_rename(src string, dst string) int {
		$if arm64 {
			return bf_errno_of(sys_call4(bf_nr_renameat, u64(bf_at_fdcwd), u64(src.str),
				u64(bf_at_fdcwd), u64(dst.str)))
		} $else {
			return bf_errno_of(sys_call2(bf_nr_rename, u64(src.str), u64(dst.str)))
		}
	}

	pub fn bf_readlink(path string, buf &u8, size int) (int, int) {
		$if arm64 {
			return bf_split_int(sys_call4(bf_nr_readlinkat, u64(bf_at_fdcwd), u64(path.str),
				u64(buf), u64(size)))
		} $else {
			rc := sys_call3(bf_nr_readlink, u64(path.str), u64(buf), u64(size))
			return bf_split_int(rc)
		}
	}

	pub fn bf_fchmodat(path string, mode u64) int {
		return bf_errno_of(sys_call3(bf_nr_fchmodat, u64(bf_at_fdcwd), u64(path.str), mode))
	}

	pub fn bf_truncate(path string, len u64) int {
		fd, e := bf_openat(path.str, u64(1), u64(0)) // O_WRONLY
		if e != 0 {
			return e
		}
		$if i386 {
			// ftruncate64 takes the length as low and high halves.
			rc := bf_errno_of(sys_call3(bf_nr_ftruncate64, u64(fd), len & 0xffffffff, len >> 32))
			bf_close(fd)
			return rc
		} $else {
			rc := bf_errno_of(sys_call2(bf_nr_ftruncate, u64(fd), len))
			bf_close(fd)
			return rc
		}
	}

	// FSysTimespec matches the kernel's C `long` timespec that nanosleep and futex
	// take: 64-bit fields on amd64 and arm64, 32-bit fields on i386.
	struct FSysTimespec {
		tv_sec  isize
		tv_nsec isize
	}

	// bf_nanosleep sleeps `ms` milliseconds, restarting on EINTR with the kernel
	// remainder (Zig's handling; an interrupted sleep never reaches callers).
	pub fn bf_nanosleep(ms i64) int {
		mut req := FSysTimespec{isize(ms / 1000), isize(1_000_000 * (ms % 1000))}
		mut rem := FSysTimespec{}
		for {
			v := bf_signed(sys_call2(bf_nr_nanosleep, u64(voidptr(&req)), u64(voidptr(&rem))))
			if v < 0 {
				e := int(-v)
				if e == 4 { // EINTR
					req.tv_sec = rem.tv_sec
					req.tv_nsec = rem.tv_nsec
					continue
				}
				return e
			}
			return 0
		}
	}

	pub fn bf_getpid() int {
		return sys_getpid()
	}

	@[no_profile; no_trace]
	pub fn bf_gettid() u64 {
		return sys_call0(bf_nr_thr_self)
	}

	pub fn bf_getppid() int {
		rc := sys_call1(bf_nr_getppid, 0)
		if bf_signed(rc) < 0 {
			bf_last_errno_cell = int(-bf_signed(rc))
			return -1
		}
		return int(rc)
	}

	// bf_ret_int turns a raw Linux syscall result into the libc convention: the
	// value, or -1 with the errno cell set.
	fn bf_ret_int(rc u64) int {
		if bf_signed(rc) < 0 && bf_signed(rc) > -4096 {
			bf_last_errno_cell = int(-bf_signed(rc))
			return -1
		}
		return int(rc)
	}

	// bf_fork forks the process: the child's pid in the parent, 0 in the child,
	// -1 with the errno cell set on failure.
	pub fn bf_fork() int {
		pid, err := bf_fork_result()
		if err != 0 {
			bf_last_errno_cell = err
			return -1
		}
		return pid
	}

	// bf_fork_result forks without sharing its error through the errno cell.
	// It returns the child pid in the parent, zero in the child, or (-1, errno).
	@[no_profile; no_trace]
	pub fn bf_fork_result() (int, int) {
		$if arm64 {
			return bf_split_int(sys_call5(bf_nr_clone, 17, 0, 0, 0, 0)) // SIGCHLD
		} $else {
			return bf_split_int(sys_call0(bf_nr_fork))
		}
	}

	// bf_execve replaces the process image; it only returns on failure (-1).
	pub fn bf_execve(path &char, argv voidptr, envp voidptr) int {
		result, err := bf_execve_result(path, argv, envp)
		if err != 0 {
			bf_last_errno_cell = err
			return -1
		}
		return result
	}

	// bf_execve_result replaces the process image, returning (-1, errno) only
	// on failure. argv and envp must point to NUL-terminated pointer vectors.
	@[no_profile; no_trace]
	pub fn bf_execve_result(path &char, argv voidptr, envp voidptr) (int, int) {
		return bf_split_int(sys_call3(bf_nr_execve, u64(path), u64(argv), u64(envp)))
	}

	// bf_wait4 waits for child `pid`, storing its wait status and, when `rusage`
	// is not nil, its resource usage. `options` takes the Linux W* values, passed
	// through unchanged as the libc wait4 of a hosted build does.
	pub fn bf_wait4(pid int, status &int, options int, rusage voidptr) int {
		// The kernel writes a C int, while the public V status remains a V int.
		mut kernel_status := i32(0)
		result, err := bf_wait4_result(pid, &kernel_status, options, rusage)
		if err != 0 {
			bf_last_errno_cell = err
			return -1
		}
		if result > 0 && status != unsafe { nil } {
			unsafe { *status = int(kernel_status) }
		}
		return result
	}

	// bf_wait4_result waits with exact 32-bit kernel status storage and returns
	// (pid, errno). WNOHANG may return (0, 0). It does not change the errno cell.
	@[no_profile; no_trace]
	pub fn bf_wait4_result(pid int, status &i32, options int, rusage voidptr) (int, int) {
		return bf_split_int(sys_call4(bf_nr_wait4, u64(i64(pid)), u64(status),
			u64(i64(options)), u64(rusage)))
	}

	// bf_pipe_cloexec creates a pipe in two C-int slots with CLOEXEC set atomically.
	// It returns zero or a normalized errno without changing the errno cell.
	pub fn bf_pipe_cloexec(fds &i32) int {
		_, err := bf_split_int(sys_call2(bf_nr_pipe2, u64(fds), 0x80000))
		return err
	}

	// bf_dup_cloexec duplicates fd into the lowest free descriptor >= minimum.
	// The new descriptor has CLOEXEC set atomically; errors are returned directly.
	pub fn bf_dup_cloexec(fd int, minimum int) (int, int) {
		return bf_descriptor_control_retry(fd, 1030, minimum) // F_DUPFD_CLOEXEC
	}

	// bf_dup2 duplicates oldfd to newfd, clearing CLOEXEC unless both are equal.
	// It returns zero or errno; equal descriptors are still checked for validity.
	@[no_profile; no_trace]
	pub fn bf_dup2(oldfd int, newfd int) int {
		if oldfd == newfd {
			_, err := bf_descriptor_control_retry(oldfd, 1, 0) // F_GETFD
			return err
		}
		_, err := bf_split_int(sys_call3(bf_nr_dup3, u64(oldfd), u64(newfd), 0))
		return err
	}

	// bf_setpgid changes the process group and returns zero or a normalized errno.
	@[no_profile; no_trace]
	pub fn bf_setpgid(pid int, pgid int) int {
		_, err := bf_split_int(sys_call2(bf_nr_setpgid, u64(i64(pid)), u64(i64(pgid))))
		return err
	}

	// bf_setsid starts a new session led by the caller and returns zero or a normalized errno.
	@[no_profile; no_trace]
	pub fn bf_setsid() int {
		_, err := bf_split_int(sys_call0(bf_nr_setsid))
		return err
	}

	// bf_kill sends a signal to a process or group and returns zero or errno.
	@[no_profile; no_trace]
	pub fn bf_kill(pid int, signal int) int {
		_, err := bf_split_int(sys_call2(bf_nr_kill, u64(i64(pid)), u64(signal)))
		return err
	}

	// bf_exit terminates immediately, without running allocator or exit callbacks.
	@[no_profile; no_trace; noreturn]
	pub fn bf_exit(status int) {
		sys_call1(bf_nr_exit_group, u64(i64(status)))
		for {}
	}

	// bf_uname fills the linux utsname layout: six NUL-gapped char fields of
	// 65 bytes each (sysname, nodename, release, version, machine, domainname).
	pub fn bf_uname(buf &u8) int {
		rc := sys_call1(bf_nr_uname, u64(buf))
		if bf_signed(rc) < 0 {
			bf_last_errno_cell = int(-bf_signed(rc))
			return -1
		}
		return int(rc)
	}

	// bf_statfs fills the linux `struct statfs` for `path`.
	pub fn bf_statfs(path string, buf &u8) int {
		rc := sys_call2(bf_nr_statfs, u64(path.str), u64(buf))
		if bf_signed(rc) < 0 {
			bf_last_errno_cell = int(-bf_signed(rc))
			return -1
		}
		return int(rc)
	}

	// FSysStatx matches `struct statx` from linux/stat.h, 0x100 bytes on amd64 and
	// arm64; os decodes FSysStat out of it below.
	struct FSysStatx {
		mask            u32
		blksize         u32
		attributes      u64
		nlink           u32
		uid             u32
		gid             u32
		mode            u16
		spare0          u8
		ino             u64
		size            u64
		blocks          u64
		attributes_mask u64
		atime_sec       i64
		atime_nsec      u32
		atime_pad       u32
		btime_sec       i64
		btime_nsec      u32
		btime_pad       u32
		ctime_sec       i64
		ctime_nsec      u32
		ctime_pad       u32
		mtime_sec       i64
		mtime_nsec      u32
		mtime_pad       u32
		rdev_major      u32
		rdev_minor      u32
		dev_major       u32
		dev_minor       u32
		spare2          [14]u64
	}

	// bf_stat fetches file metadata for `path`; linux keeps statx as its one
	// portable stat interface, with lstat through AT_SYMLINK_NOFOLLOW.
	pub fn bf_stat(path string, follow bool) (FSysStat, int) {
		flags := if follow { u64(0) } else { u64(0x100) }
		mut stx := FSysStatx{}
		rc := sys_call5(bf_nr_statx, u64(bf_at_fdcwd), u64(path.str), flags, u64(0x7ff),
			u64(voidptr(&stx)))
		if bf_signed(rc) < 0 {
			return FSysStat{}, int(-bf_signed(rc))
		}
		dev := (u64(stx.dev_major) << 8) | u64(stx.dev_minor)
		rdev := (u64(stx.rdev_major) << 8) | u64(stx.rdev_minor)
		return FSysStat{
			dev:   dev
			ino:   stx.ino
			nlink: u64(stx.nlink)
			mode:  u32(stx.mode)
			uid:   stx.uid
			gid:   stx.gid
			rdev:  rdev
			size:  stx.size
			atime: stx.atime_sec
			mtime: stx.mtime_sec
			ctime: stx.ctime_sec
		}, 0
	}

	// FSysDirent64 matches linux/dirent64: the fixed 19-byte header (ino, off,
	// reclen, dtype) is followed by the NUL-terminated name, and reclen carries
	// each 8-byte aligned record's length.
	struct FSysDirent64 {
		ino    u64
		off    u64
		reclen u16
		dtype  u8
	}

	// bf_getdents64 reads one directory-record batch for `fd`.
	// The kernel returns ENOENT exactly at the drained end of the stream; the os
	// route treats both conditions uniformly through bf_readdir below.
	pub fn bf_getdents64(fd int, buf &u8, count int) (int, int) {
		rc := sys_call3(bf_nr_getdents64, u64(fd), u64(buf), u64(count))
		return bf_split_int(rc)
	}

	pub const bf_dirent_name_offset = int(19)

	// bf_readdir paths the remaining records of the directory at `fd` into plain
	// strings, skipping . and .., the way the libc os.ls backend does. ENOENT at
	// the drained end counts as success, and buffer batches mirror Zig's 2048
	// (reader_buffer_len).
	pub fn bf_readdir(fd int) ([]string, int) {
		entries := []string{cap: 50}
		mut buf := []u8{len: 2048}
		for {
			nr, re := bf_getdents64(fd, buf.data, buf.len)
			if re != 0 && re != 2 { // ENOENT means the end of the directory stream
				return entries, re
			}
			if nr == 0 {
				break
			}
			mut i := 0
			for i < nr {
				unsafe {
					ent := &FSysDirent64(&buf[i])
					bptr := &u8(voidptr(uint(&buf[i]) + uint(bf_dirent_name_offset)))
					mut nb := 0
					for bptr[nb] != 0 {
						nb++
					}
					nm := bptr.vstring_with_len(nb)
					if nm != '.' && nm != '..' {
						entries << nm.clone()
					}
					i += int(ent.reclen)
				}
			}
		}
		return entries, 0
	}

	// bf_getenv walks the userland environment block: on every ELF kernel the
	// argv[] array is followed by envp[] at argv + (argc + 1) slots, which the
	// freestanding `_start` receives and builtin's generated main keeps in
	// g_main_argv/g_main_argc. That is portable across linux/bsd/solaris/macos,
	// matches Zig's `_start` envp walk, and avoids /proc (which macOS and some
	// BSDs do not expose).
	pub fn bf_getenv(key string) (string, bool) {
		if g_main_argv == unsafe { nil } {
			return '', false
		}
		// envp entries start after argv's nil terminator; the walk mirrors
		// builtin's arguments() so the C and native backends lower it identically.
		argv := &&u8(g_main_argv)
		mut i := 0
		for {
			entry := unsafe { argv[g_main_argc + 1 + i] }
			if entry == unsafe { nil } {
				return '', false
			}
			// the key part runs from entry[0] to the `=` (61); entries
			// without `=` are skipped (Zig: process/Environ.getPosix)
			mut n := 0
			for {
				c := unsafe { entry[n] }
				if c == 0 { break }
				n++
			}
			mut eq := -1
			for k in 0 .. n {
				if unsafe { entry[k] } == u8(61) {
					eq = k
					break
				}
			}
			if eq == key.len && eq > 0 {
				mut ok := true
				for k in 0 .. key.len {
					if unsafe { entry[k] } != u8(key[k]) {
						ok = false
						break
					}
				}
				if ok {
					val_len := n - (key.len + 1)
					if val_len == 0 {
						return '', true
					}
					val := unsafe { tos(entry + key.len + 1, val_len) }
					return val.clone(), true
				}
			}
			i++
		}
	}

	// bf_executable returns the path of the running executable; linux resolves
	// /proc/self/exe with the readlink syscall.
	// bf_environ returns the process environment as a map (the argv block
	// walk of bf_getenv, collecting every KEY=VALUE pair).
	// bf_ioctl issues `request` (FIONREAD) on `fd` with an integer arg pointer.
	pub fn bf_ioctl(fd int, request u64, arg voidptr) int {
		return bf_errno_of(sys_call3(bf_nr_ioctl, u64(fd), request, u64(arg)))
	}
	pub fn bf_environ() map[string]string {
		mut res := map[string]string{}
		if g_main_argv == unsafe { nil } {
			return res
		}
		argv := &&u8(g_main_argv)
		mut i := 0
		for {
			entry := unsafe { argv[g_main_argc + 1 + i] }
			if entry == unsafe { nil } {
				return res
			}
			mut n := 0
			for {
				c := unsafe { entry[n] }
				if c == 0 { break }
				n++
			}
			mut eq := -1
			for k in 0 .. n {
				if unsafe { entry[k] } == u8(61) {
					eq = k
					break
				}
			}
			if eq > 0 {
				key_part := unsafe { tos(entry, eq) }
				val := unsafe { tos(entry + eq + 1, n - (eq + 1)) }
				res[key_part.clone()] = val.clone()
			}
			i++
		}
		return res
	}

	pub fn bf_executable() string {
		mut buf := [4096]u8{}
		nr, e := bf_readlink('/proc/self/exe', &buf[0], buf.len)
		if e != 0 {
			return ''
		}
		return unsafe { (&buf[0]).vstring_with_len(nr).clone() }
	}
}
