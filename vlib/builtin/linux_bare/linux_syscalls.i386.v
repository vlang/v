module builtin

struct LinuxMmapArgs {
	addr   uint
	len    uint
	prot   uint
	flags  uint
	fd     uint
	offset uint
}

fn split_int_errno(rc_in uint) (i64, Errno) {
	// The kernel reports errors as -errno, i.e. 0xfffff001..0xffffffff on
	// i386. Testing the sign bit alone would misread a valid address from
	// mmap/mremap (for example 0xf7fa9000) as a negative error.
	if rc_in >= 0xfffff001 {
		return i64(-1), unsafe { Errno(-int(rc_in)) }
	}
	return i64(rc_in), Errno.enoerror
}

// 3 sys_read
fn sys_read(fd i64, buf &u8, count u64) (i64, Errno) {
	return split_int_errno(sys_call3(3, uint(fd), uint(buf), uint(count)))
}

// 4 sys_write.
pub fn sys_write(fd i64, buf &u8, count u64) (i64, Errno) {
	return split_int_errno(sys_call3(4, uint(fd), uint(buf), uint(count)))
}

// 5 sys_open
fn sys_open(filename &u8, flags i64, mode int) (i64, Errno) {
	return split_int_errno(sys_call3(5, uint(filename), uint(flags), uint(mode)))
}

// 6 sys_close
fn sys_close(fd i64) Errno {
	return unsafe { Errno(-int(sys_call1(6, uint(fd)))) }
}

// 90 sys_mmap
fn sys_mmap(addr &u8, len u64, prot MemProt, flags MapFlags, fildes i64, off u64) (&u8, Errno) {
	args := LinuxMmapArgs{
		addr:   uint(addr)
		len:    uint(len)
		prot:   uint(prot)
		flags:  uint(flags)
		fd:     uint(fildes)
		offset: uint(off)
	}
	rc := sys_call1(90, uint(&args))
	a, e := split_int_errno(rc)
	return unsafe { &u8(uint(a)) }, e
}

// 91 sys_munmap
fn sys_munmap(addr voidptr, len u64) Errno {
	return unsafe { Errno(-int(sys_call2(91, uint(addr), uint(len)))) }
}

// 163 sys_mremap
fn sys_mremap(old_addr voidptr, old_len u64, new_len u64, flags u64) (&u8, Errno) {
	rc := sys_call4(163, uint(old_addr), uint(old_len), uint(new_len), uint(flags))
	a, e := split_int_errno(rc)
	return unsafe { &u8(uint(a)) }, e
}

// 42 sys_pipe
fn sys_pipe(filedes &int) Errno {
	return unsafe { Errno(int(sys_call1(42, uint(filedes)))) }
}

// 158 sys_sched_yield
fn sys_sched_yield() Errno {
	return unsafe { Errno(int(sys_call0(158))) }
}

// 219 sys_madvise
fn sys_madvise(addr voidptr, len u64, advice int) Errno {
	return unsafe { Errno(int(sys_call3(219, uint(addr), uint(len), uint(advice)))) }
}

// 20 sys_getpid
fn sys_getpid() int {
	return int(sys_call0(20))
}

// 2 sys_fork
fn sys_fork() int {
	return int(sys_call0(2))
}

// 190 sys_vfork
fn sys_vfork() int {
	return int(sys_call0(190))
}

// 63 sys_dup2
fn sys_dup2(oldfd int, newfd int) (i64, Errno) {
	return split_int_errno(sys_call2(63, uint(oldfd), uint(newfd)))
}

// 11 sys_execve
fn sys_execve(filename &u8, argv []&u8, envp []&u8) int {
	return int(sys_call3(11, uint(filename), uint(argv.data), uint(envp.data)))
}

// 1 sys_exit
@[noreturn]
fn sys_exit(ec int) {
	sys_call1(1, uint(ec))
	for {}
}

// 199 sys_getuid32
fn sys_getuid() int {
	return int(sys_call0(199))
}

// 284 sys_waitid
fn sys_waitid(which WiWhich, pid int, infop &int, options int, ru voidptr) Errno {
	return unsafe {
		Errno(int(sys_call5(284, uint(which), uint(pid), uint(infop), uint(options),
			uint(ru))))
	}
}

// bf_futex_raw issues futex (240) for the bf_futex_* wrappers. The sixth
// argument travels in ebp, which sys_call5 does not set, so operations that
// need a nonzero `third` (val3) report ENOSYS instead of passing garbage.
fn bf_futex_raw(address voidptr, operation int, value u32, timeout voidptr, second voidptr, third u32) i64 {
	if third != 0 {
		return -38
	}
	return i64(int(sys_call5(240, uint(address), uint(operation), uint(value), uint(timeout),
		uint(second))))
}

fn sys_call0(scn uint) uint {
	mut res := uint(0)
	asm volatile i386 {
		mov eax, scn
		int 0x80
		mov res, eax
		; =r (res)
		; r (scn)
		; eax
		  memory
	}
	return res
}

fn sys_call1(scn uint, arg1 uint) uint {
	mut res := uint(0)
	asm volatile i386 {
		mov eax, scn
		mov ebx, arg1
		int 0x80
		mov res, eax
		; =r (res)
		; r (scn)
		  r (arg1)
		; eax
		  ebx
		  memory
	}
	return res
}

fn sys_call2(scn uint, arg1 uint, arg2 uint) uint {
	mut res := uint(0)
	asm volatile i386 {
		int 0x80
		; =a (res)
		; a (scn)
		  b (arg1)
		  c (arg2)
		; memory
	}
	return res
}

fn sys_call3(scn uint, arg1 uint, arg2 uint, arg3 uint) uint {
	mut res := uint(0)
	asm volatile i386 {
		int 0x80
		; =a (res)
		; a (scn)
		  b (arg1)
		  c (arg2)
		  d (arg3)
		; memory
	}
	return res
}

fn sys_call4(scn uint, arg1 uint, arg2 uint, arg3 uint, arg4 uint) uint {
	mut res := uint(0)
	asm volatile i386 {
		int 0x80
		; =a (res)
		; a (scn)
		  b (arg1)
		  c (arg2)
		  d (arg3)
		  S (arg4)
		; memory
	}
	return res
}

fn sys_call5(scn uint, arg1 uint, arg2 uint, arg3 uint, arg4 uint, arg5 uint) uint {
	mut res := uint(0)
	asm volatile i386 {
		int 0x80
		; =a (res)
		; a (scn)
		  b (arg1)
		  c (arg2)
		  d (arg3)
		  S (arg4)
		  D (arg5)
		; memory
	}
	return res
}

// The process entry point for freestanding Linux i386 executables is generated
// by the C backend (see vlib/v/gen/c/startup.v).
