module os

fn C.setpgid(pid i32, pgid i32) i32

fn C.setsid() i32

// The posix_spawn calls are in a C object of their own: an `#include <spawn.h>` in this file
// would put V's whole platform header block into every program that imports `os`.
// The bundled Linux sysroot used for cross-compilation has no <spawn.h>.
$if !freestanding && !syscalls && !cross_compile ? {
	#flag linux @VEXEROOT/vlib/os/posix_spawn_nix.o
}

@[c_extern]
fn C.v_os_posix_spawn(exe &char, argv &&char, envp &&char, use_pgroup i32, use_setsid i32, stdin_path &char, redirect i32, stdin_fd i32, out_fd i32, err_fd i32, close_fds &i32, n_close i32) i32

// glibc hides pipe2 without GNU feature macros, even when unistd.h is included.
// Set this for the entire Linux C translation unit, including C2V projects.
#flag linux -D_GNU_SOURCE

// Cross-generated C snapshots cannot link native objects. The pipe2 declaration
// is hidden by libc feature macros in some such builds, so declare the C ABI here.
// Both the descriptor array and the flags use 32-bit C ints.
@[c_extern]
fn C.pipe2(fds &i32, flags i32) i32

@[c_extern]
fn C.v_os_process_pipe_cloexec(fds &i32) i32

// child_spawn_code_prefix is the `; code: N` separator that `IError.str()` adds.
// It is a literal, so the forked child can copy it without allocating.
const child_spawn_code_prefix = '; code: '

fn env_value_from_entries(env []string, name string) ?string {
	prefix := '${name}='
	for entry in env {
		if entry.starts_with(prefix) {
			return entry[prefix.len..]
		}
	}
	return none
}

fn (p &Process) unix_resolve_filename() !string {
	if is_abs_path(p.filename) {
		return p.filename
	}
	if p.filename.contains(path_separator) {
		if p.work_folder != '' {
			return abs_path(p.filename)
		}
		return p.filename
	}
	path := env_value_from_entries(p.env, 'PATH') or { return error_failed_to_find_executable() }
	return find_abs_path_of_executable_in_path_env(p.filename, path)
}

// Prepare every PATH candidate before fork. Only execve can determine whether
// a candidate's interpreter is available, so the child must try them in order.
@[manualfree]
fn (p &Process) unix_capture_search_paths() []string {
	mut path := '/bin:/usr/bin'
	for i in 0 .. p.env.len {
		if p.env[i].starts_with('PATH=') {
			path = p.env[i][5..]
			break
		}
	}
	defer { unsafe { path.free() } }
	mut candidates := []string{}
	mut start := 0
	for {
		end := path.index_after(':', start) or { path.len }
		if start == end {
			candidates << p.filename.clone()
		} else {
			directory := path[start..end]
			candidates << '${directory}/${p.filename}'
			unsafe { directory.free() }
		}
		if end == path.len { break }
		start = end + 1
	}
	return candidates
}

// UnixSpawnPlan holds everything the forked child needs, in a form it can use
// without allocating.
//
// Between `fork()` and `execve()` the child is a single thread inside a copy of
// a possibly multi threaded address space: every lock that some other thread
// held at fork time (the GC's, the allocator's, libc's) was copied in the
// locked state, and the thread that would have released it does not exist in
// the child. Anything that allocates there - resolving the executable through
// `PATH`, building the `argv`/`envp` vectors, formatting an error message with
// `eprintln` - can therefore block forever, which also hangs every parent that
// waits for the child. See vlang/v#28509.
struct UnixSpawnPlan {
	exe           string  // the already resolved path that is passed to execve
	argv          []&char // NUL terminated argument vector
	envp          []&char // NUL terminated environment vector
	resolve_error string  // when not empty, the child reports it and exits, instead of exec'ing
	stdin_error   string  // the message prefix used when the stdin file cannot be opened
	exec_error    string  // the message prefix used when execve fails
mut:
	search_paths []string // capture tries these with execve after fork
}

// unix_prepare_spawn does all the allocating work of a spawn upfront, in the
// parent process, so that the forked child only has to use async signal safe
// calls. It never fails: a failure to resolve the executable is turned into the
// message that the child prints on its (already redirected) stderr, keeping the
// previous observable behaviour of a child that exits with code 1.
fn (p &Process) unix_prepare_spawn() UnixSpawnPlan {
	return p.unix_prepare_spawn_plan(false)
}

fn (p &Process) unix_prepare_spawn_plan(capture bool) UnixSpawnPlan {
	mut exe := ''
	mut resolve_error := ''
	mut search_paths := []string{}
	if capture && p.filename.len > 0 && !p.filename.contains(path_separator) {
		exe = p.filename
		search_paths = p.unix_capture_search_paths()
	} else if resolved := p.unix_resolve_filename() {
		exe = resolved
	} else {
		resolve_error = '${err}\n'
	}
	mut argv := []&char{cap: p.args.len + 2}
	// Capture has execvp's literal argv[0] contract, including PATH aliases.
	argv << if capture { &char(p.filename.str) } else { &char(exe.str) }
	for i in 0 .. p.args.len {
		argv << &char(p.args[i].str)
	}
	argv << &char(unsafe { nil })
	mut envp := []&char{cap: p.env.len + 1}
	for i in 0 .. p.env.len {
		envp << &char(p.env[i].str)
	}
	envp << &char(unsafe { nil })
	stdin_error := if p.has_stdin_path {
		'failed to open stdin file "${p.stdin_path}"'
	} else {
		''
	}
	return UnixSpawnPlan{
		exe:           exe
		search_paths:  search_paths
		argv:          argv
		envp:          envp
		resolve_error: resolve_error
		stdin_error:   stdin_error
		exec_error:    'os: failed to execute "${exe}"'
	}
}

// unix_child_write writes an already built message to the child's stderr.
// It is used between fork() and execve(), so it must not allocate.
@[manualfree; no_profile; no_trace]
fn unix_child_write(s string) {
	if s.len > 0 {
		unix_child_write_bytes(s.str, s.len)
	}
}

@[manualfree; no_profile; no_trace]
fn unix_child_write_bytes(data &u8, count int) {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		fsys_process_write_error(data, count)
	} $else {
		unsafe { C.write(2, data, uint(count)) }
	}
}

// unix_child_report_errno writes `prefix` followed by the `; code: N` suffix
// that `IError.str()` uses, and a newline, to the child's stderr.
//
// It runs between fork() and execve(), so it only uses write() and stack
// buffers. In particular it does *not* call strerror(): that can take libc's
// locale/message locks, which are exactly the kind of lock that a fork from a
// multi threaded process can inherit already held. The errno is reported as a
// number instead; the C library's text for it is one `errno 13` lookup away,
// and a terse message is much better than a child that hangs while producing a
// nicer one.
@[manualfree; no_profile; no_trace]
fn unix_child_report_errno(prefix string) {
	unix_child_report_code(prefix, C.errno)
}

// unix_child_report_code formats only into stack storage after fork.
@[direct_array_access; manualfree; no_profile; no_trace]
fn unix_child_report_code(prefix string, code int) {
	unix_child_write(prefix)
	mut buf := [32]u8{}
	mut n := 0
	for ch in child_spawn_code_prefix {
		buf[n] = ch
		n++
	}
	mut digits := [16]u8{}
	mut d := 0
	mut rest := if code > 0 { code } else { 0 }
	if rest == 0 {
		digits[0] = `0`
		d = 1
	}
	for rest > 0 {
		digits[d] = u8(`0` + rest % 10)
		d++
		rest /= 10
	}
	for d > 0 {
		d--
		buf[n] = digits[d]
		n++
	}
	buf[n] = `\n`
	n++
	unix_child_write_bytes(&buf[0], n)
}

// unix_null_device_rdev is the device number of Linux's null device: the memory devices are
// major 1, and `null` is minor 3 (Documentation/admin-guide/devices.txt).
const unix_null_device_rdev = u64(0x103)

// unix_try_posix_spawn starts the child with posix_spawn and returns its pid, or -1 when the
// spawn has to be done by fork() instead. fork() copies the page tables of the parent, which
// costs about 30 ms per spawn in a compiler process of 1 GB; posix_spawn shares the address
// space until the child has called execve. A spawn that needs a work folder, or whose
// executable cannot be resolved, or whose stdin is neither a regular file nor the null
// device, or that posix_spawn refuses for any reason, is left to the fork path, which has
// the established way of reporting those errors from the child.
fn (p &Process) unix_try_posix_spawn(plan UnixSpawnPlan, pipeset [6]i32) int {
	if p.work_folder != '' || plan.resolve_error.len > 0 {
		return -1
	}
	if p.has_stdin_path {
		// posix_spawn opens stdin as a file action, and its caller waits until the actions are
		// done. The open of a FIFO waits for a writer, which may be this process after run()
		// has returned, and the open of a device can wait as well. After fork() it is the child
		// alone that waits. Only an open that cannot wait is done here: of a regular file, and
		// of the null device, which is what a caller gives a child that is to read nothing (the
		// compiler gives it to every C compiler it runs). The null device is known by its device
		// number, not by its name. A path that is replaced by a FIFO between this check and the
		// spawn would wait again.
		stdin_stat := stat(p.stdin_path) or { return -1 }
		stdin_type := stdin_stat.get_filetype()
		is_null_device := stdin_type == .character_device
			&& stdin_stat.rdev == unix_null_device_rdev
		if stdin_type != .regular && !is_null_device {
			return -1
		}
	}
	mut close_fds := [6]i32{}
	mut n_close := 0
	if p.use_stdio_ctl {
		// The child only keeps the redirected 0, 1 and 2.
		for fd in [pipeset[0], pipeset[1], pipeset[2], pipeset[3], pipeset[4], pipeset[5]] {
			if fd > 2 && !(fd == pipeset[0] && p.has_stdin_path)
				&& !(fd == pipeset[1] && p.has_stdin_path)
				&& !(p.merge_stdio && (fd == pipeset[4] || fd == pipeset[5])) {
				close_fds[n_close] = fd
				n_close++
			}
		}
	}
	stdin_path := if p.has_stdin_path { &char(p.stdin_path.str) } else { &char(unsafe { nil }) }
	err_fd := if p.merge_stdio { pipeset[3] } else { pipeset[5] }
	// Hosted Linux can use the object. Cross-generated C snapshots and builds
	// against the bundled Linux sysroot use the fork path.
	mut child := i32(-1)
	$if linux {
		$if !freestanding && !syscalls {
			$if !vlibc ? {
				$if !cross ?&& !cross_compile ? {
					child = C.v_os_posix_spawn(&char(plan.exe.str), plan.argv.data, plan.envp.data,
						if p.use_pgroup { 1 } else { 0 }, if p.use_setsid { 1 } else { 0 }, stdin_path, if p.use_stdio_ctl {
							1
						} else {
							0
						},
						pipeset[0], pipeset[3], err_fd, &close_fds[0], n_close)
				}
			}
		}
	}
	// Where the call is compiled out, these have no other reader.
	_ = stdin_path
	_ = err_fd
	_ = n_close
	return int(child)
}

// unix_process_pipe keeps a later child from inheriting another Process's pipes.
// Set CLOEXEC atomically on hosted Linux. Elsewhere pipe() is followed at once by
// fcntl(), under the lock unix_spawn_process holds until it forks.
// dup2() clears CLOEXEC on the intended child's standard streams below.
fn unix_process_pipe(fds &i32) i32 {
	$if linux {
		$if !freestanding && !syscalls {
			$if !vlibc ? {
				$if cross ? {
					return C.pipe2(fds, C.O_CLOEXEC)
				} $else {
					return C.v_os_process_pipe_cloexec(fds)
				}
			}
		}
	}
	result := C.pipe(fds)
	if result == 0 {
		// Without pipe2, mark both ends at once. Otherwise every program this
		// process spawns later, from any thread, inherits the ends it keeps.
		unsafe {
			C.fcntl(fds[0], C.F_SETFD, C.FD_CLOEXEC)
			C.fcntl(fds[1], C.F_SETFD, C.FD_CLOEXEC)
		}
	}
	return result
}

fn (mut p Process) unix_spawn_process(mode SpawnMode) int {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		return p.fsys_spawn_process(mode)
	} $else {
		return p.unix_spawn_process_libc(mode == .stopped)
	}
}

fn (mut p Process) unix_spawn_process_libc(start_stopped bool) int {
	// Each `C.pipe` writes two C `int` file descriptors; back them with `i32` so the
	// buffer matches the C ABI (a V `[6]int` is six 64-bit slots now that `int` is
	// 64-bit, so `pipe` would write out of bounds). The fds convert back to `int`
	// implicitly where they are stored/closed.
	mut pipeset := [6]i32{init: -1}
	// Without pipe2 a pipe gets CLOEXEC only after pipe() returns. Hold the lock
	// os.execute takes around its own pipes and spawn, from creating these pipes
	// until the fork, so that no other V spawn forks in between.
	$if !linux {
		v_os_execute_lock()
	}
	if p.use_stdio_ctl {
		mut dont_care := 0
		if !p.has_stdin_path {
			dont_care = unix_process_pipe(&pipeset[0]) // pipe read end 0 <- 1 pipe write end
		}
		dont_care = unix_process_pipe(&pipeset[2]) // pipe read end 2 <- 3 pipe write end
		if !p.merge_stdio {
			dont_care = unix_process_pipe(&pipeset[4]) // pipe read end 4 <- 5 pipe write end
		}
		_ = dont_care // using `_` directly on each above `pipe` fails to avoid C compiler generate an `-Wunused-result` warning
	}
	// Resolve the executable and build the C argv/envp vectors *before* forking;
	// doing it in the child would allocate, and can deadlock there.
	plan := p.unix_prepare_spawn()
	mut pid := -1
	$if linux {
		// Only hosted Linux has the posix_spawn object (see unix_try_posix_spawn, which
		// is -1 everywhere else); other targets do not make the call at all.
		if !start_stopped {
			pid = p.unix_try_posix_spawn(plan, pipeset)
		}
	}
	if pid < 0 {
		pid = fork()
	}
	if pid < 0 {
		errno := C.errno
		$if !linux {
			v_os_execute_unlock()
		}
		for i in 0 .. 6 {
			fd_close(pipeset[i])
		}
		p.err = posix_get_error_msg(errno)
		return -1
	}
	if pid != 0 {
		$if !linux {
			v_os_execute_unlock()
		}
		// This is the parent process after the fork.
		// Note: pid contains the process ID of the child process
		if p.use_stdio_ctl {
			if !p.has_stdin_path {
				p.stdio_fd[0] = pipeset[1] // store the write end of child's in
				fd_close(pipeset[0])
			}
			p.stdio_fd[1] = pipeset[2] // store the read end of child's out
			if !p.merge_stdio {
				p.stdio_fd[2] = pipeset[4] // store the read end of child's err
			}
			// close the rest of the pipe fds, the parent does not need them
			fd_close(pipeset[3])
			if !p.merge_stdio {
				fd_close(pipeset[5])
			}
		}
		return pid
	}
	//
	// Here, we are in the child process.
	// It still shares file descriptors with the parent process,
	// but it is otherwise independent and can do stuff *without*
	// affecting the parent process.
	//
	// Note: only async signal safe calls are allowed from here until execve()
	// replaces the process image - no allocation, no eprintln, and no exit()
	// (which would run the parent's atexit handlers and flush its buffered
	// stdio a second time). Use _exit() instead.
	//
	if p.use_setsid {
		// A new session also makes the child the leader of a new process group, so
		// use_pgroup needs nothing more; setpgid() would fail for a session leader.
		// setsid() fails only for a process group leader, which a fresh child is not.
		C.setsid()
	} else if p.use_pgroup {
		C.setpgid(0, 0)
	}
	if start_stopped {
		C.kill(C.getpid(), C.SIGSTOP)
	}
	mut stdin_fd := -1
	if p.has_stdin_path {
		stdin_fd = C.open(&char(p.stdin_path.str), o_rdonly, 0)
		if stdin_fd == -1 {
			unix_child_report_errno(plan.stdin_error)
			C._exit(1)
		}
	}
	if p.use_stdio_ctl {
		// Redirect the child standard in/out/err to the pipes that
		// were created in the parent.
		// Close the parent's pipe fds, the child do not need them:
		if !p.has_stdin_path {
			fd_close(pipeset[1])
		}
		fd_close(pipeset[2])
		if !p.merge_stdio {
			fd_close(pipeset[4])
		}
		// redirect the pipe fds to the child's in/out/err fds:
		if p.has_stdin_path {
			C.dup2(stdin_fd, 0)
		} else {
			C.dup2(pipeset[0], 0)
		}
		C.dup2(pipeset[3], 1)
		if p.merge_stdio {
			C.dup2(pipeset[3], 2)
		} else {
			C.dup2(pipeset[5], 2)
		}
		// close the pipe fdsx after the redirection
		if !p.has_stdin_path {
			fd_close(pipeset[0])
		}
		fd_close(pipeset[3])
		if !p.merge_stdio {
			fd_close(pipeset[5])
		}
	} else if p.has_stdin_path {
		C.dup2(stdin_fd, 0)
	}
	if stdin_fd > 0 {
		fd_close(stdin_fd)
	}
	if plan.resolve_error.len > 0 {
		unix_child_write(plan.resolve_error)
		C._exit(1)
	}
	if p.work_folder != '' {
		C.chdir(&char(p.work_folder.str))
	}
	C.execve(&char(plan.exe.str), plan.argv.data, plan.envp.data)
	// Note: normally execve does not return at all. If it does, it failed.
	unix_child_report_errno(plan.exec_error)
	C._exit(1)
	return 0
}

fn (mut p Process) unix_stop_process() {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		p.fsys_process_signal($if macos { 17 } $else { 19 }, false)
	} $else {
		$if vlibc ?&& !freestanding && !syscalls {
			vlibc_kill(i64(p.pid), C.SIGSTOP)
		} $else {
			C.kill(p.pid, C.SIGSTOP)
		}
	}
}

fn (mut p Process) unix_resume_process() {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		p.fsys_process_signal($if macos { 19 } $else { 18 }, false)
	} $else {
		$if vlibc ?&& !freestanding && !syscalls {
			vlibc_kill(i64(p.pid), C.SIGCONT)
		} $else {
			C.kill(p.pid, C.SIGCONT)
		}
	}
}

fn (mut p Process) unix_term_process() {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		p.fsys_process_signal(15, false)
	} $else {
		$if vlibc ?&& !freestanding && !syscalls {
			vlibc_kill(i64(p.pid), C.SIGTERM)
		} $else {
			C.kill(p.pid, C.SIGTERM)
		}
	}
}

fn (mut p Process) unix_kill_process() {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		p.fsys_process_signal(9, false)
	} $else {
		$if vlibc ?&& !freestanding && !syscalls {
			vlibc_kill(i64(p.pid), C.SIGKILL)
		} $else {
			C.kill(p.pid, C.SIGKILL)
		}
	}
}

fn (mut p Process) unix_kill_pgroup() {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		p.fsys_process_signal(9, true)
	} $else {
		$if vlibc ?&& !freestanding && !syscalls {
			vlibc_kill(i64(-p.pid), C.SIGKILL)
		} $else {
			C.kill(-p.pid, C.SIGKILL)
		}
	}
}

fn (mut p Process) unix_wait() {
	p.impl_check_pid_status(false, 0)
}

// run_stopped starts a Unix child and waits for it to stop before exec.
// Use signal_continue to let it execute once parent-side setup is complete.
pub fn (mut p Process) run_stopped() ! {
	if p.status != .not_started {
		return error('process already started')
	}
	p._spawn(.stopped)
	if p.pid <= 0 {
		p.status = .aborted
		return error('could not start stopped process')
	}
	// Native WUNTRACED values also used by the portable C run-signal helper.
	wait_untraced := $if solaris || qnx { 4 } $else { 2 }
	if p.impl_check_pid_status(false, wait_untraced) {
		return
	}
	if !p.reaped {
		p.signal_kill()
		p.wait()
	}
	return error('process did not stop before exec')
}

fn (mut p Process) unix_is_alive() bool {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		return p.impl_check_pid_status(true, 1) // WNOHANG on Linux and Darwin
	} $else {
		return p.impl_check_pid_status(true, C.WNOHANG)
	}
}

fn (mut p Process) impl_check_pid_status(exit_early_on_ret0 bool, waitpid_options int) bool {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		return p.fsys_check_pid_status(exit_early_on_ret0, waitpid_options)
	} $else {
		return p.impl_check_pid_status_libc(exit_early_on_ret0, waitpid_options)
	}
}

fn (mut p Process) impl_check_pid_status_libc(exit_early_on_ret0 bool, waitpid_options int) bool {
	// waitpid(2) stores a C int. An i32 status matches both the builtin
	// declaration and a program's own `fn C.waitpid(i32, &i32, i32) i32`.
	mut cstatus := i32(0)
	mut ret := -1
	$if !emscripten ? {
		for {
			ret = C.waitpid(p.pid, &cstatus, waitpid_options)
			if ret >= 0 || C.errno != C.EINTR {
				break
			}
		}
	}
	p.code = ret
	if ret == -1 {
		p.err = posix_get_error_msg(C.errno)
		return false
	}
	if exit_early_on_ret0 && ret == 0 {
		return true
	}
	// The low status byte is 0x7f for a stopped Unix child.
	if cstatus & 0xff == 0x7f {
		p.status = .stopped
		return true
	}
	p.reaped = true
	mut pret, is_signaled := posix_wait4_to_exit_status(int(cstatus))
	if is_signaled {
		p.status = .aborted
		p.err = 'Terminated by signal ${pret:2d} (${sigint_to_signal_name(pret)})'
		pret += 128
	} else {
		p.status = .exited
	}
	p.code = pret
	return false
}

// these are here to make v_win.c/v.c generation work in all cases:
fn (mut p Process) win_spawn_process() int {
	return 0
}

fn (mut p Process) win_stop_process() {
}

fn (mut p Process) win_resume_process() {
}

fn (mut p Process) win_term_process() {
}

fn (mut p Process) win_kill_process() {
}

fn (mut p Process) win_kill_pgroup() {
}

fn (mut p Process) win_wait() {
}

fn (mut p Process) win_is_alive() bool {
	return false
}

fn (mut p Process) win_write_string(_idx int, _s string) {
}

fn (mut p Process) win_read_string(_idx int, _maxbytes int) (string, int) {
	return '', 0
}

fn (mut p Process) win_is_pending(_idx int) bool {
	return false
}

fn (mut p Process) win_slurp(_idx int) string {
	return ''
}
