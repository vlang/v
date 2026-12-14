module os

fn C.getsid(pid i32) i32

fn C.getpgid(pid i32) i32

// setsid_child starts a shell that reports when it runs its command, then waits. The fork
// path is taken for a child with a work folder; the others use posix_spawn on Linux.
fn setsid_child(use_setsid bool, use_pgroup bool, with_work_folder bool) &Process {
	mut p := new_process(find_abs_path_of_executable('sh') or { panic(err) })
	p.set_args(['-c', 'echo ready; exec sleep 10'])
	p.set_redirect_stdio()
	p.use_setsid = use_setsid
	p.use_pgroup = use_pgroup
	if with_work_folder {
		p.set_work_folder(temp_dir())
	}
	p.run()
	assert p.err == ''
	assert p.pid > 0
	// The child runs the shell only after it has called setsid().
	mut ready := ''
	for !ready.contains('\n') {
		part, n := fd_read(p.stdio_fd[1], 64)
		if n <= 0 {
			break
		}
		ready += part
	}
	assert ready == 'ready\n'
	return p
}

fn setsid_child_stop(mut p Process) {
	p.signal_kill()
	p.wait()
	p.close()
}

fn test_use_setsid_makes_the_child_a_session_leader() {
	parent_sid := C.getsid(0)
	for with_work_folder in [false, true] {
		for use_pgroup in [false, true] {
			mut p := setsid_child(true, use_pgroup, with_work_folder)
			sid := C.getsid(i32(p.pid))
			pgid := C.getpgid(i32(p.pid))
			setsid_child_stop(mut p)
			// A session leader leads its process group as well.
			assert sid == p.pid, 'use_pgroup: ${use_pgroup}, work folder: ${with_work_folder}'
			assert pgid == p.pid, 'use_pgroup: ${use_pgroup}, work folder: ${with_work_folder}'
			assert sid != parent_sid
		}
	}
}

fn test_without_use_setsid_the_child_stays_in_the_parent_session() {
	parent_sid := C.getsid(0)
	for use_pgroup in [false, true] {
		mut p := setsid_child(false, use_pgroup, false)
		sid := C.getsid(i32(p.pid))
		pgid := C.getpgid(i32(p.pid))
		setsid_child_stop(mut p)
		assert sid == parent_sid
		if use_pgroup {
			assert pgid == p.pid
		} else {
			assert pgid == C.getpgid(0)
		}
	}
}

fn test_signal_pgkill_ends_a_use_setsid_child() {
	mut p := setsid_child(true, false, false)
	p.signal_pgkill()
	p.wait()
	status := p.status
	p.close()
	assert status == .aborted
}

fn test_posix_spawn_starts_a_use_setsid_child_on_linux() {
	$if !linux {
		return
	}
	// glibc >= 2.26 and musl have POSIX_SPAWN_SETSID: the child does not need the fork path.
	// An older libc refuses the request with -1, and run() forks instead (tested above).
	mut p := new_process(find_abs_path_of_executable('true')!)
	p.use_setsid = true
	pid := p.unix_try_posix_spawn(p.unix_prepare_spawn(), [6]i32{})
	mut status := 0
	if pid > 0 {
		C.waitpid(pid, &status, 0)
		return
	}
	assert pid == -1
	// Only the session request was refused: the same spawn without it uses posix_spawn.
	p.use_setsid = false
	plain := p.unix_try_posix_spawn(p.unix_prepare_spawn(), [6]i32{})
	assert plain > 0
	C.waitpid(plain, &status, 0)
}
