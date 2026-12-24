module unix

fn test_select_rejects_negative_handle_before_fd_set() {
	select(-2, .read, 0) or {
		assert err.code() == C.EINVAL
		assert err.msg().contains('invalid socket handle')
		return
	}
	assert false, 'select accepted a negative descriptor'
}

$if !windows {
	fn test_select_rejects_fd_setsize_before_fd_set() {
		select(C.FD_SETSIZE, .read, 0) or {
			assert err.code() == C.EINVAL
			assert err.msg().contains('FD_SETSIZE')
			return
		}
		assert false, 'select accepted a descriptor outside fd_set'
	}

	fn C.pipe(fds &i32) i32
	fn C.dup(fd i32) i32
	fn C.dup2(fd i32, fd2 i32) i32

	// Descriptor 0 is a valid handle, and macOS's FD_ISSET returns a negative
	// value for descriptor 31, the top bit of its 32-bit words.
	fn test_select_reports_a_readable_descriptor_0_and_31() {
		mut fds := [2]i32{}
		assert C.pipe(&fds[0]) == 0
		defer {
			C.close(fds[0])
			C.close(fds[1])
		}
		assert C.write(fds[1], c'x', 1) == 1
		for target in [i32(0), 31] {
			// Keep whatever the test process has on `target`, and put it back after.
			saved := C.dup(target)
			assert C.dup2(fds[0], target) == target
			ready := select(target, .read, 0) or {
				assert false, 'select(${target}) failed: ${err}'
				false
			}
			if saved >= 0 {
				C.dup2(saved, target)
				C.close(saved)
			} else {
				C.close(target)
			}
			assert ready, 'select(${target}) did not see a readable pipe'
		}
	}
}
