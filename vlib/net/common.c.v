module net

import time

$if is_coroutine ? {
	import coroutines
	import goroutines
}

// no_deadline disables the absolute deadline; the configured socket timeout still applies.
const no_deadline = time.unix(0)

// no_timeout disables the relative socket timeout. An explicit deadline still applies;
// with no deadline, socket waits block until ready or an error occurs.
pub const no_timeout = time.Duration(0)

// infinite_timeout disables the relative socket timeout, like no_timeout.
// An explicit deadline still applies.
pub const infinite_timeout = time.infinite

// ShutdownDirection is used by `net.shutdown`, for specifying the direction for which the
// communication will be cut.
pub enum ShutdownDirection {
	read
	write
	read_and_write
}

@[params]
pub struct ShutdownConfig {
pub:
	how ShutdownDirection = .read_and_write
}

// shutdown shutsdown a socket, given its file descriptor `handle`.
// By default it shuts it down in both directions, both for reading
// and for writing. You can change that using `net.shutdown(handle, how: .read)`
// or `net.shutdown(handle, how: .write)`
// In non-blocking mode, `shutdown()` may not succeed immediately,
// so `select` is also used to make sure that the function doesn't return an incorrect result.
pub fn shutdown(handle int, config ShutdownConfig) int {
	res := C.shutdown(handle, int(config.how))
	$if !net_nonblocking_sockets ? {
		return res
	} $else {
		if res == 0 {
			return 0
		}
		ecode := error_code()
		if (is_windows && ecode == int(error_ewouldblock)) || (!is_windows && res == -1
			&& ecode in [int(error_einprogress), int(error_eagain), C.EINTR]) {
			write_result := select_deadline(handle, .write, time.now().add(connect_timeout)) or {
				false
			}
			err := i32(0) // SO_ERROR is a C `int`; use i32 storage so &err is int* and sizeof is 4
			len := sizeof(err)
			// voidptr: Windows declares the option value as `char *`, which clang 23 enforces.
			xyz := C.getsockopt(handle, C.SOL_SOCKET, C.SO_ERROR, voidptr(&err), &len)
			if xyz == 0 && err == 0 {
				return 0
			}
			if write_result {
				if xyz == 0 {
					return err
				}
				return 0
			}
		}
		return -ecode
	}
}

// close a socket, given its file descriptor `handle`.
// In non-blocking mode, if `close()` does not succeed immediately,
// it causes an error to be propagated to `TcpSocket.close()`, which is not intended.
// Therefore, `select` is used just like `connect()`.
pub fn close(handle int) ! {
	$if is_coroutine ? {
		$if linux {
			// Wake a coroutine parked on this fd before it is closed, so it
			// does not wait for its timeout on a dead descriptor.
			goroutines.netpoll_close(handle)
		}
	}
	res := $if windows {
		C.closesocket(handle)
	} $else {
		C.close(handle)
	}
	$if !net_nonblocking_sockets ? {
		socket_error(res)!
		return
	} $else {
		if res == 0 {
			return
		}
		ecode := error_code()
		if (is_windows && ecode == int(error_ewouldblock)) || (!is_windows && res == -1
			&& ecode in [int(error_einprogress), int(error_eagain), C.EINTR]) {
			write_result := select_deadline(handle, .write, time.now().add(connect_timeout))!
			err := i32(0) // SO_ERROR is a C `int`; use i32 storage so &err is int* and sizeof is 4
			len := sizeof(err)
			// voidptr: Windows declares the option value as `char *`, which clang 23 enforces.
			xyz := C.getsockopt(handle, C.SOL_SOCKET, C.SO_ERROR, voidptr(&err), &len)
			if xyz == 0 && err == 0 {
				return
			}
			if write_result {
				if xyz == 0 {
					wrap_error(err)!
					return
				}
				return
			}
			return error_with_code(err_timed_out.msg(), err_timed_out.code())
		}
		wrap_error(ecode)!
	}
}

// Select waits for an io operation (specified by parameter `test`) to be available
fn select(handle int, test Select, timeout time.Duration) !bool {
	$if is_coroutine ? {
		if goroutines.in_local_scheduler() {
			return select_cooperative(handle, test, timeout)
		}
	}
	return select_poll_once(handle, test, timeout)
}

$if is_coroutine ? {
	// coroutine_select_slice is the poll interval cooperative socket waits use
	// under -use-coroutines. A zero-timeout poll plus a scheduler sleep keeps the
	// main thread responsive instead of blocking it inside select, so sibling
	// coroutines keep running while this wait is pending.
	const coroutine_select_slice = time.millisecond

	// select_cooperative waits for readiness while sibling coroutines run,
	// until ready, the timeout elapses, or a fatal error occurs. On Linux the
	// epoll poller in the goroutine runtime parks this coroutine instead of
	// polling; other platforms and non-coroutine callers keep the 1 ms slices.
	// A timeout of zero is a single poll.
	fn select_cooperative(handle int, test Select, timeout time.Duration) !bool {
		$if linux {
			if timeout != 0 && test != .except {
				event := if test == .write {
					goroutines.NetpollEvent.write
				} else {
					goroutines.NetpollEvent.read
				}
				match goroutines.netpoll_wait(handle, event, timeout) {
					.ready { return true }
					.timeout { return false }
					.closed { return error('socket closed') }
					.not_supported {}
				}
			}
		}
		infinite := timeout == infinite_timeout
		deadline := if infinite || timeout <= 0 {
			u64(0)
		} else {
			time.sys_mono_now() + u64(timeout)
		}
		for {
			ready := select_poll_once(handle, test, 0) or {
				if err.code() == C.EINTR {
					continue
				}
				return err
			}
			if ready {
				return true
			}
			if !infinite && timeout <= 0 {
				return false
			}
			mut slice := coroutine_select_slice
			if !infinite {
				now := time.sys_mono_now()
				if now >= deadline {
					return false
				}
				if deadline - now < u64(slice) {
					slice = time.Duration(deadline - now)
				}
			}
			coroutines.sleep(slice)
		}
	}
}

// select_poll_once makes a single select call, blocking up to `timeout`
// (indefinitely when timeout is infinite_timeout).
fn select_poll_once(handle int, test Select, timeout time.Duration) !bool {
	$if !windows {
		if handle < 0 {
			return error_with_code('net: invalid socket handle for select', C.EINVAL)
		}
		if handle >= C.FD_SETSIZE {
			return error_with_code('net: socket handle exceeds FD_SETSIZE', C.EINVAL)
		}
	}
	set := C.fd_set{}

	C.FD_ZERO(&set)
	C.FD_SET(handle, &set)

	// infinite timeout is signaled by passing null as the timeout to select.
	if timeout == infinite_timeout {
		match test {
			.read {
				socket_error(C.select(handle + 1, &set, nil, nil, &C.timeval(nil)))!
			}
			.write {
				socket_error(C.select(handle + 1, nil, &set, nil, &C.timeval(nil)))!
			}
			.except {
				socket_error(C.select(handle + 1, nil, nil, &set, &C.timeval(nil)))!
			}
		}
	} else {
		seconds := timeout / time.second
		microseconds := time.Duration(timeout - (seconds * time.second)).microseconds()
		tt := C.timeval{
			tv_sec:  u64(seconds)
			tv_usec: u64(microseconds)
		}
		match test {
			.read {
				socket_error(C.select(handle + 1, &set, nil, nil, &tt))!
			}
			.write {
				socket_error(C.select(handle + 1, nil, &set, nil, &tt))!
			}
			.except {
				socket_error(C.select(handle + 1, nil, nil, &set, &tt))!
			}
		}
	}

	return C.FD_ISSET(handle, &set) != 0
}

@[inline]
fn select_deadline(handle int, test Select, deadline time.Time) !bool {
	return select_deadline_chunked(handle, test, deadline, 24 * time.hour)
}

fn select_deadline_chunked(handle int, test Select, deadline time.Time, max_wait time.Duration) !bool {
	// Only the unset deadline sentinels mean an infinite wait.
	infinite := !deadline_set(deadline)
	for {
		// An infinite wait needs no clock. time.now() reads TZ from the environment,
		// which another thread may be replacing with setenv.
		now := if infinite { time.Time{} } else { time.now() }
		if !infinite && now > deadline {
			break
		}
		// Clamp before subtracting: distant dates may not fit in a Duration.
		chunked := !infinite && deadline > now.add(max_wait)
		timeout := if infinite {
			infinite_timeout
		} else if chunked {
			max_wait
		} else {
			deadline - now
		}
		ready := select(handle, test, timeout) or {
			if err.code() == C.EINTR {
				// errno is 4, Spurious wakeup from signal, keep waiting
				continue
			}

			// NOT a spurious wakeup
			return err
		}

		if !ready && chunked {
			continue
		}
		return ready
	}

	// Deadline elapsed
	return error_with_code(err_timed_out.msg(), err_timed_out.code())
}

// deadline_set is whether a deadline was set: anything but the zero `time.Time{}` a connection
// starts with and the `time.unix(0)` that select_deadline reads as infinite. A deadline already in
// the past, even before 1970, is set: it is due.
fn deadline_set(deadline time.Time) bool {
	return !deadline.is_zero() && deadline != time.unix(0)
}

// wait_for_common wraps the common wait code
fn wait_for_common(handle int, deadline time.Time, timeout time.Duration, test Select) ! {
	// Convert timeouts to deadlines. A deadline the caller set is the request for this wait,
	// so it wins over the connection's timeout (a UdpConn's is 100 ms by default).
	real_deadline := if deadline_set(deadline) {
		deadline
	} else if timeout == infinite_timeout {
		time.unix(0)
	} else if timeout == 0 {
		// No timeout set, so assume deadline
		deadline
	} else if timeout < 0 {
		// TODO(emily): Do something nicer here :)
		panic('invalid negative timeout')
	} else {
		// timeout
		time.now().add(timeout)
	}

	ready := select_deadline(handle, test, real_deadline)!

	if ready {
		return
	}

	return error_with_code(err_timed_out.msg(), err_timed_out.code())
}

// wait_for_write waits for a write io operation to be available
fn wait_for_write(handle int, deadline time.Time, timeout time.Duration) ! {
	return wait_for_common(handle, deadline, timeout, .write)
}

// wait_for_read waits for a read io operation to be available
fn wait_for_read(handle int, deadline time.Time, timeout time.Duration) ! {
	return wait_for_common(handle, deadline, timeout, .read)
}
