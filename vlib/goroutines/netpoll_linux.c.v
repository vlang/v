// Copyright (c) 2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Linux epoll-backed network poller for the coroutine scheduler.
//
// How a socket wait reaches this file:
// - net.TcpConn.read_ptr/write_ptr call wait_for_read/wait_for_write.
// - wait_for_common -> select_deadline -> net.select() in vlib/net/common.c.v.
// - With -use-coroutines the driver also defines net_nonblocking_sockets, so
//   net.select() sends local-scheduler callers to select_cooperative().
// - select_cooperative() used to poll a 1 ms select slice. It now asks
//   netpoll_wait() first, which parks the coroutine here and lets a dedicated
//   poller thread wake it when epoll reports readiness.
//
// The park/unpark handoff reuses the channel pattern: the waiting coroutine
// holds netpoll_state.mu across registration and gopark_unlock(), and the
// scheduler releases that lock only after the context is saved. The poller
// therefore cannot call goready() before the goroutine is parked.
module goroutines

import time

#include <sys/epoll.h>
#include <sys/eventfd.h>
#include <unistd.h>
#include <errno.h>

// max_netpoll_events is how many readiness events one epoll_wait returns.
const max_netpoll_events = 64

// max_netpoll_timeout_ms caps a single epoll_wait so a stale deadline cannot
// overflow the C int argument.
const max_netpoll_timeout_ms = 60_000

@[typedef]
union C.epoll_data_t {
	fd  int
	u32 u32
	u64 u64
}

struct C.epoll_event {
	events u32
	data   C.epoll_data_t
}

fn C.epoll_create1(flags i32) i32

fn C.epoll_ctl(epfd i32, op i32, fd i32, event &C.epoll_event) i32

fn C.epoll_wait(epfd i32, events &C.epoll_event, maxevents i32, timeout i32) i32

fn C.eventfd(initval u32, flags i32) i32

// NetpollEvent is the socket readiness a netpoll wait is interested in.
pub enum NetpollEvent {
	read
	write
}

// NetpollResult is the outcome of a netpoll wait.
// not_supported means the caller should fall back to its own polling: it is
// not a local coroutine, the fd is already being waited on, or epoll rejected it.
// closed means another coroutine closed the fd while this one was waiting.
pub enum NetpollResult {
	ready
	timeout
	closed
	not_supported
}

// NetpollWaiter is one parked coroutine waiting for an fd.
// The waiting coroutine owns the allocation and frees it after it resumes.
struct NetpollWaiter {
mut:
	fd        int
	event     NetpollEvent
	g         &Goroutine = unsafe { nil }
	deadline  u64 // monotonic ns, 0 means no deadline
	ready     bool
	timed_out bool
	closed    bool
}

// NetpollState is the process-wide poller state. Only the poller thread
// removes waiters; netpoll_wait appends under the same lock.
struct NetpollState {
mut:
	mu      SpinLock
	epfd    int = -1
	wake_fd int = -1
	started bool
	failed  bool
	waiters []&NetpollWaiter
}

__global netpoll_state = NetpollState{}

// netpoll_wait parks the current coroutine until `fd` is ready for `event` or
// until `timeout` elapses. A timeout of zero is not handled here: callers poll
// once themselves. A negative timeout or time.infinite waits without a deadline.
pub fn netpoll_wait(fd int, event NetpollEvent, timeout time.Duration) NetpollResult {
	$if is_coroutine ? {
		mp := get_current_m()
		if fd >= 0 && timeout != 0 && mp != unsafe { nil } && mp.local && mp.curg != unsafe { nil } {
			return netpoll_wait_linux(fd, event, timeout)
		}
	}
	return .not_supported
}

fn netpoll_wait_linux(fd int, event NetpollEvent, timeout time.Duration) NetpollResult {
	if !netpoll_ensure_started() {
		return .not_supported
	}
	mut w := &NetpollWaiter{
		fd:    fd
		event: event
		g:     get_current_m().curg
	}
	if timeout > 0 && timeout != time.infinite {
		w.deadline = time.sys_mono_now() + u64(timeout)
	}

	netpoll_state.mu.acquire()
	mut registered := false
	for waiter in netpoll_state.waiters {
		if waiter.fd == fd {
			if waiter.event == event {
				// One waiter per direction: a second one would race for the wake.
				netpoll_state.mu.release()
				unsafe { free(w) }
				return .not_supported
			}
			registered = true
		}
	}
	netpoll_state.waiters << w
	mut ev := C.epoll_event{
		events: netpoll_fd_mask(fd)
		data:   C.epoll_data_t{
			fd: fd
		}
	}
	op := if registered { C.EPOLL_CTL_MOD } else { C.EPOLL_CTL_ADD }
	if C.epoll_ctl(netpoll_state.epfd, op, fd, &ev) < 0 {
		netpoll_state.waiters.delete(netpoll_state.waiters.len - 1)
		netpoll_state.mu.release()
		unsafe { free(w) }
		return .not_supported
	}
	netpoll_notify()
	// The scheduler releases netpoll_state.mu after saving this context, so a
	// poller that acquires it afterwards sees a parked goroutine.
	gopark_unlock('netpoll', &netpoll_state.mu)

	result := if w.closed {
		NetpollResult.closed
	} else if w.ready {
		NetpollResult.ready
	} else if w.timed_out {
		NetpollResult.timeout
	} else {
		NetpollResult.not_supported
	}
	if result == .not_supported {
		// gopark_unlock returned without parking; the waiter may still be listed.
		netpoll_cancel(w)
	}
	unsafe { free(w) }
	return result
}

// netpoll_close wakes a coroutine parked on `fd`, if any, before the fd is
// closed. The caller still closes it. The closing thread and the poller thread
// serialize on netpoll_state.mu, so the waiter is removed exactly once.
pub fn netpoll_close(fd int) {
	$if is_coroutine ? {
		if fd < 0 {
			return
		}
		netpoll_state.mu.acquire()
		if netpoll_state.started {
			mut i := 0
			for i < netpoll_state.waiters.len {
				mut waiter := netpoll_state.waiters[i]
				if waiter.fd == fd {
					netpoll_state.waiters.delete(i)
					waiter.closed = true
					goready(waiter.g)
					continue
				}
				i++
			}
			netpoll_refresh_epoll(fd)
		}
		netpoll_state.mu.release()
	}
}

// netpoll_fd_mask returns the epoll events the waiters of `fd` want. The caller
// holds netpoll_state.mu.
fn netpoll_fd_mask(fd int) u32 {
	mut mask := u32(0)
	for waiter in netpoll_state.waiters {
		if waiter.fd == fd {
			mask |= if waiter.event == .write { u32(C.EPOLLOUT) } else { u32(C.EPOLLIN) }
		}
	}
	return mask
}

// netpoll_refresh_epoll updates the epoll registration of `fd` to what its
// remaining waiters want, or removes it when none remain. The caller holds
// netpoll_state.mu and has already removed the waiters it handled.
fn netpoll_refresh_epoll(fd int) {
	mask := netpoll_fd_mask(fd)
	if mask == 0 {
		C.epoll_ctl(netpoll_state.epfd, C.EPOLL_CTL_DEL, fd, unsafe { nil })
		return
	}
	mut ev := C.epoll_event{
		events: mask
		data:   C.epoll_data_t{
			fd: fd
		}
	}
	C.epoll_ctl(netpoll_state.epfd, C.EPOLL_CTL_MOD, fd, &ev)
}

// netpoll_cancel removes a waiter that never parked.
fn netpoll_cancel(w &NetpollWaiter) {
	netpoll_state.mu.acquire()
	for i, waiter in netpoll_state.waiters {
		if voidptr(waiter) == voidptr(w) {
			netpoll_state.waiters.delete(i)
			netpoll_refresh_epoll(w.fd)
			break
		}
	}
	netpoll_state.mu.release()
}

// netpoll_notify wakes the poller so it recomputes its timeout and fd set.
fn netpoll_notify() {
	one := u64(1)
	C.write(netpoll_state.wake_fd, &one, sizeof(one))
}

// netpoll_ensure_started creates the epoll fd, the wake eventfd and the poller
// thread on first use.
fn netpoll_ensure_started() bool {
	netpoll_state.mu.acquire()
	if netpoll_state.started {
		failed := netpoll_state.failed
		netpoll_state.mu.release()
		return !failed
	}
	netpoll_state.started = true
	epfd := C.epoll_create1(C.EPOLL_CLOEXEC)
	if epfd < 0 {
		netpoll_state.failed = true
		netpoll_state.mu.release()
		return false
	}
	wake_fd := C.eventfd(0, C.EFD_CLOEXEC | C.EFD_NONBLOCK)
	if wake_fd < 0 {
		C.close(epfd)
		netpoll_state.failed = true
		netpoll_state.mu.release()
		return false
	}
	mut ev := C.epoll_event{
		events: u32(C.EPOLLIN)
		data:   C.epoll_data_t{
			fd: wake_fd
		}
	}
	if C.epoll_ctl(epfd, C.EPOLL_CTL_ADD, wake_fd, &ev) < 0 {
		C.close(wake_fd)
		C.close(epfd)
		netpoll_state.failed = true
		netpoll_state.mu.release()
		return false
	}
	netpoll_state.epfd = epfd
	netpoll_state.wake_fd = wake_fd
	netpoll_state.mu.release()
	spawn netpoll_loop()
	return true
}

// netpoll_loop is the dedicated poller thread. It owns all epoll_wait calls so
// the scheduler thread never blocks in a syscall for a socket.
fn netpoll_loop() {
	mut events := [max_netpoll_events]C.epoll_event{}
	for {
		mut timeout_ms := i32(-1)
		netpoll_state.mu.acquire()
		mut nearest := u64(0)
		for waiter in netpoll_state.waiters {
			if waiter.deadline != 0 && (nearest == 0 || waiter.deadline < nearest) {
				nearest = waiter.deadline
			}
		}
		netpoll_state.mu.release()
		if nearest != 0 {
			now := time.sys_mono_now()
			if nearest <= now {
				timeout_ms = 0
			} else {
				ms := i64((nearest - now) / 1_000_000) + 1
				timeout_ms = i32(if ms > max_netpoll_timeout_ms {
					max_netpoll_timeout_ms
				} else {
					ms
				})
			}
		}

		mut count := C.epoll_wait(netpoll_state.epfd, &events[0], max_netpoll_events, timeout_ms)
		if count < 0 {
			if C.errno == C.EINTR {
				continue
			}
			// Never spin on a permanent error; deadlines still expire below.
			time.sleep(10 * time.millisecond)
			count = 0
		}
		now := time.sys_mono_now()
		netpoll_state.mu.acquire()
		for i in 0 .. int(count) {
			fd := unsafe { events[i].data.fd }
			if fd == netpoll_state.wake_fd {
				mut drained := u64(0)
				C.read(netpoll_state.wake_fd, &drained, sizeof(drained))
				continue
			}
			ready_mask := events[i].events
			mut j := 0
			for j < netpoll_state.waiters.len {
				mut waiter := netpoll_state.waiters[j]
				if waiter.fd == fd {
					wanted := if waiter.event == .write {
						u32(C.EPOLLOUT)
					} else {
						u32(C.EPOLLIN)
					}
					if ready_mask & wanted != 0
						|| ready_mask & (u32(C.EPOLLERR) | u32(C.EPOLLHUP)) != 0 {
						netpoll_state.waiters.delete(j)
						waiter.ready = true
						goready(waiter.g)
						continue
					}
				}
				j++
			}
			// Re-register only what the remaining waiters still want.
			netpoll_refresh_epoll(fd)
		}
		mut i := 0
		for i < netpoll_state.waiters.len {
			mut waiter := netpoll_state.waiters[i]
			if waiter.deadline != 0 && waiter.deadline <= now {
				netpoll_state.waiters.delete(i)
				netpoll_refresh_epoll(waiter.fd)
				waiter.timed_out = true
				goready(waiter.g)
				continue
			}
			i++
		}
		netpoll_state.mu.release()
	}
}
