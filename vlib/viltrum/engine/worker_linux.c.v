module engine

import sync.stdatomic
import time
import viltrum.http1
import viltrum.router
import viltrum.driver

#include <sys/epoll.h>
#include <sys/sendfile.h>
#include <sys/socket.h>
#include <netinet/tcp.h>
#include <errno.h>
#include <sys/prctl.h>
#include "@VMODROOT/engine/wait_linux.h"
#include "@VMODROOT/engine/ring_linux.h"

$if gcboehm ? {
	#include <gc/gc.h>
}

fn C.epoll_create1(flags int) int
fn C.prctl(option int, arg2 u64, arg3 u64, arg4 u64, arg5 u64) int
fn C.epoll_ctl(epfd int, op int, fd int, event &C.epoll_event) int
fn C.viltrum_epoll_wait(epfd int, events &C.epoll_event, maxevents int, timeout_ns i64) int
fn C.viltrum_tick_open(ns i64) int
fn C.viltrum_thread_cpu_ns() i64
fn C.accept4(sockfd int, addr voidptr, addrlen voidptr, flags int) int
fn C.sendfile(out_fd int, in_fd int, offset &i64, count u64) i64
fn C.viltrum_ring_new(entries u32) voidptr
fn C.viltrum_ring_free(r voidptr)
fn C.viltrum_ring_batch(r voidptr, q &C.viltrum_send, n int, slab &u8) int

@[typedef]
union C.epoll_data_t {
mut:
	ptr voidptr
	fd  int
	u32 u32
	u64 u64
}

@[packed]
struct C.epoll_event {
mut:
	events u32
	data   C.epoll_data_t
}

const max_events = 512
const max_wait_ns = i64(1_000_000_000)
const sendfile_max = i64(1024 * 1024 * 1024) // per call; Linux moves at most ~2 GiB in one
const linger_idle_ms = 5000 // a lingering client quiet this long is closed
const linger_max_ms = 30000 // and any lingering client after this long
const linger_rcvbuf = 16 * 1024 // the socket's receive buffer while lingering
const ring_entries = 512 // sends a batch at most (as many as the events of one wait); past it, send()
const gc_max_per_sec = u64(10) // collections a second past which gc_pace grows the heap
const gc_heap_max = u64(1) << 30 // gc_pace grows the GC heap up to this
const send_slab = 64 * 1024 // the batch's output, copied out of the write buffers; it grows to
const send_slab_max = 1024 * 1024 // this at most, the output of the busiest turn
const send_copy_max = 4 * 1024 // larger output, and what does not fit, is sent at once
const busy_msg = 'HTTP/1.1 503 Service Unavailable\r\nContent-Length: 19\r\nConnection: close\r\n\r\nservice unavailable'

struct Loop {
mut:
	// what every turn touches comes first, together (see http1.Context)
	w              &Worker = unsafe { nil }
	epfd           int
	tick           int = -1 // timerfd in epfd, readable once a second; -1: the waits end by themselves
	stop           &Stop
	inbox          &Inbox = unsafe { nil }
	quic           &Quic  = unsafe { nil } // HTTP/3 listeners' UDP sockets and connections
	ring           voidptr // io_uring for the batched sends (ring_linux.h); nil: send() at once
	now            i64     // ms (time.ticks)
	last_sweep     i64
	driver_due     i64 = max_i64 // no later than the earliest of driver_deadlines: 0 is a tick this turn
	nsend          int     // sends waiting in sendq
	slice          int     // events between due timers and sends inside a turn; 0: at its end only
	hs_head        int     // the oldest in hs
	direct         bool    // flushes call send() now: a turn too small for a batch, or send_batch finishing them
	paused         bool    // listener removed from epoll after EMFILE/ENFILE
	gc_watch       bool    // worker 0: grows the GC heap when collections come too often (gc_pace)
	spin           Spin    // adaptive busy-poll before a blocking wait
	conns          FdTable // open connections by fd
	driver_resumes []driver.DriverResume
	lfds           []int // one listening socket per Listener
	hs             []int // fds whose first handshake step waits, oldest first from hs_head
	opts           Options
	// the rest only some of them do
	srvs    []&TlsServer // per Listener: this worker's TLS state, nil for cleartext
	h2c     []bool       // per Listener: HTTP/2 with prior knowledge beside HTTP/1.1
	h2only  []bool       // per Listener: HTTP/2 with prior knowledge and no HTTP/1.1
	all     []&Conn      // every Conn this worker allocated, open (fd >= 0) or in free
	free    []&Conn      // closed connections, kept with their buffers for the next accept
	count   &ConnCount
	posts   []&http1.WsPost // the inbox's last batch
	kicks   []Kick          // wakes drained with that batch
	touched []&Conn         // connections a batch wrote to, to flush
	peers   []&Peer         // connections to upstreams (client_linux.c.v), indexed by fd
	gc_no   u64             // the collection count at the last sweep
	tls     &TlsOps = unsafe { nil } // the TLS and HTTP/3 code (tls_ops_linux.c.v); nil: cleartext only
	sendq   []C.viltrum_send // the output waiting for send_batch: the first nsend
	sconns  []&Conn          // and its connections
	slab    []u8             // their output (send_slab), so wbuf goes back to the pool at once
	pin     Pin              // the worker's CPU, kept while it is busy

	drivers          []driver.Driver
	driver_ios       []driver.DriverIo // parallel to drivers: one each for the worker's life, so a driver may keep it
	driver_deadlines []i64             // parallel to drivers, max_i64 when no deadline
	driver_by_fd     []int             // indexed by fd, -1 when not a driver fd
	driver_watched   []bool            // indexed by fd, ADD vs MOD for epoll
	drivers_closed   bool
}

// viltrum_send (ring_linux.h) is one connection's output in the batch.
@[typedef]
struct C.viltrum_send {
mut:
	fd   int
	off  int
	len  int
	sent int
}

fn run_worker(index int, cpu int, lfds []int, listeners []Listener, r &router.Router, opts Options, tls &TlsOps, hub &Hub, mut stop Stop, mut count ConnCount) {
	mut pin := Pin{}
	if cpu >= 0 {
		pin = pin_cpu(cpu) // before the worker's memory is first touched
	}
	// cold: one Loop per worker, on the heap. A by-value Loop holding conns would be
	// pinned (walked, and past 32 conns locked) around every call in the event loop
	// by V's -prod Boehm codegen; see jsonenc.encode_into.
	mut l := &Loop{
		w:        new_worker(r, opts, index)
		epfd:     C.epoll_create1(0)
		lfds:     lfds
		opts:     opts
		tls:      tls
		stop:     stop
		count:    count
		inbox:    hub.boxes[index]
		ring:     C.viltrum_ring_new(ring_entries)
		gc_watch: index == 0
		pin:      pin
		slice:    env_int('VILTRUM_SLICE', turn_slice)
		spin:     Spin{
			window: i64(env_int('VILTRUM_SPIN_US', int(spin_window_ns / 1000))) * 1000
		}
	}
	l.w.hub = hub
	// The worker sleeps in epoll_pwait2 until the next timer is due, and the kernel lets
	// that sleep run late by the thread's timer slack, 50 us by default: every deferred
	// response (Ctx.after) went out up to 50 us late. 1 ns leaves epoll's own slack,
	// 0.1% of the sleep (10 us at most for a 10 ms wait).
	_ = C.prctl(C.PR_SET_TIMERSLACK, 1, 0, 0, 0)
	if !isnil(l.ring) {
		l.slab = []u8{cap: send_slab}
		l.sendq = []C.viltrum_send{len: ring_entries}
		l.sconns = []&Conn{len: ring_entries, init: unsafe { nil }}
	}
	mut ok := true
	for factory in opts.driver_factories {
		// made an interface value once: converted at each call, it could cost a heap copy
		// per readable and per tick
		mut io := driver.DriverIo(&DriverIo{
			l:   l
			idx: l.drivers.len
		}) // cold: once per driver and worker
		l.driver_ios << io
		l.driver_deadlines << 0 // first, so the factory may call io.wake_at
		l.driver_due = 0
		d := factory(mut io) or {
			eprintln('[viltrum] worker ${index}: driver failed: ${err.msg()}') // cold: startup failure
			ok = false
			break
		}
		l.drivers << d
	}
	l.w.ctx.drivers = l.drivers
	ok = ok && l.epfd >= 0 && l.ctl(C.EPOLL_CTL_ADD, l.inbox.efd, u32(C.EPOLLIN))
	defer {
		for mut srv in l.srvs {
			if !isnil(srv) {
				l.tls.free_server(mut srv)
			}
		}
	}
	for i, ln in listeners {
		mut h2c := ln.http2
		if t := ln.tls {
			h2c = false // over TLS, HTTP/2 is chosen by ALPN
			_ = t
		}
		l.h2c << h2c
		l.h2only << (h2c && ln.h2_only)
		if t := ln.tls {
			srv := l.tls.server(t, index == 0, ln.http2, index)
			ok = ok && !isnil(srv)
			l.srvs << srv
		} else {
			l.srvs << unsafe { &TlsServer(nil) }
		}
		ok = ok && l.ctl(C.EPOLL_CTL_ADD, lfds[i], u32(C.EPOLLIN))
	}
	for ln in listeners {
		if ln.http3 && ok {
			q := l.tls.quic_open(l.w, l.count, index, listeners, l.srvs)
			ok = !isnil(q)
			if ok {
				for fd in q.fds {
					ok = ok && l.ctl(C.EPOLL_CTL_ADD, fd, u32(C.EPOLLIN))
				}
			}
			l.quic = q
			break
		}
	}
	if !ok {
		for i, mut d in l.drivers {
			mut io := DriverIo{
				l:   l
				idx: i
			}
			d.close(mut io)
		}
		l.drivers.clear()
		eprintln('[viltrum] worker ${index}: epoll setup failed') // cold: startup failure
		stdatomic.add_i64(&count.failed, 1)
		stop.request()
		if l.epfd >= 0 {
			C.close(l.epfd)
		}
		return
	}
	l.open_tick()
	l.run()
}

// open_tick starts the worker's tick. With it a wait needs no timeout of its own: the
// kernel set up and cancelled a timer for every one, 3% of the CPU of a paced request.
fn (mut l Loop) open_tick() {
	l.tick = C.viltrum_tick_open(max_wait_ns)
	if l.tick >= 0 && !l.ctl(C.EPOLL_CTL_ADD, l.tick, u32(C.EPOLLIN)) {
		C.close(l.tick)
		l.tick = -1
	}
}

// run is the event loop; only the receiver pointer and scalars are in scope here.
fn (mut l Loop) run() {
	mut events := [max_events]C.epoll_event{}
	for !l.stop.requested() {
		if l.nsend > 0 {
			l.send_batch()
		}
		// with handshakes queued, only look for what is ready and run the next one
		wait := if l.hs_head < l.hs.len { i64(0) } else { l.wait_ns() }
		n := if wait != 0 && l.spin.window > 0 {
			l.wait_spin(&events[0], wait)
		} else {
			C.viltrum_epoll_wait(l.epfd, &events[0], max_events, wait)
		}
		l.now = time.ticks()
		l.w.ctx.stat_turn++ // requests held back since the last turn get a new stat too
		// a long turn answers due timers and sends what it wrote every slice events,
		// not only once all of its up to max_events are handled
		mut next := if l.slice > 0 { l.slice } else { max_events }
		for i in 0 .. n {
			if i == next {
				next += l.slice
				l.fire()
				if l.nsend > 0 {
					l.send_batch()
				}
			}
			fd := unsafe { events[i].data.fd }
			mut c := l.conns.get(fd)
			if _unlikely_(isnil(c)) {
				l.on_other(fd, events[i].events)
				continue
			}
			// send_batch sends this few with send() anyway: skip its copy
			l.direct = n < C.VILTRUM_RING_MIN
			l.on_event(mut c, events[i].events)
			l.direct = false
			if c.fd == fd { // still open
				l.w.settle(mut c)
			}
		}
		l.fire()
		l.fire_driver_resumes()
		// a deadline that passed while events came in is seen by the next wait_ns, which then
		// does not wait: the turns between need not read the clock for it
		if l.driver_due == 0 || (l.driver_due != max_i64 && (wait == 0 || n == 0)) {
			l.fire_driver_ticks()
		}
		if !isnil(l.quic) {
			mut q := l.quic
			if q.due() {
				l.tls.quic_tick(mut q)
			}
		}
		if l.w.ready.len > 0 || l.w.fails.len > 0 {
			l.kick() // only with fetches to start: the call alone cost 32 Ir a turn
		}
		if _unlikely_(l.now - l.last_sweep >= 1000) {
			l.sweep()
			l.last_sweep = l.now
		}
		l.next_handshake()
	}
	if l.nsend > 0 {
		l.send_batch()
	}
	l.close_drivers()
	for i in 0 .. l.all.len {
		mut c := l.all[i]
		if c.fd >= 0 {
			l.close(mut c)
		}
	}
	if !isnil(l.ring) {
		C.viltrum_ring_free(l.ring)
	}
	l.close_peers()
	if !isnil(l.quic) {
		for fd in l.quic.fds {
			C.close(fd)
		}
	}
	if l.tick >= 0 {
		C.close(l.tick)
	}
	C.close(l.epfd)
}

// wait_spin waits up to wait ns, below 0 without a limit, polling first while the worker is
// busy (Spin).
fn (mut l Loop) wait_spin(events &C.epoll_event, wait i64) int {
	t0 := time.sys_mono_now() // the turn's end
	mut n := 0
	mut left := wait
	if l.spin.hot() {
		limit := if wait > 0 && wait < l.spin.window { wait } else { l.spin.window }
		for {
			n = C.viltrum_epoll_wait(l.epfd, events, max_events, 0)
			spent := i64(time.sys_mono_now() - t0)
			if n != 0 || spent >= limit {
				if wait > 0 {
					left = if spent < wait { wait - spent } else { 0 }
				}
				break
			}
		}
	}
	if n == 0 && left != 0 {
		n = C.viltrum_epoll_wait(l.epfd, events, max_events, left)
	}
	l.spin.after(n, t0, time.sys_mono_now())
	return n
}

// wait_ns is the epoll timeout: until the next deferred response is due. What is a second
// away or more, stop and sweep included, waits for the tick: -1, no timeout. Without a tick
// the wait ends after a second.
fn (l &Loop) wait_ns() i64 {
	if l.driver_resumes.len > 0 {
		return 0 // queued after this turn's resumes ran (from a tick): run them next turn, not after the wait
	}
	mut due := u64(max_i64)
	if l.w.timers.a.len > 0 {
		due = l.w.timers.due_at()
	}
	if !isnil(l.quic) && u64(l.quic.next_ns) < due {
		due = u64(l.quic.next_ns)
	}
	if u64(l.driver_due) < due {
		due = u64(l.driver_due)
	}
	most := if l.tick >= 0 { i64(-1) } else { max_wait_ns }
	if due == u64(max_i64) {
		return most
	}
	now := time.sys_mono_now()
	if due <= now {
		return 0
	}
	return if due - now > max_wait_ns { most } else { i64(due - now) }
}

pub fn (mut io DriverIo) wake_at(ns u64) {
	mut l := unsafe { &Loop(io.l) }
	if l.drivers_closed {
		// Driver.close at shutdown: no tick follows, and the table is gone
		return
	}
	due := if ns > u64(max_i64) { max_i64 } else { i64(ns) }
	l.driver_deadlines[io.idx] = due
	if due < l.driver_due {
		l.driver_due = due
	}
}

pub fn (mut io DriverIo) resume(t driver.Ticket, val u64) {
	mut l := unsafe { &Loop(io.l) }
	l.driver_resumes << driver.DriverResume{
		ticket: t
		val:    val
		err:    .none
	}
}

pub fn (mut io DriverIo) resume_err(t driver.Ticket, err driver.ResumedErr) {
	mut l := unsafe { &Loop(io.l) }
	l.driver_resumes << driver.DriverResume{
		ticket: t
		val:    0
		err:    err
	}
}

pub fn (mut io DriverIo) watch(fd int, read bool, write bool) {
	mut l := unsafe { &Loop(io.l) }
	if l.drivers_closed || fd < 0 {
		// Driver.close at shutdown: no event follows; fd < 0: no socket yet (PQsocket)
		return
	}
	for l.driver_by_fd.len <= fd {
		l.driver_by_fd << -1
		l.driver_watched << false
	}
	l.driver_by_fd[fd] = io.idx
	mut events := u32(0)
	if read {
		events |= u32(C.EPOLLIN)
	}
	if write {
		events |= u32(C.EPOLLOUT)
	}
	if l.driver_watched[fd] {
		l.ctl(C.EPOLL_CTL_MOD, fd, events)
	} else {
		l.ctl(C.EPOLL_CTL_ADD, fd, events)
		l.driver_watched[fd] = true
	}
}

pub fn (mut io DriverIo) unwatch(fd int) {
	if fd < 0 {
		return
	}
	mut l := unsafe { &Loop(io.l) }
	l.ctl(C.EPOLL_CTL_DEL, fd, 0)
	if fd < l.driver_by_fd.len {
		l.driver_by_fd[fd] = -1
		l.driver_watched[fd] = false
	}
}

fn (mut l Loop) fire_driver_ticks() {
	now := time.sys_mono_now()
	l.driver_due = max_i64
	for i, mut d in l.drivers {
		if l.driver_deadlines[i] != max_i64 && u64(l.driver_deadlines[i]) <= u64(now) {
			l.driver_deadlines[i] = max_i64 // driver re-arms in tick if it still needs one
			mut io := unsafe { &l.driver_ios[i] }
			d.tick(mut io, now)
		}
		// after the tick: it may have armed the next one
		if l.driver_deadlines[i] < l.driver_due {
			l.driver_due = l.driver_deadlines[i]
		}
	}
}

fn (mut l Loop) close_drivers() {
	if l.drivers_closed {
		return
	}
	l.drivers_closed = true
	for fd, idx in l.driver_by_fd {
		if idx >= 0 {
			l.ctl(C.EPOLL_CTL_DEL, fd, 0)
		}
	}
	l.driver_by_fd.clear()
	l.driver_watched.clear()
	l.driver_deadlines.clear()
	l.driver_resumes.clear()
	for i in 0 .. l.all.len {
		mut c := l.all[i]
		if c.fd < 0 || !c.waiting || !c.io.pending.parking {
			continue
		}
		c.wait_serial = next_serial(c.wait_serial)
		c.io.pending.driver_val = 0
		c.io.pending.driver_err = .closed
		l.w.lend(mut c)
		l.w.resume(mut c)
		l.after_wait(mut c, c.fd)
	}
	for i, mut d in l.drivers {
		mut io := unsafe { &l.driver_ios[i] }
		d.close(mut io)
	}
	l.drivers.clear()
}

fn (mut l Loop) fire_driver_resumes() {
	if l.driver_resumes.len == 0 {
		return
	}
	// by index, not a copy: a callback may queue more resumes, and they run this turn too
	mut i := 0
	for i < l.driver_resumes.len {
		r := l.driver_resumes[i]
		i++
		t := r.ticket
		// the connection must be the one that parked (fd reused, or gen moved on: drop)
		mut c := l.conns.get(t.fd)
		if isnil(c) || c.gen != t.gen {
			continue
		}
		// and still wait on that very park: a timeout, reset or earlier resume ended it
		if t.stream != 0 {
			if isnil(c.h2) {
				continue
			}
			mut h := c.h2
			s := h.parked(t.stream, t.serial)
			if s < 0 {
				continue
			}
			h.streams[s].park_val = r.val
			h.streams[s].park_err = r.err
			// the stream's timer finds it answered and is dropped (h2_resume)
		} else {
			if !isnil(c.h2) || !c.waiting || !c.io.pending.parking || c.wait_serial != t.serial {
				continue
			}
			c.io.pending.driver_val = r.val
			c.io.pending.driver_err = r.err
			// the timer that was going to answer this wait must not answer the next one
			c.wait_serial = next_serial(c.wait_serial)
		}
		l.answer(Waiter{
			fd:     t.fd
			gen:    t.gen
			stream: t.stream
		})
	}
	l.driver_resumes.clear() // keeps its capacity
}

// fire writes every deferred response that is due, then serves what was pipelined
// behind each. A timer whose connection has closed (or been reused), or whose HTTP/2
// stream was reset, is dropped.
fn (mut l Loop) fire() {
	if l.w.timers.a.len == 0 {
		return
	}
	now := time.sys_mono_now()
	for l.w.timers.a.len > 0 && l.w.timers.due_at() <= now {
		t := l.w.timers.pop()
		mut c := l.conns.get(t.fd)
		if isnil(c) || c.gen != t.gen {
			continue
		}
		l.w.lend(mut c)
		if t.tick != 0 {
			if !l.w.st_tick(mut c, t.stream, t.cb(), t.arg) {
				l.w.settle(mut c)
				continue
			}
		} else if t.stream != 0 {
			if isnil(c.h2) || !l.w.h2_resume(mut c, t.stream) {
				l.w.settle(mut c)
				continue
			}
		} else if c.waiting && t.serial == c.wait_serial {
			l.w.resume(mut c)
		} else {
			l.w.settle(mut c)
			continue
		}
		l.after_wait(mut c, t.fd)
	}
}

// after_wait serves what was pipelined behind a deferred response and arms the
// connection's next deadline. fd is the connection the timer, kick or reply named.
fn (mut l Loop) after_wait(mut c Conn, fd int) {
	l.drain(mut c)
	l.read_pending(mut c)
	if c.fd >= 0 && !c.out_armed && !c.lingering && !l.h2_held_deadline(mut c) {
		c.deadline_ms = l.now + if c.reading {
			l.opts.read_timeout.milliseconds()
		} else {
			l.opts.idle_timeout.milliseconds()
		}
	}
	l.settle(fd)
}

// settle hands the buffers the connection on fd left empty back to the worker's
// pools, once an event on it is handled (Worker.settle).
@[inline]
fn (mut l Loop) settle(fd int) {
	mut c := l.conns.get(fd)
	if !isnil(c) {
		l.w.settle(mut c)
	}
}

// drain_inbox writes the WebSocket messages other threads (and this worker's own
// callbacks) posted, then flushes every connection that got one.
fn (mut l Loop) drain_inbox() {
	mut n := u64(0)
	C.read(l.inbox.efd, &n, 8)
	l.inbox.take(mut l.posts)
	l.inbox.take_kicks(mut l.kicks)
	for i in 0 .. l.kicks.len {
		k := l.kicks[i]
		mut c := l.conns.get(k.fd)
		if isnil(c) || c.gen != k.gen || !c.waiting || c.wait_serial != k.serial {
			continue
		}
		// the timer that was going to answer this wait must not answer the next one
		c.wait_serial++
		if c.wait_serial == 0 {
			c.wait_serial = 1
		}
		l.w.lend(mut c)
		l.w.resume(mut c)
		l.after_wait(mut c, k.fd)
	}
	l.kicks.clear()
	for i in 0 .. l.posts.len {
		l.w.deliver(l.posts[i], &l.conns, mut l.touched)
		l.posts[i] = unsafe { nil } // let the message go
	}
	l.posts.clear()
	for i in 0 .. l.touched.len {
		mut c := l.touched[i]
		l.touched[i] = unsafe { nil }
		c.touched = false
		if c.fd >= 0 && !c.out_armed {
			l.flush(mut c)
		}
		if c.fd >= 0 {
			l.w.settle(mut c)
		}
	}
	l.touched.clear()
}

fn (mut l Loop) ctl(op int, fd int, events u32) bool {
	mut ev := C.epoll_event{}
	ev.events = events
	ev.data.fd = fd
	return C.epoll_ctl(l.epfd, op, fd, &ev) == 0
}

// listener_index is the Listener whose socket fd is, or -1 for a connection.
fn (l &Loop) listener_index(fd int) int {
	for i, lfd in l.lfds {
		if lfd == fd {
			return i
		}
	}
	return -1
}

fn (mut l Loop) accept_all(li int) {
	lfd := l.lfds[li]
	srv := l.srvs[li]
	for {
		fd := C.accept4(lfd, unsafe { nil }, unsafe { nil }, C.SOCK_NONBLOCK | C.SOCK_CLOEXEC)
		if fd < 0 {
			if C.errno == C.EMFILE || C.errno == C.ENFILE {
				// out of fds: the backlog keeps the listeners readable, so stop polling them until sweep
				for x in l.lfds {
					l.ctl(C.EPOLL_CTL_DEL, x, 0)
				}
				l.paused = true
			}
			// EAGAIN, or an error the next readiness event retries
			return
		}
		mut counted := false
		if l.opts.max_conns > 0 {
			if !l.count.try_add(l.opts.max_conns) {
				if isnil(srv) {
					// a TLS client could not read a plaintext 503
					C.send(fd, busy_msg.str, busy_msg.len, C.MSG_NOSIGNAL)
				}
				C.close(fd)
				continue
			}
			counted = true
		}
		one := i32(1) // C's int, as in listen_reuseport
		C.setsockopt(fd, C.IPPROTO_TCP, C.TCP_NODELAY, &one, sizeof(i32))
		mut c := l.conn_for(fd)
		c.reset(fd)
		// a Conn is not tied to one fd, so its generation comes from the worker
		l.w.gen++
		c.gen = l.w.gen
		c.counted = counted
		c.deadline_ms = l.now + l.opts.idle_timeout.milliseconds()
		c.h2_ok = l.h2c[li]
		c.h2_only = l.h2only[li]
		if !isnil(srv) {
			// the handshake runs under the read timeout, like a partial request
			c.deadline_ms = l.now + l.opts.read_timeout.milliseconds()
			if !l.tls.start(mut c, srv, mut l.w) {
				l.conns.delete(fd)
				c.fd = -1
				if counted {
					l.count.release()
				}
				l.free << c // cold: setup failure
				C.close(fd)
				continue
			}
		}
		if !l.ctl(C.EPOLL_CTL_ADD, fd, u32(C.EPOLLIN) | u32(C.EPOLLRDHUP)) {
			// ENOMEM or ENOSPC (max_user_watches): never readable, so close it now
			// rather than hold it, and its max_conns slot, until the idle timeout
			l.close(mut c) // cold: setup failure
		}
	}
}

fn (mut l Loop) conn_for(fd int) &Conn {
	// fd numbers are shared by all workers, so a Conn is pooled per worker rather than
	// kept per fd: a worker holds as many as it ever had open at once.
	// without buffers: lend gives them when there is something to read or write
	mut c := if l.free.len > 0 { l.free.pop() } else { l.new_conn() }
	l.conns.set(fd, c)
	return c
}

// new_conn allocates a Conn past the worker's peak. cold: once per Conn ever pooled.
fn (mut l Loop) new_conn() &Conn {
	c := &Conn{}
	l.all << c
	if l.all.len % 1024 == 0 {
		gc_headroom()
	}
	return c
}

// gc_pace doubles the GC heap, up to gc_heap_max, when more than gc_max_per_sec
// collections ran since the last call (a second ago); it returns the count now. Boehm
// collects every few MiB allocated on its 8 MiB starting heap, and each collection
// stops every worker while one thread marks: handlers allocating ~7 KB a request
// (async-db, fortunes) at 32 workers spent half the time stopped. Marking costs what
// is live, not the heap's size, so a larger heap only makes collections rarer.
// Handlers that allocate little never reach the rate, and their heap stays small.
fn gc_pace(last u64) u64 {
	$if gcboehm ? {
		n := C.GC_get_gc_no()
		heap := gc_heap()
		if last > 0 && n - last > gc_max_per_sec && heap < gc_heap_max {
			_ = C.GC_expand_hp(heap)
		}
		return n
	}
	return 0
}

// gc_heap is the GC heap's size with the free blocks Boehm gave back to the system,
// which it maps again before it collects for want of them.
fn gc_heap() u64 {
	$if gcboehm ? {
		return C.GC_get_heap_size() + C.GC_get_unmapped_bytes()
	}
	return 0
}

// on_other handles an event on anything but a connection.
fn (mut l Loop) on_other(fd int, ev u32) {
	if fd == l.tick {
		n := u64(0)
		C.read(fd, &n, 8)
		l.last_sweep = l.now - 1000 // sweep this turn: a tick can come 999 ms after the last one
		return
	}
	if fd == l.inbox.efd {
		l.drain_inbox()
		return
	}
	if !isnil(l.quic) {
		qi := l.quic.fd_index(fd)
		if qi >= 0 {
			mut q := l.quic
			l.tls.quic_read(mut q, qi)
			return
		}
	}
	li := l.listener_index(fd)
	if li >= 0 {
		l.accept_all(li)
		return
	}
	if fd < l.peers.len && !isnil(l.peers[fd]) {
		mut peer := l.peers[fd]
		l.on_peer(mut peer, ev)
	}

	if fd < l.driver_by_fd.len && l.driver_by_fd[fd] >= 0 {
		idx := l.driver_by_fd[fd]
		mut d := l.drivers[idx]
		// its address, not a copy: V 0.5.3 moves a local passed as mut to the heap
		mut io := unsafe { &l.driver_ios[idx] }
		if ev & (u32(C.EPOLLIN) | u32(C.EPOLLERR) | u32(C.EPOLLHUP)) != 0 {
			d.readable(mut io, fd)
		}
		// driver may have called io.unwatch(fd) inside readable() on ERR/HUP
		if fd < l.driver_by_fd.len && l.driver_by_fd[fd] >= 0 {
			if ev & (u32(C.EPOLLOUT) | u32(C.EPOLLERR) | u32(C.EPOLLHUP)) != 0 {
				d.writable(mut io, fd)
			}
		}
		return
	}
}

fn (mut l Loop) on_event(mut c Conn, ev u32) {
	if _unlikely_(ev & (u32(C.EPOLLERR) | u32(C.EPOLLHUP)) != 0) {
		l.close(mut c)
		return
	}
	if _unlikely_(c.lingering) {
		l.discard(mut c)
		return
	}
	if !isnil(c.tls) {
		c.tls.readable()
		if _unlikely_(c.tls.handshaking) {
			if l.tls.fresh(c.tls) {
				l.queue_handshake(mut c)
			} else {
				l.handshake(mut c)
			}
			return
		}
	}
	if c.out_armed {
		if ev & u32(C.EPOLLOUT) != 0 {
			l.flush(mut c)
			if c.fd >= 0 && !c.out_armed && !c.lingering {
				l.drain(mut c)
				l.read_pending(mut c)
			}
		}
		return
	}
	if ev & (u32(C.EPOLLIN) | u32(C.EPOLLRDHUP)) != 0 {
		l.on_readable(mut c)
	}
}

// queue_handshake defers c's first handshake step to next_handshake.
fn (mut l Loop) queue_handshake(mut c Conn) {
	if !c.hs_queued {
		c.hs_queued = true
		l.hs << c.fd // cold: grows to the most handshakes ever waiting at once
	}
}

// next_handshake runs the oldest queued handshake step: a client's first one, or any with
// an https upstream (peer_handshake). A client's first step signs with
// the certificate's key: milliseconds of CPU with RSA, where a request takes
// microseconds. Run as they came, a burst of new connections held every open
// connection on the worker behind all of their handshakes (tens of milliseconds
// when a client opens hundreds at once); one per turn of the loop, with what is
// ready served in between, holds them behind one at most.
fn (mut l Loop) next_handshake() {
	for l.hs_head < l.hs.len {
		fd := l.hs[l.hs_head]
		l.hs_head++
		// the fd may have closed, or been reused by a connection queued again later
		mut c := l.conns.get(fd)
		if !isnil(c) && c.hs_queued {
			c.hs_queued = false
			l.handshake(mut c)
			l.settle(fd)
			break
		}
		if fd < l.peers.len && !isnil(l.peers[fd]) && l.peers[fd].hs_queued {
			mut peer := l.peers[fd]
			l.peer_handshake(mut peer)
			break
		}
	}
	if l.hs_head == l.hs.len && l.hs_head > 0 {
		l.hs.clear()
		l.hs_head = 0
	}
}

// handshake advances a TLS handshake. Once it is done the connection reads like
// any other; the client's first request may already be buffered.
fn (mut l Loop) handshake(mut c Conn) {
	l.w.lend(mut c)
	mut t := c.tls
	r := l.tls.handshake(mut t)
	if r == hs_failed {
		l.close(mut c)
		return
	}
	if r == hs_want_write && !c.out_armed {
		l.ctl(C.EPOLL_CTL_MOD, c.fd, u32(C.EPOLLOUT))
		c.out_armed = true
	} else if r != hs_want_write && c.out_armed {
		l.ctl(C.EPOLL_CTL_MOD, c.fd, u32(C.EPOLLIN) | u32(C.EPOLLRDHUP))
		c.out_armed = false
	}
	if r == hs_done {
		c.deadline_ms = l.now + l.opts.idle_timeout.milliseconds()
		if c.tls.h2 {
			// ALPN chose h2: our SETTINGS go out now, the client's preface comes next
			l.w.lend(mut c)
			l.w.h2_open(mut c)
		}
		l.on_readable(mut c)
	}
}

// read_pending reads input a TLS session already holds: epoll reports only the
// socket, so once output stops blocking the connection nothing else would.
fn (mut l Loop) read_pending(mut c Conn) {
	if c.fd >= 0 && !c.out_armed && !isnil(c.tls) && l.tls.pending(c.tls) {
		l.on_readable(mut c)
	}
}

// plain_io is whether c's socket carries plaintext as the application sees it:
// cleartext, or TLS whose records the kernel does (kTLS), unless a KeyUpdate is due:
// that goes out through TlsConn.write, before the next byte.
@[inline]
fn (c &Conn) plain_io() bool {
	return isnil(c.tls) || (c.tls.ktls && !c.tls.tx_update)
}

// read is recv over the connection's transport: bytes read, 0 when the peer closed,
// -1 when nothing is available now, -2 on error.
fn (mut l Loop) read(mut c Conn, buf &u8, n int) int {
	if !isnil(c.tls) {
		mut t := c.tls
		return l.tls.read(mut t, buf, n)
	}
	for {
		r := int(C.recv(c.fd, buf, n, 0))
		if r >= 0 {
			return r
		}
		if C.errno != C.EINTR {
			break
		}
	}
	return if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK { -1 } else { -2 }
}

// write is send over the connection's transport: bytes taken, -1 when the socket is
// full, -2 on error.
fn (mut l Loop) write(mut c Conn, buf &u8, n int) int {
	if !isnil(c.tls) {
		mut t := c.tls
		return l.tls.write(mut t, buf, n)
	}
	for {
		r := int(C.send(c.fd, buf, n, C.MSG_NOSIGNAL))
		if r >= 0 {
			return r
		}
		if C.errno != C.EINTR {
			break
		}
	}
	return if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK { -1 } else { -2 }
}

fn (mut l Loop) on_readable(mut c Conn) {
	l.w.lend(mut c)
	for {
		max_total := if isnil(c.ws) {
			l.opts.limits.max_header_bytes + l.opts.limits.max_body_bytes + 64 * 1024
		} else {
			c.ws.max_message + 64 * 1024
		}
		if _unlikely_(c.io.rbuf.len == c.io.rbuf.cap) {
			if c.io.rbuf.cap >= max_total {
				if !isnil(c.ws) || c.waiting || !isnil(c.st) || !isnil(c.h2) {
					// input piling up behind a WebSocket message, a deferred response, a
					// stream, or HTTP/2 frames not taken (they are at most 16 KiB, so never
					// one request)
					l.close(mut c)
					return
				}
				// one request larger than the limits, which framing has not refused yet:
				// a chunked body whose size lines push it past them
				l.w.refuse(mut c, http1.HttpError{
					status: 413
					reason: 'payload too large'
				})
				unsafe {
					c.io.rbuf.len = 0
				}
				c.reading = false
				l.flush(mut c)
				return
			}
			unsafe { c.io.rbuf.grow_cap(c.io.rbuf.cap) } // cold: a request larger than the buffer
		}
		spare := c.io.rbuf.cap - c.io.rbuf.len
		n := l.read(mut c, unsafe { &u8(c.io.rbuf.data) + c.io.rbuf.len }, spare)
		if _unlikely_(n == 0 || n == -2) {
			l.close(mut c)
			return
		}
		if n < 0 {
			return
		}
		unsafe {
			c.io.rbuf.len += n
		}
		if !isnil(c.h2) {
			c.h2.read_ahead = !isnil(c.tls) && c.tls.read_ahead()
		}
		was_reading := c.reading
		was_closing := c.ws_closing // our Close is out: the read timeout runs from then
		reqs_before := l.w.requests
		l.drain(mut c)
		if c.fd < 0 || c.out_armed || c.lingering {
			return
		}
		if l.h2_held_deadline(mut c) {
		} else if !isnil(c.ws) {
			if !was_closing {
				c.deadline_ms = l.ws_deadline(c)
			}
		} else if c.reading && (!was_reading || l.w.requests != reqs_before) {
			c.deadline_ms = l.now + l.opts.read_timeout.milliseconds()
		} else if !c.reading {
			c.deadline_ms = l.now + l.opts.idle_timeout.milliseconds()
		}
		if n < spare && c.plain_io() {
			// short read: the socket is drained, epoll reports more. Not for TLS on
			// mbedtls: a read returns at most one record, so read until it would block.
			return
		}
	}
}

// drain serves buffered requests and flushes until nothing more can be done now.
fn (mut l Loop) drain(mut c Conn) {
	for {
		before := c.io.rbuf.len
		l.w.process(mut c)
		l.flush(mut c)
		if c.fd < 0 || c.out_armed || c.lingering || c.io.rbuf.len == before {
			return
		}
	}
}

fn (mut l Loop) flush(mut c Conn) {
	// send_batch finishes it, with what was added to wbuf meanwhile
	if c.sending {
		return
	}
	l.w.lend(mut c) // HTTP/2 output held in slots, and streams, write into wbuf here
	if !isnil(c.h2) {
		l.w.lend_big(mut c)
	}
	mut drained := 0 // what on_drain wrote in this flush
	mut ended := false // and whether it ended its stream
	mut moved := false // whether the socket took anything: write progress
	if c.io.woff < c.io.wbuf.len && !isnil(l.ring) && !l.direct && c.plain_io() && !c.out_armed
		&& l.queue_send(mut c) {
		return
	}
	for {
		for c.io.woff < c.io.wbuf.len {
			n := l.write(mut c, unsafe { &u8(c.io.wbuf.data) + c.io.woff }, c.io.wbuf.len - c.io.woff)
			if _unlikely_(n < 0) {
				if n == -1 {
					l.arm_out(mut c, moved)
					return
				}
				l.close(mut c)
				return
			}
			c.io.woff += n
			moved = moved || n > 0
		}
		unsafe {
			c.io.wbuf.len = 0
		}
		c.io.woff = 0
		// TLS 1.3 takes what it seals: records the socket has not taken wait in the
		// session, and wbuf, empty, goes back to the pool meanwhile (Worker.settle)
		if !isnil(c.tls) && c.tls.out_pending() {
			r := c.tls.push()
			if r == -1 {
				l.arm_out(mut c, moved)
				return
			}
			if r == -2 {
				l.close(mut c)
				return
			}
			moved = true
		}
		if c.io.file_fd >= 0 {
			if !l.send_file(mut c, moved) {
				return
			}
			continue
		}
		// HTTP/2 output that flow control held back goes out as the socket takes it,
		// then its streams with nothing left to send write more, if they generate
		if !isnil(c.h2) {
			if l.w.h2_pump(mut c) {
				continue
			}
			if c.h2.streaming == 0 {
				break
			}
			if drained >= stream_drain_max {
				l.arm_out(mut c, true) // as below
				return
			}
			n := l.w.h2_drain(mut c)
			if n == 0 && c.io.wbuf.len == 0 {
				break
			}
			drained += n
			continue
		}
		// a stream whose output is all out writes more, if it generates its body
		if isnil(c.st) {
			break
		}
		if drained >= stream_drain_max {
			// a client that takes everything at once does not hold the worker: the rest
			// waits for the next turn of the loop, which EPOLLOUT gives at once
			l.arm_out(mut c, true)
			return
		}
		if !l.w.st_drain(mut c) {
			break
		}
		drained += c.io.wbuf.len
		ended = isnil(c.st)
	}
	if c.close_after {
		if c.linger {
			l.linger(mut c)
		} else {
			l.close(mut c)
		}
		return
	}
	if c.out_armed {
		l.ctl(C.EPOLL_CTL_MOD, c.fd, u32(C.EPOLLIN) | u32(C.EPOLLRDHUP))
		c.out_armed = false
		if !l.h2_held_deadline(mut c) {
			c.deadline_ms = if !isnil(c.ws) {
				l.ws_deadline(c)
			} else if c.reading {
				l.now + l.opts.read_timeout.milliseconds()
			} else {
				l.now + l.opts.idle_timeout.milliseconds()
			}
		}
	}
	if ended && c.io.rbuf.len > 0 {
		l.drain(mut c) // the stream ended: requests the client pipelined behind it are next
	}
}

// queue_send copies c's output into the batch's slab, so that wbuf, emptied, goes back
// to the pool when the event is done, as with send(). False when the output is larger
// than send_copy_max or the batch is full: flush sends it at once.
fn (mut l Loop) queue_send(mut c Conn) bool {
	n := c.io.wbuf.len - c.io.woff
	if n > send_copy_max || l.nsend == ring_entries {
		return false
	}
	if l.slab.len + n > l.slab.cap {
		if l.slab.cap >= send_slab_max {
			return false
		}
		unsafe { l.slab.grow_cap(l.slab.cap) } // cold: to the busiest turn; nothing is submitted yet
	}
	off := l.slab.len
	unsafe {
		vmemcpy(&u8(l.slab.data) + off, &u8(c.io.wbuf.data) + c.io.woff, n)
		l.slab.len += n
		c.io.wbuf.len = 0
	}
	c.io.woff = 0
	mut e := unsafe { &C.viltrum_send(l.sendq.data) + l.nsend }
	e.fd = c.fd
	e.off = off
	e.len = n
	l.sconns[l.nsend] = c
	c.send_slot = i16(l.nsend)
	l.nsend++
	c.sending = true
	return true
}

// send_batch gives the kernel the turn's queued sends in one call (ring_linux.h), then
// finishes each connection's flush as if send() had taken what the ring did: the rest
// of its output, a file, closing, and requests pipelined behind. Every send has
// completed when the call returns: nothing here moves a buffer the kernel still reads.
@[direct_array_access]
fn (mut l Loop) send_batch() {
	if C.viltrum_ring_batch(l.ring, l.sendq.data, l.nsend, l.slab.data) < 0 {
		// cold: the ring failed; what did not go out is flushed with send()
		C.viltrum_ring_free(l.ring)
		l.ring = unsafe { nil }
	}
	l.direct = true
	for i in 0 .. l.nsend {
		e := unsafe { &C.viltrum_send(l.sendq.data) + i }
		if e.fd < 0 {
			continue
		}
		mut c := l.sconns[i]
		c.sending = false
		if !isnil(c.tls) && e.sent > 0 {
			mut t := c.tls
			l.tls.spend(mut t, e.sent) // kTLS: the kernel sealed it
		}
		if e.sent == e.len && c.io.wbuf.len == 0 && !c.close_after && c.io.file_fd < 0 && isnil(c.st)
			&& isnil(c.h2) {
			// all out and nothing behind it: flush would only lend buffers and settle take them back
			if c.io.rbuf.len > 0 {
				l.drain(mut c)
				l.settle(e.fd)
			}
			continue
		}
		if e.sent < e.len {
			// cold: the socket did not take all of it; the rest goes before what was added since
			l.w.lend(mut c)
			c.io.wbuf.prepend(l.slab[e.off + e.sent..e.off + e.len]) // cold: a full socket
		}
		l.flush(mut c)
		if c.fd >= 0 && !c.out_armed && !c.lingering && c.io.rbuf.len > 0 {
			l.drain(mut c)
		}
		l.settle(e.fd)
	}
	l.direct = false
	l.nsend = 0
	unsafe {
		l.slab.len = 0
	}
}

// h2_held_deadline gives an HTTP/2 connection whose output waits on the client's
// windows the write timeout, counted from when that output last moved: frames that
// move none of it (PING, unknown types) do not put it off. False when nothing waits.
fn (mut l Loop) h2_held_deadline(mut c Conn) bool {
	if isnil(c.h2) || c.h2.sending == 0 {
		return false
	}
	mut h := c.h2
	if h.sent != h.sent_seen {
		h.sent_seen = h.sent
		h.progress = l.now
	}
	c.deadline_ms = h.progress + l.opts.write_timeout.milliseconds()
	return true
}

// arm_out waits for the socket to take more output; reading pauses meanwhile. The
// write timeout counts from the last write progress: it starts when the socket
// first fills and is put off only when progressed says the socket took something
// since. A stream timer or a resumed response that only adds to wbuf while the
// client reads nothing does not keep the connection alive.
fn (mut l Loop) arm_out(mut c Conn, progressed bool) {
	if !c.out_armed {
		l.ctl(C.EPOLL_CTL_MOD, c.fd, u32(C.EPOLLOUT))
		c.out_armed = true
	} else if !progressed {
		return
	}
	c.deadline_ms = l.now + l.opts.write_timeout.milliseconds()
}

// send_file moves the streamed file on once wbuf is out: on cleartext and kTLS straight
// from the page cache to the socket (sendfile; the kernel seals kTLS records), over TLS
// on mbedtls one buffer at a time through wbuf, which flush then writes. False when the socket is full (EPOLLOUT armed) or
// the connection was closed; true when there is more for flush to do or it is done.
// moved says whether this flush already made write progress before the file.
fn (mut l Loop) send_file(mut c Conn, moved bool) bool {
	mut progressed := moved
	if !c.plain_io() {
		n := if c.io.file_left < c.io.wbuf.cap { c.io.file_left } else { i64(c.io.wbuf.cap) }
		got := http1.read_at(c.io.file_fd, c.io.wbuf.data, n, c.io.file_off)
		if got <= 0 {
			l.close(mut c) // the file shrank: the promised Content-Length cannot be kept
			return false
		}
		unsafe {
			c.io.wbuf.len = int(got)
		}
		c.io.file_off += got
		c.io.file_left -= got
		if c.io.file_left == 0 {
			c.end_file()
		}
		return true
	}
	for c.io.file_left > 0 {
		chunk := if c.io.file_left < sendfile_max { c.io.file_left } else { sendfile_max }
		r := C.sendfile(c.fd, c.io.file_fd, &c.io.file_off, u64(chunk)) // advances file_off
		if r > 0 {
			c.io.file_left -= r
			progressed = true
			if !isnil(c.tls) {
				mut t := c.tls
				l.tls.spend(mut t, int(r)) // kTLS: the kernel sealed it
				if c.tls.tx_update && c.io.file_left > 0 {
					return true // cold: the KeyUpdate goes first, through flush and write
				}
			}
			continue
		}
		if r < 0 && (C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK) {
			l.arm_out(mut c, progressed)
			return false
		}
		if r < 0 && C.errno == C.EINTR {
			continue
		}
		l.close(mut c) // an error, or the file shrank (0)
		return false
	}
	c.end_file()
	return true
}

// linger closes a connection whose client may still be sending: the rest of a
// refused request, or requests pipelined behind a close. Closing with input unread
// makes the kernel answer with RST, and a client still writing its body may then
// lose the response before reading it. So the write side is shut (FIN after the
// response) and input is read and dropped until the client closes, stays quiet for
// linger_idle_ms, or linger_max_ms pass, as nginx's lingering close does. The socket's
// receive buffer shrinks first: a client that floods meanwhile would otherwise get
// megabytes queued in the kernel for it before the worker reads them, on every such
// connection at once; TCP flow control slows it to what is read instead.
fn (mut l Loop) linger(mut c Conn) {
	small := i32(linger_rcvbuf)
	C.setsockopt(c.fd, C.SOL_SOCKET, C.SO_RCVBUF, &small, sizeof(i32))
	if !isnil(c.tls) {
		l.w.lend(mut c) // close_notify is sealed in the record buffer
		mut t := c.tls
		l.tls.close(mut t) // close_notify; what the client sends next is not decrypted
		c.tls = unsafe { nil }
	}
	if c.out_armed {
		l.ctl(C.EPOLL_CTL_MOD, c.fd, u32(C.EPOLLIN) | u32(C.EPOLLRDHUP))
		c.out_armed = false
	}
	C.shutdown(c.fd, C.SHUT_WR)
	c.lingering = true
	c.reading = false
	l.w.hold(mut c)
	c.io.linger_end = l.now + linger_max_ms
	c.deadline_ms = l.now + linger_idle_ms
	l.discard(mut c)
}

// discard reads and drops a lingering connection's input; it closes the connection
// once the client has closed its side. A few reads per event, so a client that keeps
// sending cannot hold the worker.
fn (mut l Loop) discard(mut c Conn) {
	l.w.lend(mut c) // what is read is dropped: rbuf is scratch, and stays empty
	for _ in 0 .. 16 {
		n := int(C.recv(c.fd, c.io.rbuf.data, c.io.rbuf.cap, 0))
		if n > 0 {
			idle := l.now + linger_idle_ms
			c.deadline_ms = if idle < c.io.linger_end { idle } else { c.io.linger_end }
			continue
		}
		if n < 0 && C.errno == C.EINTR {
			continue
		}
		if n < 0 && (C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK) {
			return
		}
		l.close(mut c)
		return
	}
}

// ws_deadline is when a quiet WebSocket connection times out: the handler's idle
// timeout (0: never), or the read timeout while our Close waits for the client's.
fn (l &Loop) ws_deadline(c &Conn) i64 {
	if c.ws_closing {
		return l.now + l.opts.read_timeout.milliseconds()
	}
	ms := c.ws.idle_timeout.milliseconds()
	return if ms > 0 { l.now + ms } else { max_i64 }
}

fn (mut l Loop) close(mut c Conn) {
	if c.fd < 0 {
		return
	}
	if !isnil(c.ws) {
		l.w.ws_end(mut c)
	}
	if !isnil(c.st) {
		l.w.st_end(mut c)
	}
	if !isnil(c.h2) {
		l.w.h2_end_streams(mut c)
		c.h2.close_streams()
		c.h2 = unsafe { nil }
	}
	c.end_file()
	c.hs_queued = false
	if c.sending {
		// not given to the kernel yet (send_batch runs before the next wait): drop it
		mut e := unsafe { &C.viltrum_send(l.sendq.data) + int(c.send_slot) }
		e.fd = -1
		c.sending = false
	}
	// the result does not matter: closing the fd, never dup'd, drops it from epoll too
	l.ctl(C.EPOLL_CTL_DEL, c.fd, 0)
	if !isnil(c.tls) {
		l.w.lend(mut c) // close_notify is sealed in the record buffer
		mut t := c.tls
		l.tls.close(mut t)
		c.tls = unsafe { nil }
	}
	if !isnil(c.tls_keep) {
		mut t := c.tls_keep
		l.w.tls_settle(mut t, true)
	}
	C.close(c.fd)
	if c.counted {
		l.count.release()
		c.counted = false
	}
	l.conns.delete(c.fd)
	c.fd = -1
	if !c.idle() {
		c.io.clear()
		l.w.release(mut c)
	}
	if !isnil(c.live) {
		l.w.ws_held -= c.live.ws_msg.len // a fragmented message cut short
		unsafe {
			c.live.ws_msg.len = 0
		}
		if c.live.ws_msg.cap > shrink_rbuf_above {
			c.live.ws_msg = []u8{} // cold: a large fragmented message
		}
	}
	l.free << c // cold: grows only past the worker's peak
}

fn (mut l Loop) sweep() {
	if l.pin.own.len > 0 && l.pin.moves(C.viltrum_thread_cpu_ns(), i64(time.sys_mono_now())) {
		l.pin.follow()
	}
	if l.gc_watch {
		l.gc_no = gc_pace(l.gc_no)
	}
	if l.paused {
		// a failed re-add leaves paused set so the next sweep retries
		l.paused = false
		for x in l.lfds {
			if !l.ctl(C.EPOLL_CTL_ADD, x, u32(C.EPOLLIN)) && C.errno != C.EEXIST {
				l.paused = true
			}
		}
	}
	for mut srv in l.srvs {
		if !isnil(srv) {
			l.tls.reload(mut srv)
		}
	}
	l.sweep_peers()
	for i in 0 .. l.all.len {
		mut c := l.all[i]
		if c.fd < 0 {
			continue
		}
		if !isnil(c.st) && !c.out_armed {
			// a stream runs as long as its handler likes: the client is expected to stay
			// quiet. Only output that does not move times it out.
			l.w.lend(mut c)
			if l.w.st_heartbeat(mut c, l.now) {
				l.flush(mut c)
			}
			l.settle(c.fd)
			continue
		}
		if !isnil(c.h2) && c.h2.streaming > 0 && !c.out_armed && l.w.h2_heartbeats(mut c, l.now) {
			l.flush(mut c)
			l.settle(c.fd)
			if c.fd < 0 {
				continue
			}
		}
		// a waiting connection is answered by its timer, not timed out
		if c.waiting || c.h2_waits() || l.now <= c.deadline_ms {
			continue
		}
		l.close(mut c)
	}
	// a stream ended above may have let a pipelined request run and fetch
	if l.w.ready.len > 0 || l.w.fails.len > 0 {
		l.kick()
	}
}
