module engine

import net
import os
import runtime
import sync.stdatomic
import viltrum.router

#include <sched.h>

fn C.sched_getaffinity(pid int, size u64, mask voidptr) int
fn C.sched_setaffinity(pid int, size u64, mask voidptr) int
fn C.getsockname(fd i32, addr voidptr, len &u32) i32

const listen_backlog = 4096

// ConnCount is the process-wide connection count behind max_conns, and what the
// workers share for HTTP/3.
@[heap]
struct ConnCount {
mut:
	active i64
	failed i64 // workers that could not start
	// HTTP/3: worker w's UDP sockets (quic_fds[w], in listener order), whether
	// datagrams are steered by connection ID (viltrum_udp_steer), and each worker's
	// QUIC connections, by which a new one is sent to the least loaded worker
	quic_fds   [][]int
	quic_steer bool
	quic_load  []i64
}

// try_add takes a slot unless max are taken; approximate under races, which is
// fine for a soft limit.
fn (mut cc ConnCount) try_add(max int) bool {
	if stdatomic.add_i64(&cc.active, 1) > max {
		stdatomic.sub_i64(&cc.active, 1)
		return false
	}
	return true
}

fn (mut cc ConnCount) release() {
	stdatomic.sub_i64(&cc.active, 1)
}

// serve runs one epoll worker per CPU, each with its own SO_REUSEPORT listener, and
// blocks until SIGINT/SIGTERM or opts.stop asks it to stop.
pub fn serve(addr string, r &router.Router, opts Options) ! {
	serve_workers([Listener{
		addr: addr
	}], r, opts, unsafe { nil })!
}

// serve_listeners is serve for several addresses at once, cleartext or TLS: every
// worker listens on all of them. Certificates are loaded before any socket opens,
// so a bad path fails here rather than in the workers.
// tls_record_path names where TLS 1.3 records get sealed, for the startup line. It
// reads /sys/module/tls because a container cannot autoload the module, so its absence
// at startup means the kernel will not take the records (RFC: mbedtls carries them).
fn tls_record_path(own bool) string {
	if own {
		return 'tls records: own stack'
	}
	if no_ktls_env() {
		return 'tls records: mbedtls (kTLS off by VILTRUM_NO_KTLS)'
	}
	if os.exists('/sys/module/tls') {
		return 'tls records: kernel (kTLS)'
	}
	return 'tls records: mbedtls (tls kernel module not loaded)'
}

pub fn serve_listeners(listeners []Listener, r &router.Router, opts Options) ! {
	if listeners.len == 0 {
		return error('viltrum: no listeners')
	}
	mut ops := unsafe { &TlsOps(nil) }
	mut own := false
	for ln in listeners {
		if t := ln.tls {
			if isnil(ops) {
				tls_init()!
				ops = new_tls_ops()
			}
			own = own || t.own_stack
			mut probe := new_tls_server(t, false, ln.http2)!
			probe.free()
		}
	}
	if !isnil(ops) {
		// one startup line naming where TLS records are made, so a run can tell kernel
		// (kTLS) from mbedtls software records without a packet capture
		eprintln('[viltrum] ${tls_record_path(own)}')
	}
	serve_workers(listeners, r, opts, ops)!
}

// serve_workers runs the workers. tls is the table of the TLS and HTTP/3 code (tls_ops_linux.c.v),
// nil when no listener has a certificate: only serve_listeners passes one, so an app that
// calls serve alone does not link that code.
fn serve_workers(listeners []Listener, r &router.Router, opts Options, tls &TlsOps) ! {
	n := worker_count(opts.workers)
	mut stop := if isnil(opts.stop) { new_stop() } else { opts.stop }
	mut lns := listeners.clone()
	lfds := open_listeners(mut lns, n)!
	if opts.handle_signals {
		os.signal_opt(.int, fn [mut stop] (_ os.Signal) {
			stop.request()
		}) or {}
		os.signal_opt(.term, fn [mut stop] (_ os.Signal) {
			stop.request()
		}) or {}
	}
	// sendfile has no MSG_NOSIGNAL: a peer gone mid-file must fail the write, not end the
	// process (cleartext, and kTLS sessions, which send files with it too). Process-wide,
	// as nginx and mbedtls' net_prepare do: os.signal_ignore only blocks it in this thread.
	unsafe { C.signal(C.SIGPIPE, C.SIG_IGN) }
	for ln in lns {
		scheme := if _ := ln.tls { 'https' } else { 'http' }
		eprintln('[viltrum] listening on ${scheme}://${ln.addr} (${n} workers)')
	}
	mut hub := if isnil(opts.hub) { new_hub() } else { opts.hub }
	hub.open(n) or {
		for fds in lfds {
			for fd in fds {
				C.close(fd)
			}
		}
		return err
	}
	mut count := &ConnCount{}
	count.open_udp(lns, n) or {
		hub.close()
		for fds in lfds {
			for fd in fds {
				C.close(fd)
			}
		}
		return err
	}
	mut threads := []thread{}
	// one worker per CPU of the mask: while it is busy (Pin) worker i stays on the i-th, its
	// cache and its connections with it. With fewer workers the scheduler places them.
	mask := affinity()
	pin := opts.pin_workers && env_int('VILTRUM_PIN', 1) != 0 && mask_cpus(mask) == n
	for i in 1 .. n {
		cpu := if pin { nth_cpu(mask, i) } else { -1 }
		threads << spawn run_worker(i, cpu, lfds[i], lns, r, opts, tls, hub, mut stop, mut count)
	}
	cpu0 := if pin { nth_cpu(mask, 0) } else { -1 }
	run_worker(0, cpu0, lfds[0], lns, r, opts, tls, hub, mut stop, mut count)
	if pin {
		set_affinity(mask) // worker 0 ran on the caller's thread: give it its CPUs back
	}
	threads.wait()
	hub.close()
	for fds in lfds {
		for fd in fds {
			C.close(fd)
		}
	}
	if count.failed > 0 {
		return error('viltrum: ${count.failed} worker(s) failed to start epoll')
	}
}

// worker_count resolves Options.workers: an explicit count, else VILTRUM_WORKERS,
// else the CPUs in this process's affinity mask (taskset and cgroup cpusets count).
pub fn worker_count(requested int) int {
	if requested > 0 {
		return requested
	}
	if s := os.getenv_opt('VILTRUM_WORKERS') {
		n := s.int()
		if n > 0 {
			return n
		}
	}
	n := mask_cpus(affinity())
	if n > 0 {
		return n
	}
	return runtime.nr_cpus()
}

// affinity is the calling thread's affinity mask (1024 CPUs), empty when unreadable.
fn affinity() []u64 {
	mut mask := []u64{len: 16}
	if C.sched_getaffinity(0, u64(mask.len * 8), mask.data) != 0 {
		return []u64{}
	}
	return mask
}

// set_affinity moves the calling thread onto the CPUs of mask.
fn set_affinity(mask []u64) {
	if mask.len > 0 {
		C.sched_setaffinity(0, u64(mask.len * 8), mask.data)
	}
}

// pin_cpu puts the calling thread on one CPU; a refusal (seccomp) leaves it unpinned.
fn pin_cpu(cpu int) Pin {
	mut one := []u64{len: 16}
	one[cpu / 64] = u64(1) << (cpu % 64)
	all := affinity()
	set_affinity(one)
	return Pin{
		own: one
		all: all
		on:  true
	}
}

// follow puts the calling thread where p.on says. A thread whose mask is no longer the one
// p gave it was moved from outside (taskset -p): it stays there, and p lets go for good.
fn (mut p Pin) follow() {
	last := if p.on { p.all } else { p.own }
	if affinity() != last {
		p.own = []u64{} // cold: once in a worker's life
		return
	}
	set_affinity(if p.on { p.own } else { p.all })
}

// env_int reads a numeric VILTRUM_* knob, def when unset or not a number.
fn env_int(name string, def int) int {
	s := os.getenv_opt(name) or { return def }
	if s.len == 0 || !s.is_int() {
		return def
	}
	return s.int()
}

// open_listeners opens one SO_REUSEPORT socket per worker and listener: row w holds
// worker w's sockets, in the order of lns. An address with port 0 is rewritten in
// lns to the port the kernel picked for the first worker, so every worker joins
// that port. On error nothing is left open.
fn open_listeners(mut lns []Listener, n int) ![][]int {
	mut lfds := [][]int{}
	for w in 0 .. n {
		mut row := []int{}
		for i, ln in lns {
			fd := listen_reuseport(ln.addr) or {
				for fds in lfds {
					for x in fds {
						C.close(x)
					}
				}
				for x in row {
					C.close(x)
				}
				return err
			}
			row << fd
			if w == 0 {
				lns[i] = Listener{
					...ln
					addr: bound_addr(ln.addr, fd)
				}
			}
		}
		lfds << row
	}
	return lfds
}

// open_udp binds the UDP sockets of HTTP/3 listeners (those with TLS) for every
// worker here, in worker order, so worker w's socket is at index w of its port's
// SO_REUSEPORT group; then each port gets the program that steers datagrams by
// connection ID. Without it (n past 256 workers, or a kernel that refuses it) the
// kernel picks sockets by address hash as before. On error nothing is left open.
fn (mut count ConnCount) open_udp(lns []Listener, n int) ! {
	count.quic_load = []i64{len: n}
	mut any := false
	for ln in lns {
		if ln.http3 && ln.tls != none {
			any = true
		}
	}
	if !any {
		return
	}
	for _ in 0 .. n {
		mut row := []int{}
		for ln in lns {
			if !ln.http3 || ln.tls == none {
				continue
			}
			host, port := udp_host(ln.addr)
			fd := C.viltrum_udp_open(&char(host.str), port)
			if fd < 0 {
				for x in row {
					C.close(x)
				}
				count.close_udp()
				return error('viltrum: HTTP/3: cannot bind UDP ${ln.addr}')
			}
			row << fd
		}
		count.quic_fds << row
	}
	count.quic_steer = n <= 256
	for fd in count.quic_fds[0] {
		if count.quic_steer && C.viltrum_udp_steer(fd, u32(n)) != 0 {
			count.quic_steer = false
		}
	}
}

fn (mut count ConnCount) close_udp() {
	for row in count.quic_fds {
		for fd in row {
			C.close(fd)
		}
	}
	count.quic_fds.clear()
}

// udp_host splits a listener address into the host viltrum_udp_open takes (empty
// for any IPv4 address, brackets off an IPv6 one) and the port.
fn udp_host(addr string) (string, int) {
	colon := addr.last_index(':') or { return addr, 0 }
	mut host := addr[..colon]
	if host.starts_with('[') && host.ends_with(']') {
		host = host[1..host.len - 1]
	}
	if host == '0.0.0.0' {
		host = ''
	}
	return host, addr[colon + 1..].int()
}

// bound_addr is addr with the port the kernel picked for fd when addr asked for port 0.
fn bound_addr(addr string, fd int) string {
	if !addr.ends_with(':0') {
		return addr
	}
	port := sock_port(fd) or { return addr }
	return addr[..addr.len - 1] + port.str()
}

// sock_port is the port fd is bound to. Not net.addr_from_socket_handle: it returns an
// Addr on V 0.5.2 and a !Addr on V master, so no call compiles on both.
fn sock_port(fd int) !u16 {
	mut a := net.Addr{}
	mut n := u32(sizeof(net.Addr))
	if C.getsockname(i32(fd), voidptr(&a), &n) != 0 {
		return error('getsockname: ${os.get_error_msg(C.errno)}')
	}
	return a.port()
}

fn listen_reuseport(addr string) !int {
	mut s := net.new_tcp_socket(.ip)!
	fd := s.handle
	one := i32(1) // C's int: V's int is 64-bit on V master
	if C.setsockopt(fd, C.SOL_SOCKET, C.SO_REUSEPORT, &one, sizeof(i32)) != 0 {
		C.close(fd)
		return error('SO_REUSEPORT setsockopt failed')
	}
	s.bind(addr) or {
		C.close(fd)
		return err
	}
	if C.listen(fd, listen_backlog) != 0 {
		C.close(fd)
		return error('listen failed on ${addr}')
	}
	net.set_blocking(fd, false) or {
		C.close(fd)
		return err
	}
	return fd
}
