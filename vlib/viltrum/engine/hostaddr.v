module engine

import net
import sync
import time

// HostAddr is where a client's connections go (a database in viltrum.pg, an upstream
// here), shared by every worker. It starts at the address resolved at startup; a lost
// connection has the name resolved again, on a thread of its own (refresh), so a host
// that moves (a failover, a managed service's new address) is found by a later
// connection without the event loop waiting on DNS.
@[heap]
pub struct HostAddr {
mut:
	mu        sync.Mutex
	name      string // host:port, as the URL gave it
	addr      net.Addr
	resolving bool
	last      u64 // time.sys_mono_now() of the last resolve started
}

// new_host_addr is name (host:port), resolved at startup to addr.
pub fn new_host_addr(name string, addr net.Addr) &HostAddr {
	return &HostAddr{
		name: name
		addr: addr
	}
}

// get is the address a new connection dials.
pub fn (mut h HostAddr) get() net.Addr {
	h.mu.lock()
	a := h.addr
	h.mu.unlock()
	return a
}

// refresh resolves the name again on a new thread, unless one is at it or started less
// than a second ago: a host that is down fails every connection, and DNS should not
// hear about each one.
pub fn (mut h HostAddr) refresh() {
	if h.name == '' {
		return
	}
	now := time.sys_mono_now()
	h.mu.lock()
	start := !h.resolving && (h.last == 0 || now - h.last >= u64(time.second))
	if start {
		h.resolving = true
		h.last = now
	}
	h.mu.unlock()
	if start {
		spawn h.resolve() // cold: at most once a second
	}
}

fn (mut h HostAddr) resolve() {
	addrs := net.resolve_addrs(h.name, .unspec, .tcp) or { []net.Addr{} }
	h.mu.lock()
	if addrs.len > 0 {
		h.addr = addrs[0] // a name that does not resolve now keeps the address it had
	}
	h.resolving = false
	h.mu.unlock()
}
