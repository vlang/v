// vtest vflags: -autofree -gc none -d track_heap -nocache
import net

#include "@VEXEROOT/vlib/net/testdata/resolve_heap_tracking.h"

fn C.net_heap_start()
fn C.net_heap_stop()
fn C.net_heap_live_count() int
fn C.net_heap_live_bytes() u64

fn resolve_numeric_addresses(address string, family net.AddrFamily) !bool {
	mut addresses := net.resolve_ipaddrs(address, family, .tcp)!
	mut valid := addresses.len > 0
	for candidate in addresses {
		port := candidate.port()!
		valid = valid && candidate.family() == family && port == 1234
	}
	unsafe { addresses.free() }
	return valid
}

fn test_resolve_ipaddrs_releases_address_storage() ! {
	C.net_heap_start()
	defer { C.net_heap_stop() }
	ipv4_valid := resolve_numeric_addresses('127.0.0.1:1234', .ip)!
	ipv6_valid := resolve_numeric_addresses('[::1]:1234', .ip6)!
	remaining := C.net_heap_live_count()
	bytes := C.net_heap_live_bytes()
	C.net_heap_stop()
	assert ipv4_valid && ipv6_valid
	assert remaining == 0, 'resolution retained ${remaining} allocations (${bytes} bytes)'
}

fn dial_resolved_address(mut listener net.TcpListener, address string) ! {
	mut client := net.dial_tcp(address)!
	mut accepted := listener.accept()!
	client.close()!
	accepted.close()!
	unsafe {
		free(client)
		free(accepted)
	}
}

fn test_dial_tcp_releases_resolved_addresses() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
		unsafe { free(listener) }
	}
	address := listener.addr()!
	port := address.port()!
	endpoint := '127.0.0.1:${port}'
	C.net_heap_start()
	defer { C.net_heap_stop() }
	dial_resolved_address(mut listener, endpoint)!
	remaining := C.net_heap_live_count()
	bytes := C.net_heap_live_bytes()
	C.net_heap_stop()
	assert remaining == 0, 'dialing retained ${remaining} allocations (${bytes} bytes)'
}
