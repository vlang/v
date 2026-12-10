// vtest vflags: -autofree -gc none -d track_heap -nocache
import net

#include "@VEXEROOT/vlib/net/testdata/resolve_heap_tracking.h"

fn C.net_heap_start()
fn C.net_heap_stop()
fn C.net_heap_live_count() int
fn C.net_heap_live_bytes() u64

fn resolve_numeric_addresses(address string, family net.AddrFamily, expected_port u16) !bool {
	mut addresses := net.resolve_ipaddrs(address, family, .tcp)!
	mut valid := addresses.len > 0
	for candidate in addresses {
		port := candidate.port()!
		valid = valid && candidate.family() == family && port == expected_port
	}
	unsafe { addresses.free() }
	return valid
}

fn test_resolve_ipaddrs_releases_address_storage() ! {
	C.net_heap_start()
	defer { C.net_heap_stop() }
	ipv4_valid := resolve_numeric_addresses('127.0.0.1:1234', .ip, 1234)!
	ipv6_valid := resolve_numeric_addresses('[::1]:1234', .ip6, 1234)!
	remaining := C.net_heap_live_count()
	bytes := C.net_heap_live_bytes()
	C.net_heap_stop()
	assert ipv4_valid && ipv6_valid
	assert remaining == 0, 'resolution retained ${remaining} allocations (${bytes} bytes)'
}

fn test_resolve_ipaddrs_preserves_host_only_inputs() ! {
	ipv4 := '127.0.0.1'.clone()
	ipv6 := '::1'.clone()
	bracketed := '[::1]'.clone()
	C.net_heap_start()
	defer { C.net_heap_stop() }
	ipv4_valid := resolve_numeric_addresses(ipv4, .ip, 0)!
	ipv6_valid := resolve_numeric_addresses(ipv6, .ip6, 0)!
	bracketed_valid := resolve_numeric_addresses(bracketed, .ip6, 0)!
	remaining := C.net_heap_live_count()
	bytes := C.net_heap_live_bytes()
	C.net_heap_stop()
	assert ipv4_valid && ipv6_valid && bracketed_valid
	assert ipv4 == '127.0.0.1'
	assert ipv6 == '::1'
	assert bracketed == '[::1]'
	assert remaining == 0, 'host-only resolution retained ${remaining} allocations (${bytes} bytes)'
}

fn dial_resolved_address(address string) ! {
	mut client := net.dial_tcp(address)!
	client.close()!
	unsafe {
		free(client)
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
	dial_resolved_address(endpoint)!
	remaining := C.net_heap_live_count()
	bytes := C.net_heap_live_bytes()
	C.net_heap_stop()
	// Accepting is server-side setup, outside the dial_tcp ownership measurement.
	mut accepted := listener.accept()!
	accepted.close()!
	unsafe { free(accepted) }
	assert remaining == 0, 'dialing retained ${remaining} allocations (${bytes} bytes)'
}
