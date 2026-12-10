// vtest vflags: -autofree -gc none -d track_heap -nocache
import net

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

fn resolve_numeric_addresses(address string, family net.AddrFamily) ! {
	mut addresses := net.resolve_ipaddrs(address, family, .tcp)!
	assert addresses.len > 0
	for candidate in addresses {
		assert candidate.family() == family
		assert candidate.port()! == 1234
	}
	unsafe { addresses.free() }
}

fn test_resolve_ipaddrs_releases_address_storage() ! {
	defer { C.rename_heap_watch(0) }
	// Check both the former per-result allocation and the returned array buffers.
	for size in [u64(sizeof(net.Addr)), u64(2 * sizeof(net.Addr)), u64(4 * sizeof(net.Addr))] {
		C.rename_heap_watch(size)
		for _ in 0 .. 32 {
			resolve_numeric_addresses('127.0.0.1:1234', .ip)!
			resolve_numeric_addresses('[::1]:1234', .ip6)!
			assert C.rename_heap_live_count() == 0
		}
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
	defer { C.rename_heap_watch(0) }
	for size in [u64(sizeof(net.Addr)), u64(2 * sizeof(net.Addr)), u64(4 * sizeof(net.Addr))] {
		C.rename_heap_watch(size)
		mut client := net.dial_tcp('127.0.0.1:${port}')!
		mut accepted := listener.accept()!
		client.close()!
		accepted.close()!
		unsafe {
			free(client)
			free(accepted)
		}
		assert C.rename_heap_live_count() == 0
	}
}
