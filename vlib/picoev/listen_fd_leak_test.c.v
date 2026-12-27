// #37513: a new() that fails to bind or listen must close its socket instead
// of leaking it. On Windows sockets are process handles, so the leak shows up
// in the process handle count.
module picoev

import net

$if windows {
	#include <windows.h>
	fn C.GetProcessHandleCount(hProcess voidptr, count &u32) i32
}

fn test_failed_new_closes_its_socket() {
	$if windows {
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
		port := int((listener.addr() or { panic(err) }).port() or { panic(err) })
		h := C.GetCurrentProcess()
		mut before := u32(0)
		mut after := u32(0)
		C.GetProcessHandleCount(h, &before)
		for i := 0; i < 50; i++ {
			// the port is busy, so every new() fails at bind
			new(port: port) or {}
		}
		C.GetProcessHandleCount(h, &after)
		listener.close() or {}
		mut leaked := int(after) - int(before)
		if leaked < 0 {
			leaked = 0
		}
		assert leaked < 50, '50 failed news leaked ${leaked} sockets'
	}
}
