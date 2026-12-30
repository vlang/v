// vtest build: linux
module picoev

import net
import os

fn test_failed_bind_releases_socket() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	config := Config{
		host:   '127.0.0.1'
		family: .ip
		port:   int(listener.addr()!.port()!)
	}
	before := os.ls('/proc/self/fd')!.len
	for _ in 0 .. 4 {
		if fd := listen(config) {
			close_socket(fd)
			assert false, 'expected bind to fail on the occupied port'
		} else {
			assert err.msg().contains('binding to')
		}
	}
	assert os.ls('/proc/self/fd')!.len == before
}
