import net.unix
import os

fn test_failed_stream_setup_closes_socket_descriptors() ! {
	os.chdir(os.vtmp_dir())!
	// A missing parent makes both connect and bind fail after socket creation.
	path := 'v_unix_missing_${os.getpid()}/stream.sock'
	assert !os.exists(os.dir(path))
	before := os.ls('/proc/self/fd')!.len
	for _ in 0 .. 5 {
		if mut conn := unix.connect_stream(path) {
			conn.close()!
			assert false, 'connect succeeded without a listener'
		}
	}
	assert os.ls('/proc/self/fd')!.len == before
	for _ in 0 .. 5 {
		if mut listener := unix.listen_stream(path) {
			listener.close()!
			assert false, 'bind succeeded without a parent directory'
		}
	}
	assert os.ls('/proc/self/fd')!.len == before
}
