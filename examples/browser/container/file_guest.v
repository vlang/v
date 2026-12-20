// Reads /data.txt through WASI and prints it. The container worker supplies the
// file from its in-memory filesystem, so this exercises the same path as an
// extracted OCI rootfs.

@[wasm_import_namespace: 'wasi_snapshot_preview1']
fn WASI.path_open(dirfd int, dirflags int, path &u8, path_len int, oflags int, rights_base u64, rights_inheriting u64, fdflags int, opened_fd &int) int

// Iovec matches the WASI iovec layout on wasm32: a pointer and a length.
struct Iovec {
	buf &u8
	len int
}

@[wasm_import_namespace: 'wasi_snapshot_preview1']
fn WASI.fd_read(fd int, iovs &Iovec, iovs_len int, nread &int) int

fn main() {
	path := '/data.txt'
	mut fd := 0
	rc := WASI.path_open(3, 0, path.str, path.len, 0, 0xffffffffffffffff, 0xffffffffffffffff, 0,
		&fd)
	if rc != 0 {
		println('open failed ${rc}')
		return
	}
	mut buf := []u8{len: 128}
	mut iov := Iovec{
		buf: buf.data
		len: 128
	}
	mut nread := 0
	rc2 := WASI.fd_read(fd, &iov, 1, &nread)
	if rc2 != 0 {
		println('read failed ${rc2}')
		return
	}
	println(buf[..nread].bytestr())
}
