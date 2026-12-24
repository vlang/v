// setup_sock sets SO_NOSIGPIPE on FreeBSD, NetBSD and DragonFly as on macOS, where
// socket_util_test.c.v checks it at run time. These tests check it, and that FreeBSD
// sets O_NONBLOCK, in the C that V generates for each system, so they run on any host.
// termux_listen_options_test.v does the same for listen on Termux.
import os

const vexe = @VEXE
const source = os.join_path(os.dir(@FILE), 'socket_setup_test.c.v')
const out_dir = os.join_path(os.vtmp_dir(), 'picoev_other_os_${os.getpid()}')

fn testsuite_begin() {
	// The generated C must not depend on the flags of the process that runs this test.
	os.unsetenv('VFLAGS')
	os.mkdir_all(out_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(out_dir) or {}
}

fn generated_c(target_os string) string {
	out := os.join_path(out_dir, '${target_os}.c')
	// A fixed 64-bit target keeps `int fd` as `i64 fd` on a 32-bit host too.
	res := os.exec([vexe, '-os', target_os, '-arch', 'amd64', '-o', out, source])
	assert res.exit_code == 0, res.output
	return os.read_file(out) or { panic(err) }
}

// c_body returns the generated body of the function whose definition starts with `head`.
fn c_body(c string, head string) string {
	start := c.index(head) or {
		assert false, 'no `${head}` in the generated C'
		return ''
	}
	end := c.index_after('\n}', start) or { c.len }
	return c[start..end]
}

const nosigpipe = 'if (setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &flag, sizeof(i32)) < 0) {'

fn setup_sock_of(target_os string) string {
	return c_body(generated_c(target_os), 'picoev__setup_sock(i64 fd) {')
}

// SOCK_NONBLOCK is a flag for socket(); F_SETFL ignores it and clears O_NONBLOCK.
fn test_setup_sock_sets_so_nosigpipe_and_o_nonblock_on_freebsd() {
	body := setup_sock_of('freebsd')
	assert body.contains(nosigpipe), body
	assert body.contains('if (fcntl(fd, F_SETFL, O_NONBLOCK) != 0) {'), body
	assert !body.contains('SOCK_NONBLOCK'), body
}

fn test_setup_sock_sets_so_nosigpipe_on_netbsd() {
	body := setup_sock_of('netbsd')
	assert body.contains(nosigpipe), body
}

fn test_setup_sock_sets_so_nosigpipe_on_dragonfly() {
	body := setup_sock_of('dragonfly')
	assert body.contains(nosigpipe), body
}
