// vtest build: windows
module http

import net
import os
import time

// Child processes must not inherit the sockets that SChannel clients open: while a child that has
// a copy is running, the server never sees the end of a connection that the client closed.

// The header wraps the three calls that make a socket. It notes each socket, and counts those that
// a child process could inherit at the moment they are made. It comes before every other include,
// vschannel.c's among them.
#preinclude "@VEXEROOT/vlib/net/http/testdata/vschannel_socket_windows_hooks.h"

fn C.GetHandleInformation(hObject voidptr, lpdwFlags voidptr) bool
fn C.v_schannel_test_inheritable_socket_count() int
fn C.v_schannel_test_forget_sockets()
fn C.v_schannel_test_noted_socket(index i32) uint
fn C.WSASocketA(af i32, typ i32, protocol i32, lpProtocolInfo voidptr, g u32, dwFlags u32) uint

struct ClientSockets {
	sockets     int  // how many sockets made by this process have the client's local port
	inheritable bool // whether a child process inherits one of them
}

struct ClientSocketReport {
	ClientSockets
	child_alive bool // whether the child was still running when the server's wait was over
	ended       bool // whether the server saw the connection end
}

fn find_client_sockets(client_port u16, found chan ClientSockets) {
	mut sockets := 0
	mut inheritable := false
	for index := 0; true; index++ {
		handle := int(C.v_schannel_test_noted_socket(index))
		if handle == 0 {
			break
		}
		// A socket that is closed by now has no address.
		addr := net.addr_from_socket_handle(handle) or { continue }
		port := addr.port() or { continue }
		if port != client_port {
			continue
		}
		mut flags := u32(0)
		if C.GetHandleInformation(voidptr(uint(handle)), voidptr(&flags)) {
			sockets++
			inheritable = inheritable || flags & u32(C.HANDLE_FLAG_INHERIT) != 0
		}
	}
	found <- ClientSockets{
		sockets:     sockets
		inheritable: inheritable
	}
}

// watch_client_socket plays a server that answers the client with something that is not TLS, so
// that the client gives up, after starting a child process while the connection is open.
fn watch_client_socket(mut listener net.TcpListener) !ClientSocketReport {
	mut conn := listener.accept()!
	defer {
		conn.close() or {}
	}
	listener.close()!
	client_port := conn.peer_addr()!.port()!
	// The search runs in a thread of its own, so that the test fails when it does not come back.
	found := chan ClientSockets{cap: 1}
	spawn find_client_sockets(client_port, found)
	mut client_sockets := ClientSockets{}
	select {
		sockets := <-found {
			client_sockets = sockets
		}
		20 * time.second {
			return error('looking at the socket handles did not end: a socket call blocks on a handle that has a read pending in another thread, as on a client socket made without WSA_FLAG_OVERLAPPED')
		}
	}
	mut child := os.new_process(os.join_path(os.getenv('SystemRoot'), 'System32', 'ping.exe'))
	child.set_args(['-n', '60', '127.0.0.1'])
	child.create_no_window = true
	child.run()
	defer {
		child.signal_kill()
		child.wait()
		child.close()
	}
	conn.write_string('this is not a TLS record\r\n')!
	conn.set_read_timeout(5 * time.second)
	mut buf := []u8{len: 4096}
	mut ended := false
	for !ended {
		n := conn.read(mut buf) or {
			ended = err.code() != net.err_timed_out_code
			break
		}
		ended = n == 0
	}
	return ClientSocketReport{
		ClientSockets: client_sockets
		child_alive:   child.is_alive()
		ended:         ended
	}
}

fn check_client_socket(client fn (port int)) ! {
	C.v_schannel_test_forget_sockets()
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	// A client that never connects has to fail the test, not hang it.
	listener.set_accept_timeout(30 * time.second)
	port := int(listener.addr()!.port()!)
	server := spawn watch_client_socket(mut listener)
	client(port)
	report := server.wait()!
	assert report.sockets == 1
	assert report.child_alive, 'the child ended too early for this test to show anything'
	assert !report.inheritable && report.ended, 'inheritable client socket: ${report.inheritable}, the server saw the connection end: ${report.ended}'
	assert C.v_schannel_test_inheritable_socket_count() == 0, 'a socket of this process was made inheritable, whatever its flag says now'
}

fn fetch_and_fail(port int, enable_http2 bool) {
	fetch(
		url:          'https://127.0.0.1:${port}/'
		validate:     false
		enable_http2: enable_http2
		max_retries:  0
	) or { return }
	assert false, 'the server does not speak TLS, so the request should have failed'
}

fn test_schannel_http1_socket_is_not_inheritable() ! {
	$if no_vschannel ? {
		return
	}
	check_client_socket(fn (port int) {
		fetch_and_fail(port, false)
	})!
}

fn test_schannel_http2_socket_is_not_inheritable() ! {
	$if no_vschannel ? {
		return
	}
	check_client_socket(fn (port int) {
		fetch_and_fail(port, true)
	})!
}

fn test_schannel_alpn_probe_socket_is_not_inheritable() ! {
	$if no_vschannel ? {
		return
	} $else {
		check_client_socket(fn (port int) {
			assert schannel_alpn_probe('127.0.0.1', port, ['h2'], false) == ''
		})!
	}
}

// The counter that the tests above expect to stand still has to count. This test comes last,
// because it leaves the counter above zero.
fn test_the_hook_counts_a_socket_that_is_made_inheritable() ! {
	inheritable := C.v_schannel_test_inheritable_socket_count()
	handle := int(C.socket(i32(net.AddrFamily.ip), i32(net.SocketType.tcp), 0))
	assert handle > 0
	net.close(handle)!
	assert C.v_schannel_test_inheritable_socket_count() == inheritable + 1
	without_the_flag := int(C.WSASocketW(i32(net.AddrFamily.ip), i32(net.SocketType.tcp),
		0, 0, 0, u32(C.WSA_FLAG_OVERLAPPED)))
	assert without_the_flag > 0
	net.close(without_the_flag)!
	assert C.v_schannel_test_inheritable_socket_count() == inheritable + 2
	ansi_without_the_flag := int(C.WSASocketA(i32(net.AddrFamily.ip), i32(net.SocketType.tcp),
		0, 0, 0, u32(C.WSA_FLAG_OVERLAPPED)))
	assert ansi_without_the_flag > 0
	net.close(ansi_without_the_flag)!
	assert C.v_schannel_test_inheritable_socket_count() == inheritable + 3
}
