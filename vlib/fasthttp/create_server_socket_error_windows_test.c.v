// vtest build: windows
module fasthttp

import net

fn C.WSACleanup() i32

// This shuts Winsock down for the whole process, so the test is alone in its file.
fn test_a_socket_that_cannot_be_opened_reports_the_wsa_error() {
	mut started := 0
	for C.WSACleanup() == 0 {
		started++
	}
	// An empty host needs no name lookup.
	server := &Server{
		host:   ''
		port:   0
		family: .ip
	}
	mut message := 'a socket was opened without Winsock'
	if fd := create_server_socket(server) {
		close_socket(fd)
	} else {
		message = err.msg()
	}
	mut wsadata := C.WSADATA{
		lpVendorInfo: 0
	}
	for _ in 0 .. started {
		assert C.WSAStartup(0x202, &wsadata) == 0
	}
	assert started > 0
	assert message == 'WSASocketW failed with WSA error ${int(net.WsaError.wsanotinitialised)}'
}
