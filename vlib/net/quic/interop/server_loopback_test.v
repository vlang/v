// vtest build: present_openssl?
// vtest vflags: -d use_openssl
module interop

// The server half of the interop harness: a QuicListener + accept() over a
// real loopback UDP socket, driven by this codebase's own dial()ed client,
// including a bidirectional stream exchange. Needs OpenSSL like the parent
// module's server-side tests (see net/quic/README.md).
fn test_local_loopback_server_smoke() ! {
	summary := run_server_loopback_smoke()!
	assert summary.contains('handshake')
	assert summary.contains('reply')
}
