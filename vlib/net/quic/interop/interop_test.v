module interop

// The local half of the interop harness: net.quic's client over a real
// loopback UDP socket. Always runnable, no peer or network required.
fn test_local_loopback_client_smoke() ! {
	summary := run_loopback_smoke()!
	assert summary.contains('PTO retransmitted')
}
