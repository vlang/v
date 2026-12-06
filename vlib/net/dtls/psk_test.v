// PSK-only handshake security tests: the key schedule must be bound to the
// provisioned PSK, never to the public flight data alone.
module dtls

import net.tls
import time

// dtls_psk_fixture returns the fixed handshake PSK used by these tests.
// loopback_test.v and retransmit_test.v define an identical helper for their
// own compilation units (V compiles each _test.v file separately).
fn dtls_psk_fixture() []u8 {
	return 'dtls-test-psk-0123456789abcdef'.bytes()
}

fn test_dtls_psk_required() {
	suite := tls.CipherSuite.tls_aes_128_gcm_sha256
	trans := []u8{len: 64, init: 3}
	// No public-input-only derivation path may exist: without a PSK the
	// derivation fails closed, so a passive observer holding CH/SH/Finished
	// and sealed application records cannot recover any traffic key.
	derive_handshake_secrets(suite, trans, []u8{}) or {
		assert err.msg().contains('pre-shared key')
		return
	}
	assert false, 'expected pre-shared key error for empty PSK'
	derive_handshake_secrets(suite, trans, []u8{len: min_psk_len - 1}) or {
		assert err.msg().contains('pre-shared key')
		return
	}
	assert false, 'expected pre-shared key error for short PSK'
}

fn test_dtls_psk_binds_secrets() {
	suite := tls.CipherSuite.tls_aes_128_gcm_sha256
	cr := []u8{len: 32, init: 1}
	sr := []u8{len: 32, init: 2}
	ch := build_client_hello_msg(cr, [suite])!
	sh := build_server_hello_msg(sr, suite)!
	mut trans := ch.clone()
	trans << sh
	psk_a := dtls_psk_fixture()
	mut psk_b := dtls_psk_fixture()
	psk_b[0] ^= 0x01
	hs_a := derive_handshake_secrets(suite, trans, psk_a)!
	hs_a2 := derive_handshake_secrets(suite, trans, psk_a)!
	assert hs_a.handshake_secret == hs_a2.handshake_secret
	hs_b := derive_handshake_secrets(suite, trans, psk_b)!
	assert hs_a.handshake_secret != hs_b.handshake_secret
	assert hs_a.client_secret != hs_b.client_secret
	assert hs_a.server_secret != hs_b.server_secret
}

fn test_dtls_psk_mismatch_fails() {
	// Server flight sealed under psk_a must not verify under psk_b.
	suite := tls.CipherSuite.tls_aes_128_gcm_sha256
	cr := []u8{len: 32, init: 1}
	sr := []u8{len: 32, init: 2}
	ch := build_client_hello_msg(cr, [suite])!
	sh := build_server_hello_msg(sr, suite)!
	mut trans := ch.clone()
	trans << sh
	mut psk_b := dtls_psk_fixture()
	psk_b[1] ^= 0x02
	hs_a := derive_handshake_secrets(suite, trans, dtls_psk_fixture())!
	sfin := build_finished_msg(hs_a.server_secret, trans, suite)!
	hs_b := derive_handshake_secrets(suite, trans, psk_b)!
	verify_finished_msg(sfin, hs_b.server_secret, trans, suite) or {
		assert err.msg().contains('mismatch')
		return
	}
	assert false, 'expected Finished mismatch for wrong PSK'
}

fn test_dtls_loopback_psk_mismatch() {
	// End to end: client and server provisioned with different PSKs must
	// not complete the handshake. This guards the cfg.psk plumbing itself:
	// message-level tests alone would pass even if both sides ignored the
	// configured key.
	mut scfg := default_config()
	scfg.psk = dtls_psk_fixture()
	scfg.handshake_timeout = 2 * time.second
	scfg.initial_rto_ms = 50
	scfg.max_retries = 2
	mut ccfg := default_config()
	ccfg.psk = dtls_psk_fixture()
	ccfg.handshake_timeout = 2 * time.second
	ccfg.initial_rto_ms = 50
	ccfg.max_retries = 2
	ccfg.psk[0] ^= 0x04
	addr_ch := chan string{cap: 1}
	done := chan bool{cap: 1}
	spawn dtls_run_echo_server(scfg, addr_ch, done)
	srv_addr := <-addr_ch
	assert srv_addr != ''
	mut cli := dial(srv_addr, ccfg) or { panic('dial: ${err}') }
	cli.handshake() or {
		assert err.msg().contains('mismatch') || err.msg().contains('timeout')
		cli.close() or {}
		_ := <-done
		return
	}
	assert false, 'handshake with mismatched PSK must fail'
}
