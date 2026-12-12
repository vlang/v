// loopback handshake + echo tests (UDP, with and without loss).
module dtls

import time

// dtls_psk_fixture is the fixed handshake PSK shared by these loopback tests.
// psk_test.v and retransmit_test.v define an identical helper for their own
// compilation units; V compiles each _test.v file separately, so the value
// is duplicated rather than shared. Keep the literals in sync.
fn dtls_psk_fixture() []u8 {
	return 'dtls-test-psk-0123456789abcdef'.bytes()
}

fn dtls_run_echo_server(cfg Config, addr_ch chan string, done chan bool) {
	mut srv := bind('127.0.0.1:0', cfg) or {
		eprintln('server bind err: ${err}')
		addr_ch <- ''
		done <- false
		return
	}
	addr := srv.local_addr() or {
		eprintln('server addr err: ${err}')
		addr_ch <- ''
		done <- false
		return
	}
	addr_ch <- addr.str()
	srv.handshake() or {
		eprintln('server hs err: ${err}')
		done <- false
		return
	}
	mut buf := []u8{len: 256}
	n := srv.read(mut buf) or {
		eprintln('server read err: ${err}')
		done <- false
		return
	}
	srv.write(buf[..n]) or {
		eprintln('server write err: ${err}')
		done <- false
		return
	}
	srv.close() or {}
	done <- true
}

fn test_dtls_loopback_no_loss() {
	mut cfg := default_config()
	cfg.psk = dtls_psk_fixture()
	mut ccfg := default_config()
	ccfg.psk = dtls_psk_fixture()
	addr_ch := chan string{cap: 1}
	done := chan bool{cap: 1}
	spawn dtls_run_echo_server(cfg, addr_ch, done)
	srv_addr := <-addr_ch
	assert srv_addr != ''
	mut cli := dial(srv_addr, ccfg) or { panic('dial: ${err}') }
	cli.handshake() or { panic('client hs: ${err}') }
	assert cli.is_handshake_done()
	msg := 'hello dtls'.bytes()
	cli.write(msg) or { panic('client write: ${err}') }
	mut buf := []u8{len: 256}
	n := cli.read(mut buf) or { panic('client read: ${err}') }
	assert buf[..n] == msg
	cli.close() or {}
	assert <-done == true
	// small pause to let the OS release the ephemeral port
	time.sleep(50 * time.millisecond)
}

fn test_dtls_loopback_with_loss() {
	mut scfg := default_config()
	scfg.psk = dtls_psk_fixture()
	scfg.drop_tx_first_n = 1
	scfg.drop_rx_first_n = 1
	mut ccfg := default_config()
	ccfg.psk = dtls_psk_fixture()
	ccfg.drop_tx_first_n = 2
	addr_ch := chan string{cap: 1}
	done := chan bool{cap: 1}
	spawn dtls_run_echo_server(scfg, addr_ch, done)
	srv_addr := <-addr_ch
	assert srv_addr != ''
	mut cli := dial(srv_addr, ccfg) or { panic('dial: ${err}') }
	cli.handshake() or { panic('client hs with loss: ${err}') }
	assert cli.is_handshake_done()
	msg := 'hello lossy dtls'.bytes()
	cli.write(msg) or { panic('client write: ${err}') }
	mut buf := []u8{len: 256}
	n := cli.read(mut buf) or { panic('client read: ${err}') }
	assert buf[..n] == msg
	cli.close() or {}
	assert <-done == true
	time.sleep(50 * time.millisecond)
}
