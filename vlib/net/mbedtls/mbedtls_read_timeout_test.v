// vtest build: !(windows && tinyc) // TODO: fix these by adding declarations for the missing functions in the prebuilt tcc
module mbedtls

import net
import time

fn test_ssl_conn_read_timeout_can_be_configured_at_runtime() ! {
	config := SSLConnectConfig{}
	assert config.read_timeout == default_mbedtls_client_read_timeout

	mut conn := new_ssl_conn(config)!
	assert conn.read_timeout() == default_mbedtls_client_read_timeout

	timeout := 5 * time.minute
	conn.set_read_timeout(timeout)
	assert conn.read_timeout() == timeout

	conn.set_read_timeout(net.infinite_timeout)
	assert conn.read_timeout() == net.infinite_timeout
}

fn test_ssl_remaining_timeout_clamps_expired_deadlines() {
	assert ssl_remaining_timeout(time.unix(0)) == net.infinite_timeout
	assert ssl_remaining_timeout(time.now().add(-time.second)) == time.nanosecond
}

fn test_ssl_expired_read_deadline_uses_net_timeout_code() ! {
	mut conn := new_ssl_conn(SSLConnectConfig{})!
	defer { conn.shutdown() or {} }
	conn.set_read_deadline(time.now().add(-time.second))
	mut data := []u8{len: 1}
	conn.read(mut data) or {
		assert err.code() == net.err_timed_out_code
		assert err.msg().contains('read deadline exceeded')
		// net.http's H2 pooled reader treats such errors as benign poll wake-ups.
		assert err.msg().contains('timed out')
		return
	}
	assert false, 'an expired deadline must fail before reading'
}
