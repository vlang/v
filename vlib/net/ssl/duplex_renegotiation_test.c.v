module ssl

import net
import time

// Mbed TLS refuses a TLS 1.2 HelloRequest from inside mbedtls_ssl_read, by sending an
// alert through the output buffer that an unfinished write also uses.
$if !use_openssl ? {
	fn C.mbedtls_ssl_conf_max_version(conf &C.mbedtls_ssl_config, major int, minor int)
	fn C.mbedtls_ssl_conf_renegotiation(conf &C.mbedtls_ssl_config, renegotiation int)
	fn C.mbedtls_ssl_conf_renegotiation_enforced(conf &C.mbedtls_ssl_config, max_records int)
	fn C.mbedtls_ssl_renegotiate(ssl &C.mbedtls_ssl_context) int

	fn renegotiation_client(port int) !&SSLConn {
		mut c := new_ssl_conn()!
		// TLS 1.3 has no renegotiation. The context reads the version limit on reset.
		C.mbedtls_ssl_conf_max_version(&c.conf, 3, 3)
		C.mbedtls_ssl_session_reset(&c.ssl)
		c.dial('127.0.0.1', port)!
		return c
	}

	// write_until_stalled fills the socket, and returns the number of records sent.
	// The next one is then partly sent.
	fn write_until_stalled(mut d DuplexConn, records [][]u8, first int) !int {
		mut next := first
		mut stalls := 0
		for next < records.len {
			step, _ := d.step(records[next].data, records[next].len, true)!
			if step == .write {
				stalls++
				if stalls == 4 {
					return next
				}
				// The system can still grow the socket buffers, and then there is room again.
				time.sleep(50 * time.millisecond)
				continue
			}
			assert step == .done
			stalls = 0
			next++
		}
		return error('the write did not stall')
	}

	// drain reads until nothing arrives for a while.
	fn drain(mut server SSLConn, mut received []u8) ! {
		mut buf := []u8{len: 16384}
		for {
			n := server.read(mut buf) or {
				if err.code() == net.err_timed_out_code {
					return
				}
				return err
			}
			received << buf[..n]
		}
	}
}

fn test_duplex_write_retry_survives_a_read_that_refuses_renegotiation() ! {
	$if !use_openssl ? {
		mut probe := net.listen_tcp(.ip, '127.0.0.1:0')!
		port := probe.addr()!.port()!
		probe.close()!
		mut listener := new_ssl_listener('127.0.0.1:${port}', SSLConnectConfig{
			cert:                   $embed_file('../testdata/localhost_test_cert.pem').to_string()
			cert_key:               $embed_file('../testdata/localhost_test_key.pem').to_string()
			in_memory_verification: true
		})!
		defer { listener.shutdown() or {} }
		dial := spawn renegotiation_client(port)
		mut server := listener.accept()!
		defer { server.close() or {} }
		mut client := dial.wait()!
		server.set_read_timeout(300 * time.millisecond)
		C.mbedtls_ssl_conf_renegotiation(&server.conf, 1)
		// Accept any number of records after a request that the client does not honor.
		C.mbedtls_ssl_conf_renegotiation_enforced(&server.conf, -1)
		mut d := new_duplex_conn(mut client)!
		defer { d.close() or {} }

		mut records := [][]u8{}
		for i in 0 .. 2048 {
			records << []u8{len: 16384, init: u8(i ^ (i >> 8) ^ index)}
		}
		mut received := []u8{}
		mut next := 0
		mut dummy := []u8{len: 1}
		for drain_first in [true, false] {
			next = write_until_stalled(mut d, records, next)!
			if drain_first {
				// The refusal finds room, and flushes the unfinished record.
				drain(mut server, mut received)!
			}
			ret := C.mbedtls_ssl_renegotiate(&server.ssl)
			assert ret == 0
			time.sleep(100 * time.millisecond)
			if !drain_first {
				// The segment with the request can make the system send more of what waits.
				next = write_until_stalled(mut d, records, next)!
			}
			step, _ := d.step(dummy.data, 1, false)!
			if drain_first {
				assert step == .read
				assert C.v_mbedtls_ssl_out_left(&d.conn.ssl) == 0, 'the read did not flush'
			} else {
				assert step == .write
				drain(mut server, mut received)!
			}
			retried, n := d.step(records[next].data, records[next].len, true)!
			assert retried == .done
			assert n == records[next].len
			next++
			drain(mut server, mut received)!
			assert received.len == next * 16384
		}
		for i in 0 .. next {
			assert received[i * 16384..(i + 1) * 16384] == records[i], 'record ${i} is wrong'
		}
	}
}
