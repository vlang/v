# net.ssl

`net.ssl` selects the default Mbed TLS backend, or OpenSSL when built with `-d use_openssl`.

## Timeouts

Read and write timeouts are independent. `set_read_timeout()` controls subsequent reads;
`set_write_timeout()` controls each subsequent `write()`, `write_string()`, or `write_ptr()`
call, including any TLS retries needed to send the buffer. `write_timeout()` returns the
current write timeout. Both backends accept `write_timeout` in `SSLConnectConfig`, with a
default of 30 seconds. A write timeout of `0` or `net.infinite_timeout` waits indefinitely.
Client `connect()` inherits both timeouts from the supplied `net.TcpConn`; `dial()` keeps
the configured write timeout. Listener connections use the listener's write timeout.

```v
import net.ssl
import time

mut conn := ssl.new_ssl_conn(write_timeout: 2 * time.second)!
defer {
	conn.shutdown() or {}
}
conn.set_read_timeout(10 * time.second)
assert conn.write_timeout() == 2 * time.second
conn.set_write_timeout(500 * time.millisecond)
assert conn.read_timeout() == 10 * time.second
```

The write timeout covers transport writes after the TLS handshake, not connection setup
or an entire HTTP upload. `net.http` applies each request's `write_timeout` to HTTPS,
including reused connections and proxy tunnels. HTTP/2 applies it to request frame writes;
waiting for flow-control credit still uses the HTTP/2 driver's existing watchdog.
After a failed write, close the connection: the TLS engine may have a partially sent record.

## Thread safety

`SSLConn` does not synchronize access to its TLS context. Serialize all calls on the same
connection, including `read`, `write`, timeout changes, and `close`/`shutdown`. This applies
with both the default Mbed TLS backend and OpenSSL (`-d use_openssl`): one thread reading
while another writes to the same connection is unsupported.

A mutex around individual calls prevents overlapping TLS operations, but a blocking read
can then prevent a writer from making progress. It does not by itself provide independent
reader and writer threads. TLS reads can need to write, writes can need to read, and the
TLS engine may already have buffered data that socket readiness checks cannot see.
A full duplex adapter must also preserve backend retry rules, enforce deadlines, handle
fatal errors, and coordinate shutdown before releasing the connection. `net.ssl` currently
does not provide such a public adapter.

Keep a connected `SSLConn` at a stable address: do not copy it after a handshake, because
backend callbacks can retain pointers into the connection. Stop all users of a connection
before closing it or releasing its storage. After a failed write, bytes may already have
reached the peer; blindly replaying the buffer can duplicate application data.

See the backend documentation on [Mbed TLS thread safety][mbedtls-threads] and
[OpenSSL thread safety][openssl-threads].

[mbedtls-threads]:
  https://mbed-tls.readthedocs.io/en/latest/kb/development/thread-safety-and-multi-threading/
[openssl-threads]: https://docs.openssl.org/3.5/man7/openssl-threads/
