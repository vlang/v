# net.ssl

`net.ssl` selects the default Mbed TLS backend, or OpenSSL when built with `-d use_openssl`.

## Timeouts

`SSLConnectConfig.write_timeout` sets the write budget for new and dialed TLS connections
with either backend; its default is 30 seconds. Accepted connections use the listener's
configured write timeout. `SSLConn.connect` and OpenSSL's `new_ssl_server_conn` inherit
the existing TCP connection's timeouts.
Use `conn.set_write_timeout(timeout)` to change subsequent writes and `conn.write_timeout()`
to inspect the setting. A value of `0` or `net.infinite_timeout` disables the write deadline.

Read and write timeouts are independent. Changing `set_read_timeout` does not change the
write budget. A write deadline covers retries in either direction, including TLS writes
that need incoming protocol data. Established TLS sockets remain nonblocking so a peer
that stops reading cannot trap the write inside a blocking socket send.
Closing a connection after a failed write does not start another wait for graceful TLS shutdown.

HTTP's Mbed TLS and OpenSSL paths forward write timeouts, including pooled connections and
proxy requests. Multiplexed HTTP/2 connections with different write timeouts use separate pool
entries, so concurrent requests do not change each other's connection-wide write budget.

## Thread safety

`SSLConn` does not synchronize access to its TLS context. Serialize all calls on the same
connection, including `read`, `write`, timeout changes, and `close`/`shutdown`. This applies
with both the default Mbed TLS backend and OpenSSL (`-d use_openssl`): one thread reading
while another writes to the same connection is unsupported.

For independent reader and writer threads, call `d := ssl.new_duplex_conn(mut conn)!`
after a successful handshake and only if all prior writes completed successfully.
If a raw write fails or times out, close the connection. The adapter rejects connections with
uncertain write delivery. A timeout between records can look like a successful shorter write.

Set timeouts and read deadlines first. The adapter takes
exclusive access to the original connection by reference. Keep it at a stable address
and use only the returned pointer for I/O and cleanup. Keep the accepting listener and
any borrowed TCP connection alive until the adapter has closed. The TCP owner still
closes a borrowed socket. If construction fails, the caller retains the connection.

One thread can call `d.read(mut buf)!` while another calls `d.write(data)!`. Keep each
buffer valid and exclusive until its call returns. The adapter serializes TLS operations,
checks for buffered data before waiting, and releases its mutex during socket waits.
An idle read allows writes to proceed, and a write that waits for a slow peer allows reads
to proceed. A peer can stop reading for any length of time: only the write timeout ends the
write. Two peers that both have full send buffers make progress as soon as either one reads.

Sometimes a read must send protocol data itself, for example an alert. If the socket is full
at that point, a new write waits until the read has sent it. Only the timeouts limit
that wait.

With OpenSSL, the connection fails with an error if the peer requests a TLS 1.3 key update
and then sends another handshake message while the same record of a write is still stalled.

- A peer's `close_notify` produces `io.Eof`. Transport EOF without the alert produces
  a truncation error. Fatal errors stop further I/O in both directions.
- After the peer's `close_notify`, writes fail too, including a write in progress. TLS 1.3
  half-closed connections are not supported.
- An idle read timeout allows a later read, also while a write is stalled. A timeout while
  a read flushes protocol data, or while writing, is terminal. Timeout errors
  carry `net.err_timed_out_code`.
- A successful write returns the full length. Failed writes report uncertain delivery.
  Replaying the buffer can duplicate data at the peer.
- Call `d.close()!` even after errors. It can cancel outstanding operations and is
  idempotent. It attempts a nonblocking shutdown alert when safe and releases owned
  resources without waiting for a reply. Join both threads before releasing their storage.

See the backend documentation on [Mbed TLS thread safety][mbedtls-threads] and
[OpenSSL thread safety][openssl-threads].

[mbedtls-threads]:
  https://mbed-tls.readthedocs.io/en/latest/kb/development/thread-safety-and-multi-threading/
[openssl-threads]: https://docs.openssl.org/3.5/man7/openssl-threads/
