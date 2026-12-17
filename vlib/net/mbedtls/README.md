# net.mbedtls

With `validate: true` and an empty `verify`, SSL clients load trusted CA certificates from the
OS trust store: `SSL_CERT_FILE` when set (authoritatively), otherwise the first available common
system CA bundle. An existing but empty or unreadable store is an error; it is never silently
replaced with public roots. Applications on systems without a trust store can opt in to the
embedded Mozilla snapshot by importing `net.mbedtls.fallback` and calling
`fallback.install()`. Set `verify` explicitly to select a CA file or in-memory CA certificates
instead; an explicit bundle always replaces the default store.
Loading a CA bundle does not configure a client certificate. Servers that request optional
client authentication can accept clients without `cert` and `cert_key`.

`SSLConn.shutdown()` also releases contexts created by `new_ssl_conn` before a successful
connection, including their ALPN configuration. Calling it again after cleanup returns the
existing `connection was not open` error without releasing resources a second time.

On Linux, TLS sends suppress SIGPIPE for each socket operation. A peer that closes
the connection produces a connection-reset error without terminating the process
or changing its SIGPIPE handler. Nonblocking backpressure remains retryable.

## Thread safety

`SSLConn` does not synchronize access to its TLS context. Serialize calls on the same
connection, including reads, writes, timeout changes, and shutdown. Concurrent calls from
one reader thread and one writer thread are unsupported. A blocking read held under a
mutex can prevent the writer from progressing; the mutex alone is not a duplex adapter.

Keep a connected `SSLConn` at a stable address and stop all users before shutdown.
Accepted connections keep independent read timeouts: `set_read_timeout()` changes only that
connection. They borrow the listener's TLS credentials and other configuration allocations,
so shut down all accepted connections before shutting down their listener.
See [`net.ssl` thread safety](../ssl/README.md#thread-safety) for retry and lifetime guidance.
