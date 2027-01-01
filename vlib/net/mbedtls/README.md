# net.mbedtls

With `validate: true` and an empty `verify`, SSL clients load trusted CA certificates from the
OS trust store: `SSL_CERT_FILE` when set, then `SSL_CERT_DIR` (a platform-separated list of
OpenSSL `c_rehash`-style directories), otherwise the native store -- the Windows ROOT store
through CryptoAPI on Windows, the Keychain anchor certificates through the Security framework
on macOS, and the first available common system CA bundle elsewhere.
An existing but empty or unreadable store is an error; it is never silently replaced with
public roots. A certificate of the default store that mbedTLS cannot parse is skipped, rather
than making the whole store unusable; a store with no usable certificate is an error.
Build with `-d trace_ssl` to see how many certificates were skipped.
`default_ca_store()` returns a `CaTrustStore` whose `description()` names the selected
source. Applications on systems without a trust store can opt in to the embedded Mozilla
snapshot by importing `net.mbedtls.fallback` and calling `fallback.install()`. Set `verify`
explicitly to select a CA file or in-memory CA certificates instead; an explicit bundle
always replaces the default store, and all of its certificates have to be valid.
Loading a CA bundle does not configure a client certificate. Servers that request optional
client authentication can accept clients without `cert` and `cert_key`.

`SSLConn.shutdown()` also releases contexts created by `new_ssl_conn` before a successful
connection, including their ALPN configuration. Calling it again after cleanup returns the
existing `connection was not open` error without releasing resources a second time.

On Linux, TLS sends suppress SIGPIPE for each socket operation. A peer that closes
the connection produces a connection-reset error without terminating the process
or changing its SIGPIPE handler. Nonblocking backpressure remains retryable.

## Coexistence with a system Mbed TLS

This module uses V's vendored Mbed TLS 3.6 for its own code, but it
does not export its headers to the rest of the program. C files you add yourself
(via `#flag file.c` or your own modules) resolve `#include <mbedtls/...>` only
against the search dirs of your program and the C compiler. With an installed
system Mbed TLS, they use its headers. Without one, they fail to compile, even
when the program imports this module.

To compile your own C against V's vendored headers instead (for example to wrap
the vendored library), add the dir explicitly, with a space after `-I`:

```v ignore
#flag -I @VEXEROOT/thirdparty/mbedtls/include
```

V's modules publish their own dirs in the joined form (`-I@VEXEROOT/...`), and
only that form is kept away from your C files.

The link still carries V's vendored copy (about 1,900 `mbedtls_` / `psa_`
symbols), so mixing it with a system Mbed TLS 4.x in one binary needs care at
link time.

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
