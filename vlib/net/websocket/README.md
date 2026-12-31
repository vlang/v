# Websocket callbacks

Websocket event callbacks have result signatures, such as
`fn (mut client websocket.Client, message &websocket.Message) !`.
Callbacks that return `void` can also be registered: returning normally is treated as success.
The C backend adapts their return value so the listener receives a valid successful result.

For callbacks registered with `on_message_ref`, the last `voidptr` argument is the original
reference passed at registration. Cast it back to its concrete reference type in an `unsafe`
block, and keep the referenced object alive while the callback can run. Such a reference can
be forwarded as `mut unsafe { &Context(ctx) }` to a function taking `mut context &Context`.

A server's `on_connect` callback runs before its handshake response is written. Use
`on_attached` or `on_attached_ref` to push frames after the handshake response has been written
and the client's callbacks have been registered.
The server closes the connection with code 1002 as soon as the first two bytes indicate an
unmasked client frame, without waiting for an extended payload length.

## Client URLs

Use brackets around IPv6 literals, for example `ws://[::1]:8080/chat?next=/a?b=1`.
The dial address and HTTP `Host` header use `[::1]:8080`. The request target keeps
the complete query, including additional question marks.

If dialing or the opening handshake fails, `connect()` and `connect_with_dialer()`
return the error and leave the client closed. You can retry on the same client.

## Opening handshakes

The standalone listener requires `Sec-WebSocket-Version: 13`. A missing version returns
HTTP 400. An unsupported version returns HTTP 426 and advertises version 13.
Clients and servers check for each required upgrade header separately.

Opening handshakes reject empty input and malformed header lines with an error.
Each nonempty header line needs a name followed by a colon; values may contain further colons.

## Explicit write batching

`client.write_messages([]websocket.Message)` sends the supplied complete frames
in order without waiting to collect more traffic. It uses one socket write and
returns the wire byte count, including headers. Empty batches are a no-op.
Control frames must be at most 125 bytes; continuation frames are not accepted.
The same control payload limit applies to `write`, `write_ptr`, and `close`.
For `close`, the two-byte status code leaves at most 123 bytes for the reason.
An oversized reason sends no frame bytes and returns an error; the usual socket shutdown,
state reset, and close event still run.
Close frames are not accepted; call `client.close(code, reason)` for the closing handshake.
The entire batch is validated before any frames are sent.
Socket writes, including pongs from the reader, are serialized per connection.
On a write error, close the connection: a prefix may already have been sent.

## Incremental server frame decoding

`ServerFrameDecoder.decode(mut input)` processes masked client frames from a
caller-owned buffer without performing socket I/O. It supports incomplete input,
fragmented messages, interleaved controls, message limits, and protocol validation.
See [the decoder documentation](FRAME_DECODER.md) for buffer ownership and usage.

## Optional Linux reactor

`new_reactor()` serves already upgraded plaintext TCP sockets on an explicit worker
thread using epoll and eventfd. It provides bounded input/output work, cross-thread
send handles, backpressure, deadlines, and graceful shutdown. The existing `Client`
and `Server` APIs keep their execution model.
See [the reactor documentation](REACTOR.md) for ownership, callbacks, and limits.
See [text validation](FRAME_VALIDATION.md) for the ASCII fast path and Unicode fallback.

Incoming 64-bit frame lengths must have the most significant bit clear and fit in
V's `int` range. Oversized lengths are rejected before allocating the payload buffer.

Incoming messages in the blocking `Client` and `Server` APIs default to 8 MiB.
Set `ClientOpt.max_message_bytes` or `ServerOpt.max_message_bytes` to a positive
limit for the application. A frame or fragmented message that exceeds it is
closed with status 1009 before its payload is read.

A `Server` listens on every address of its family unless `ServerOpt.host` names one:
`websocket.new_server(.ip, 8080, '', host: '127.0.0.1')` accepts connections from the
local machine only. The host must be an address of the server's family (`'::1'` for `.ip6`).

The third argument to `new_server` sets the exact path for `listen()`. An empty path accepts
all paths. A listener on `/chat` accepts `/chat?room=1` and returns HTTP 404 for `/other`.
HTTP handlers that perform their own upgrades remain responsible for routing.
Repeated accept failures pause the listener for 5 ms, doubling up to 200 ms until success.

## Owning a client connection

Each connection emits one close event. The listener preserves a peer's valid close code
and reason. It accepts 1000–1003, 1007–1014 and 3000–4999. Other received codes cause
a protocol error (1002). An unexpected read failure without a close frame reports 1006,
which is never sent as a close frame.

When `listen()` is running, `close()` sends the closing frame and shuts down the TCP
socket to wake the reader. The listener then closes the descriptor, releases TLS and
fragment state, and emits the close event. Join the listener before reconnecting or
disposing the client. Closing a client without a running listener performs cleanup
synchronously. Pending frame writes finish before the socket is released.
Winsock does not wake a blocked wait when another thread shuts the socket down, so on
Windows a plain socket reader rechecks for `close()` every 100 ms while it waits.

The client treats schemes case-insensitively. For example, `WSS://` selects TLS and defaults to
port 443.
Plain `ws://` clients and accepted server connections do not create TLS contexts.
Only `wss://` clients allocate them, including the fresh context retained for reconnection
after `close`.

`wss://` clients verify the server certificate by default using the platform's default
trust store. To trust a specific CA bundle, pass `verify: '/path/to/ca.pem'` in
`websocket.ClientOpt`. To disable certificate verification explicitly (insecure; suitable
only for tests or controlled environments), pass `insecure_skip_verify: true`.

`client.connect_with_dialer(dialer)` accepts a callback with the signature
`fn (address string) !&net.TcpConn`. The callback returns a connected TCP socket and releases
any failed candidates itself. After it returns successfully, the WebSocket client owns the
socket, applies the configured timeouts and TLS, and performs the opening handshake.
A custom dialer must provide any proxy tunnel itself; `proxy_url` is rejected on this path.

After joining all readers and writers, call `client.dispose()` to release the connection and
TLS resources. It is safe before connecting, after a failed connection, or more than once.
Disposal is terminal: create a new client for a later connection.

## Upgrading an existing server transport

Both `handle_handshake` and `handle_transport_handshake` use the server's logger.
They receive no request target, so `ServerClient.resource_name` is empty. Keep
the original request target in the HTTP handler if you need it. On an open server,
all upgraded connections share one server-wide ping loop.

After parsing and validating an HTTP upgrade request, pass its stream and
`Sec-WebSocket-Key` to `server.handle_transport_handshake(transport, is_ssl, key)`.
The `ServerTransport` provides `read`, `write`, and `close`. Its reads must include
any unread bytes already buffered by the HTTP parser. A TLS adapter must
serialize access to its TLS session while allowing pending writes to proceed.
Its `close` method must be safe to call from another thread and wake a pending `read`.

The method sends the opening response, dispatches callbacks until the connection
ends, and closes the transport on both success and failure.
