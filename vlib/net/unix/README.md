## Description

`net.unix` provides Unix domain sockets:

- `listen_stream(path, options)` creates a `StreamListener`; `ListenOptions`
  sets the accept `backlog` (128 by default).
- `connect_stream(path)` connects to a listening socket and returns a
  `StreamConn`.
- `stream_socket_from_handle(fd)` wraps an existing descriptor.

`StreamConn` and `StreamListener` expose blocking reads and writes with
optional deadlines and timeouts (`set_read_deadline`, `set_write_timeout`,
`accept_timeout`, ...), and `close()` releases them. `shutdown(handle, config)`
and `close(handle)` operate on raw descriptors.

This module is only available on Unix-like systems, where Unix domain sockets
are supported.
