## Description

`net` provides networking functions. It is mostly a wrapper to BSD sockets,
so you can listen on a port, connect to remote TCP/UDP services, and
communicate with them.

Blocking TCP reads on POSIX sockets use `SO_RCVTIMEO` to enforce the configured
read timeout directly in `recv`, avoiding a readiness poll before each read.
`set_read_timeout` updates this socket timeout; `no_timeout` and `infinite_timeout`
disable it. Deadline-only reads and nonblocking reads continue to use readiness
polling, as do sockets that do not support the receive-timeout option.
POSIX network waits backed by select reject descriptors at or above `FD_SETSIZE`.

On Windows, processes started by the program do not inherit the sockets that `net`, `net.unix`,
`picoev` and `fasthttp` open, nor the ones they accept, so a closed port is free again even while
such a process is running. TLS client connections that the TLS library opens itself are still
inherited. `net.new_socket_handle` opens a bare socket with the same property.

A deadline set with `set_read_deadline`, `set_write_deadline` or `set_accept_deadline` takes
precedence over the matching timeout for as long as it is set: a UDP read with a 400 ms deadline
waits 400 ms even under the 100 ms default timeout, and a TCP accept, whose timeout is infinite by
default, ends at its deadline. Set the deadline back to `time.Time{}` or `time.unix(0)` to return
to the timeout. These are the only unset deadline values; other timestamps, including those
within the first second of 1970, expire when they are in the past. The same rules apply to
`net.unix` waits. With an unset deadline and `no_timeout` or `infinite_timeout`, a wait has no
time limit. The deadline getters return an error for either unset value and otherwise return
the timestamp, including when it has already expired.
Far-future deadlines, including dates in year 9999, remain finite and retain their full timestamp.
Waits use bounded intervals internally so the remaining time cannot overflow a duration.

A deadline applies where an operation waits before its system call: the
`wait_for_read`/`wait_for_write`/`wait_for_accept` methods, and in the default build TCP reads and
accepts and UDP reads. In the default build, writes (TCP, UDP and Unix) and Unix stream reads and
accepts call `send`/`recv`/`accept` first and block there, where no deadline reaches them. Builds
with `-d net_nonblocking_sockets` or `-use-coroutines` wait first instead, so deadlines apply
there too. `-use-coroutines` builds enable `net_nonblocking_sockets` from the driver: sockets
are nonblocking and waits yield to the coroutine scheduler, so sibling coroutines keep running.
On Linux, `net` waits park the coroutine on the goroutine runtime's epoll poller; other
platforms and `net.unix` keep polling in 1 ms coroutine slices.

## Blocking and bounded operations

Reads, writes, accepts, dials, `read_line`/`read_line_max` and the name
resolution functions can block in the OS. Bound connection waits with the
per-connection deadline and timeout setters: `set_read_deadline`,
`set_read_timeout`, `set_write_deadline`, `set_write_timeout`,
`set_accept_deadline` and `set_accept_timeout`. A deadline takes precedence over
the matching timeout; `no_timeout` and `infinite_timeout` disable the relative
limit. `TcpListener.accept` and `net.unix.StreamListener.accept` default to an
infinite accept timeout, so set an accept deadline or timeout to bound them.
In `-d net_nonblocking_sockets` / `-use-coroutines` builds, dialing
(`dial_tcp`, `dial_tcp_with_bind`, `net.unix.connect_stream`) and the
`shutdown`/`close` fallback wait at most an internal 5 s `connect_timeout`.
DNS resolution (`lookup_host`, `resolve_ip`, `lookup_addr`, `resolve_addrs*`) and
reverse lookups have no V-level timeout and can block in the system resolver;
numeric literals avoid name resolution.
`TcpConn.read_line` and `read_line_max` switch a default-build connection to
blocking mode: on POSIX `read_timeout` (`SO_RCVTIMEO`) bounds `recv`, while
`read_deadline` only applies under `-d net_nonblocking_sockets` or
`-use-coroutines`.
No `net` functions carry `@[nosuspend]`: even pure address accessors have
compiler-generated autofree/ownership operations that the conservative
suspension check cannot prove non-suspending under `-autofree`.

Networking APIs support `-autofree`. Invalid-port and timeout results own their error values,
while preserving the messages and codes of the corresponding `net.err_*` constants.

Failed TCP connection attempts use stable error codes: `err_connection_refused.code()` for a
refused connection, `err_connect_timed_out.code()` for a connection timeout, and
`err_connect_failed.code()` for other connection failures. `dial_tcp` and `dial_tcp_with_bind`
retain the native socket diagnostics in their messages. When several resolved addresses fail,
the returned code describes the last attempt. Address resolution and local bind errors retain
their existing error codes. Read timeouts use `err_timed_out_code`, including mbedTLS reads.

UDP multicast example:

```v
import net

mut socket := net.listen_udp('0.0.0.0:9999')!
socket.join_multicast_group('224.0.0.1', '0.0.0.0')!
socket.set_multicast_ttl(2)!
socket.set_multicast_loop(true)!
```

Addresses print as `host:port`, with IPv6 bracketed and rendered per RFC 5952:
`127.0.0.1:8080`, `[2001:db8::1]:8080`. A scoped (link-local) address also
carries its RFC 4007 zone, as the numeric interface index the kernel reported:
`[fe80::1%3]:8080`. Both `split_address` and `dial_tcp` accept that form, so an
address read off a socket with `peer_addr()` stays usable as a dial target.

`lookup_host(name)` resolves a host name to IPv4 and IPv6 address strings in resolver order.
`resolve_ip(name)` returns the first address. Numeric literals are accepted, including bare or
bracketed IPv6, and results omit brackets and ports. Pass only a host name: `host:port` inputs,
malformed brackets, empty names, and names containing NUL bytes return errors. DNS results depend
on the host's resolver configuration and can contain more than one address.

## TLS trust stores

TLS clients that do not receive an explicit CA bundle use the operating system
trust store: `SSL_CERT_FILE` when set, then `SSL_CERT_DIR` (a platform-separated
list of OpenSSL `c_rehash`-style directories), otherwise the Windows ROOT store
on Windows and the well-known bundle paths on Unix-like systems. An existing but
empty or unreadable store is an error; it is never replaced with public roots.
An explicitly configured CA bundle always replaces the default store, and a
bundle containing any unparseable certificate is rejected rather than partially
trusted. `default_ca_store()` returns a `CaTrustStore` whose `description()`
names the selected source for diagnostics.

Applications that need roots on a system with no trust store can opt in to the
embedded Mozilla snapshot. Only binaries that import this module contain the
embedded bundle:

```v
import net.mbedtls.fallback

fn main() {
	fallback.install()
}
```

On Windows, the mbedTLS/HTTP-3 path reads the administrator-managed ROOT
certificate store through CryptoAPI. A ROOT certificate mbedTLS cannot parse is
omitted from the bundle, so one unusable OS entry cannot break the whole store;
when no certificate is usable the store is reported as empty, not available.
`SSL_CERT_FILE` remains authoritative when set, and the opt-in fallback is used
only when no store exists. HTTP/1.1 and HTTP/2 keep using SChannel there. macOS
Keychain integration is follow-up work.

## IPv4 subnets

`parse_cidr('192.168.1.77/24')!` creates an `IPNet` retaining the original address and
computing its masked `network()`, `broadcast()`, and `size()`. `contains('192.168.1.2')`
checks membership and returns false for malformed queries. Prefixes range from 0 to 32.
`parse_ip` and `format_ip` convert between dotted IPv4 addresses and `u32` values. Parsing
rejects invalid octets, leading zeroes, and numeric overflow. IPv6 CIDR is unsupported.

`resolve_ipaddrs` rejects an empty address with an error. Use `:port` for the IPv4 or IPv6
wildcard address, according to the selected address family.
