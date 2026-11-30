# net.utp — BEP 29 (uTP) in pure V

`net.utp` implements the version 1 wire format and transport behaviour of
BEP 29 (Micro Transport Protocol, "uTP") in pure V. It is a caller-driven
protocol engine, in the same style as `net.quic`: the module never opens a
socket, never reads the clock and never starts a goroutine. All state changes
are pure functions of the data and timestamps the caller passes in, so the
whole module is deterministic and `v test` stays offline.

## The Output / caller-I-O contract

Every entry point that can change state returns an `Output`:

- `outgoing []Datagram` — bytes the caller must send. Each `Datagram` has a
  `bytes []u8` field containing one complete uTP packet (header + payload).
- `events []Event` — connection-level notifications: `.connected`, `.eof`,
  `.reset`, `.closed`.
- `next_timeout ?i64` — an absolute time in **microseconds on the caller's
  clock**, or `none` when there is no outstanding retransmission.

The `Conn` owns no socket. The caller drives it by:

1. Passing received UDP payloads to `on_datagram(data, now_us)`.
2. Writing `out.outgoing` datagrams to its own socket.
3. Scheduling a timer from `out.next_timeout` and calling
   `on_timeout(now_us)` when it fires.
4. Draining delivered bytes with `read()`.

## Timebase rule

Time is supplied by the caller, never read inside the module. Every
time-bearing method takes `now_us i64`, the current time in microseconds as
returned by `time.now().unix_micro()`. Use the **same clock** for
`on_datagram`, `write`, `on_timeout`, `close` and `reset`, and feed
`next_timeout` back into the timer that fires `on_timeout`. A monotonic
microsecond clock is recommended; the value is truncated to 32 bits for the
wire `timestamp` field, so elapsed comparisons must stay within that range.

## Usage

The example below shows the caller wiring a `net.UdpConn` to the three entry
points. It is illustrative (`v ignore`) and omits error handling details.

```v ignore
import net
import net.utp
import time

fn pump(mut sock net.UdpConn, mut conn &utp.Conn, peer net.Addr) ! {
	// start() emits the SYN into out.outgoing.
	mut out := conn.start(time.now().unix_micro())!

	for {
		// 1. The caller owns I/O: send everything the Conn produced.
		for dg in out.outgoing {
			sock.write_to(peer, dg.bytes) or { continue }
		}
		// 2. Handle events: .connected, .eof, .reset, .closed.
		for ev in out.events {
			handle_event(ev)
		}
		// 3. Use out.next_timeout (absolute microseconds) as a timer.
		//    When it fires, call on_timeout with the same clock.
		// 4. Read one UDP datagram, then feed it back in.
		mut buf := []u8{len: 1500}
		n, _ := sock.read(mut buf) or { break }

		now := time.now().unix_micro()
		if n > 0 {
			out = conn.on_datagram(buf[..n], now)!
		} else {
			out = conn.on_timeout(now)!
		}
	}
}
```

## Limitations / not yet implemented

- **No socket helpers.** The module does not bind, connect or own a UDP
  socket; wiring transport I/O is entirely the caller's job.
- **No multi-connection demux on one socket.** There is no connection-id
  router or listener that shares a single socket across peers. Use one
  connection per socket for now.
- **One connection per `Conn`.** A `Conn` models a single uTP connection;
  there is no multiplexing of several streams over one instance.
- **No in-tree third-party interop harness.** Wire-format and protocol
  behaviour are covered by deterministic unit tests, but there is no
  checked-in harness for interoperability with other uTP implementations.
- **No packet pacing.** Outgoing packets are emitted as fast as they are
  produced; the delay-based window controller adjusts the window size, but
  transmission is not paced over time.

For the design rationale and tracking discussion, see the corresponding
`net.utp` issue on the V repository.
