# net.utp

`net.utp` implements the version 1 wire format and reliable byte stream described by
[BEP 29](https://www.bittorrent.org/beps/bep_0029.html) in V. A `Conn` owns protocol state;
the application owns its UDP socket, peer address, clock, and event loop. Importing this module
opens no sockets and starts no threads.

## Driving a connection

Create a client with `new_client(connection_id, config)` and call `start(now)` to obtain its SYN.
Create a server with `new_server(initial_seq, config)` and pass the initiating SYN to `poll`.
Choose client connection IDs and server initial sequence numbers randomly in real applications.
The application must keep IDs unique for each peer and route datagrams to the correct connection.

All times are **monotonic microseconds** supplied by the caller. Equal timestamps are allowed;
going backwards returns an error. Only the low 32 bits appear on the wire. Each operation returns
an `Output`, either directly or through `ReadResult.output`:

- Send every datagram in `outgoing` to the associated peer promptly, in order.
- Handle `events`. `readable` means ordered bytes became available; call `read` to consume them.
- Replace the connection's timer with `next_timeout`, an absolute microsecond deadline. If it
  is present, call `tick` at that time even when no UDP traffic arrives. `none` disarms the timer.

| Method | Operation |
| --- | --- |
| `start(now)` | Send a client's initial SYN; a server is already listening. |
| `poll(datagram, now)` | Process one datagram from this connection's peer. |
| `write(bytes, now)` | Copy bytes into the send queue and emit currently permitted packets. |
| `read(limit, now)` | Consume up to `limit` ordered bytes and advertise freed receive space. |
| `tick(now)` | Process retransmissions, window probes, and the close timer. |
| `close(now)` | Send FIN after queued bytes; continue receiving the peer's stream. |
| `abort(now)` | Discard pending writes, send RESET when active, and stop. |
| `state()` | Read the current state without changing it. |

Serialize calls on each connection. A full send queue returns an error without accepting any of
the supplied bytes. Retry after acknowledgements release space. A successful write means the
library accepted the bytes; acknowledgement and delivery happen later.

Always send the output of `read`, even when the application has nothing to write. Its window
update lets a peer blocked on receive capacity resume. A small, reliable probe recovers when
an update is lost. Invalid wire packets and connection IDs return errors and may be discarded.
RESET and exhausted retries produce `reset` and `timed_out` events respectively; both stop the
connection and disarm its timer. The application decides whether to create a new connection.

### A deterministic exchange without sockets

The fixed IDs and timestamps below make the example reproducible. Replace the datagram handoffs
with UDP writes and reads, and the timestamps with a monotonic clock, in an application.

```v
import net.utp

fn exchange() ! {
	mut client := utp.new_client(12345, utp.Config{})!
	mut server := utp.new_server(60000, utp.Config{})!
	syn := client.start(0)!
	syn_ack := server.poll(syn.outgoing[0], 100)!
	connected := client.poll(syn_ack.outgoing[0], 200)!
	for datagram in connected.outgoing {
		server.poll(datagram, 300)!
	}
	data := client.write('hello'.bytes(), 400)!
	for datagram in data.outgoing {
		ack := server.poll(datagram, 500)!
		for reply in ack.outgoing {
			client.poll(reply, 600)!
		}
	}
	read := server.read(1024, 700)!
	assert read.data.bytestr() == 'hello'
	for datagram in read.output.outgoing {
		client.poll(datagram, 800)!
	}
}

fn main() {
	exchange() or { panic(err) }
}
```

### Closing

FIN consumes a sequence number. An out-of-order FIN waits for preceding data; `eof` is then
emitted once. `ReadResult.eof` becomes true after the last buffered byte is read. Receiving FIN
does not discard pending writes or half-close the local stream. Call `close` when the application
has finished writing in that direction.

After both streams finish and all local packets are cumulatively acknowledged, the connection
enters `draining` for 120 seconds, covering twice the maximum retransmission timeout even when
the peer's timeout is much larger than the local one. Keep routing datagrams and
servicing its timer: duplicate FINs need another ACK if the first was lost. The final timer
produces one `closed` event, after which the connection can be discarded.

## Protocol and resource bounds

All five packet types, linked extensions, selective ACKs, sequence wrap, duplicate suppression,
and bounded ordered/out-of-order receive buffers are supported. Unknown extensions are retained
by `decode_packet`; the connection ignores their contents.

SACK bit zero represents `ack_nr + 2`, with least-significant-bit-first order within each byte.
STATE does not consume a sequence number, including the server's SYN response. This follows
[libutp's receive behavior](https://github.com/bittorrent/libutp/blob/master/utp_internal.cpp),
which initializes the client's ACK to the SYN response's sequence number minus one; BEP 29's
setup diagram is inconsistent with its non-consuming STATE rule. The client sends SYN with its
receive ID and subsequent packets with that ID plus one, wrapping at 16 bits. The server uses
the opposite direction's IDs.

RTT and RTTVAR use BEP 29's smoothing factors and exclude retransmitted packets from RTT samples.
The initial timeout is one second; measured timeouts have a 500 ms floor. Repeated timeouts
double up to 60 seconds. Three duplicate ACKs, or three selectively acknowledged later packets,
trigger fast retransmission. Only STATE packets with an unchanged receive window count
as duplicate ACKs. Loss halves the congestion window. A timeout resets it to 150 bytes
and reduces new packet sizes to 150 bytes. Retransmissions retain their original sequence number
and payload, since uTP sequence numbers count packets rather than bytes. Packet sizes grow again
as the delay-controlled window recovers.

Delay control uses 120 one-second minimum-delay buckets and a 100 ms queueing target. Window
changes depend on acknowledged bytes and delay relative to that target. The sender also respects
advertised receive capacity. Congestion accounting includes headers; receive-window accounting
counts application payload bytes.

Defaults are 256 KiB each for send and receive buffers, 1200-byte outgoing datagrams, and eight
retries. Incoming datagrams are limited by `max_receive_packet_size`, which defaults to 65507.
Out-of-order admission reserves space for one maximum acceptable missing payload, avoiding
deadlock when later packets have already been selectively acknowledged. For small buffers and
a known peer packet limit, lower `max_receive_packet_size` to retain more out-of-order packets.
Both buffers must fit at least one configured packet. The configurable maximum packet size is
150 to 65507 bytes; conservative sizes avoid IP fragmentation. The send window also has a
1024-packet limit, below RFC 1982's ambiguous half-range. The receiver retains at most the
2017 forward sequence positions representable by SACK. ACK masks are shortened as needed to fit
the current packet size; data outside the shortened mask remains buffered.

`Packet.encode` and `decode_packet` support wire inspection and external dispatchers. They check
the 20-byte header, version, type, extension lengths, nonempty DATA, and payload-free
SYN/STATE/RESET. Datagrams are limited to 65507 bytes, extension chains to 16 entries, and SACK to
one extension per packet.

## Validation and scope

```sh
./v -silent test vlib/net/utp/
./v fmt -verify vlib/net/utp/
./v check-md vlib/net/utp/README.md
```

Each implementation file has a corresponding test file. Tests cover literal wire vectors,
malformed and truncated input, every SACK bit, exhaustive 16-bit sequence boundaries, timestamp
wrap, ordered delivery, RTT and backoff, delay history expiry, flow control, handshake retries,
FIN/RESET, and deterministic duplex simulations with loss, duplication, reordering, and a slow
reader. Tests use no network or wall clock.

A separate Linux UDP loopback smoke check passed the handshake, a 1000-byte client transfer,
and a server reply using real sockets and a monotonic clock. It is not part of the offline suite.

This first version has no socket helpers, shared-socket demultiplexer, path MTU discovery,
encryption, or BitTorrent-specific behavior. Third-party interoperability and congestion fairness
on real links have not been validated. Internal simulations and wire vectors do not substitute
for interoperability or network performance measurements.
