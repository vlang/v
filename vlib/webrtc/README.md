## Description

`webrtc` is an implementation of the WebRTC protocol stack in V. It connects two peers directly
from an offer and an answer, and carries data channels between them. It does not bind libwebrtc.

## A peer connection with a data channel

The offer, the answer and the candidates travel over whatever signalling you already have.

```v
import time
import webrtc

fn main() {
	mut pc := webrtc.PeerConnection.new(
		ice_servers: [webrtc.IceServer{
			urls: ['stun:stun.l.google.com:19302']
		}]
	)!
	defer { pc.close() }

	mut chat := pc.create_data_channel('chat')!

	offer := pc.create_offer()!
	pc.set_local_description(offer)!
	// Send offer.sdp and pc.local_candidates() to the peer, and apply what it sends back:
	//   pc.set_remote_description(webrtc.SessionDescription{ typ: .answer, sdp: answer })!
	//   pc.add_ice_candidate(line)!

	pc.wait_connected(30 * time.second)!
	chat.send_text('hello')!

	message := chat.recv(5 * time.second)!
	println(message.text())
}
```

The answering side calls `set_remote_description` with the offer, then `create_answer`,
`set_local_description`, and `accept_data_channel` for each channel the caller opened.

`examples/webrtc/peer_connection.v` runs both ends in one process.

## Modules

Each protocol is a module that can be used on its own. The codecs do no I/O.

| Module               | Purpose                                                  |
|----------------------|----------------------------------------------------------|
| `webrtc`             | Peer connections, JSEP offer/answer                      |
| `webrtc.ice`         | ICE agent over UDP (RFC 8445), UDP multiplexing          |
| `webrtc.stun`        | STUN messages (RFC 8489)                                 |
| `webrtc.stunclient`  | STUN over UDP with retransmission                        |
| `webrtc.turn`        | TURN client over UDP (RFC 8656)                          |
| `webrtc.mdns`        | Resolver and responder for `.local` ICE candidates       |
| `webrtc.dtls`        | DTLS 1.2, ECDHE-ECDSA with AES-128-GCM                   |
| `webrtc.sctp`        | SCTP over DTLS                                           |
| `webrtc.datachannel` | Data channels (RFC 8831, RFC 8832)                       |
| `webrtc.srtp`        | SRTP and SRTCP (RFC 3711, RFC 7714)                      |
| `webrtc.rtp`         | RTP packets (RFC 3550, RFC 8285)                         |
| `webrtc.rtcp`        | RTCP packets                                             |
| `webrtc.sdp`         | SDP (RFC 8866) and the WebRTC attributes                 |
| `webrtc.netaddr`     | IP and socket address values                             |
| `webrtc.transport`   | Conversions between socket and `netaddr` addresses       |
| `webrtc.logging`     | Leveled logging                                          |

There is no media track abstraction and no congestion control. A negotiated audio or video
section gets keyed SRTP contexts, used through `send_rtp` and `recv_rtp`.

## Relays

Add a TURN server for peers that cannot reach each other directly. Set `ice_gather_policy` to
`.relay_only` to force the relay, or to `.no_host` to keep local addresses out of the candidates.

```v
import webrtc

mut pc := webrtc.PeerConnection.new(
	ice_servers: [
		webrtc.IceServer{
			urls:       ['turn:relay.example:3478']
			username:   'user'
			credential: 'secret'
		},
	]
)!
pc.close()
```

## One port for every connection

A server can share one UDP port between its connections with `ice.UdpMux`. Close the mux after
the connections that use it. It cannot be combined with `ice_port_pool`.

```v
import webrtc
import webrtc.ice

mut mux := ice.UdpMux.new(port: 19133)!
defer { mux.close() }

mut pc := webrtc.PeerConnection.new(ice_udp_mux: mux)!
defer { pc.close() }
```

## Message limits

`Configuration.max_message_size` is the advertised receive limit for one message, 256 KiB by
default. `pc.peer_max_message_size()` reports the peer's limit, where zero means unlimited.
`pc.statistics().max_message_size` is what can actually be sent; it is zero before SCTP is set up.

Pace writes with `channel.buffered_amount()`. A send over the local queue budget fails with
`queue_full` before anything is queued, and can be retried once the queue drains. A `too_large`
error needs a smaller message.

## Cryptography

DTLS certificates use `crypto.ecdsa`, which is backed by the bundled mbedTLS by default. Build with
`-d use_openssl` to use the system OpenSSL instead.

`webrtc.internal.aes` uses lookup tables, so it is not constant time. Code that shares a CPU cache
with an attacker could leak key material through timing.
