module quic

import time
import crypto.rand

// RFC 9000/9001 — QuicConn is the top-level connection struct wiring
// together every independently-built piece from Phases 0-8: packet/header
// protection, the TLS 1.3 handshake, packet number spaces, CRYPTO stream
// reassembly, loss detection, NewReno congestion control, and
// connection-lifecycle bookkeeping (idle timeout, CONNECTION_CLOSE,
// stateless reset, ECN). No prior file composes any two of these; this file
// is that composition.
//
// Phase 9a scope: connection establishment only, through the real RFC 9001
// §4.1.2 "confirmed" checkpoint (not merely "complete" -- see
// handshake_confirm.v). Steady-state 1-RTT application data (STREAM frames,
// flow control, open/write/read_stream) is Phase 9b's job; this file
// accepts those frame types on the wire without erroring (they are legal at
// this packet-number space, RFC 9000 §12.4) but does not yet act on them.
//
// Single-threaded, caller-driven event loop (the tracking issue's own
// wording: "mirroring how quiche/ngtcp2 expose themselves as libraries"):
// this struct owns state, the caller owns actual socket I/O and calls
// poll()/process_timeouts() to advance it. Nothing happens off the
// caller's own call stack -- no locks, no background threads.
//
// Connection migration is out of v1 scope (stateless_reset.v/pmtu.v say so
// too): this endpoint issues exactly one connection ID of its own (`scid`,
// sequence 0) and never sends NEW_CONNECTION_ID or PATH_CHALLENGE. It does
// follow the peer's connection IDs (RFC 9000 §5.1): NEW_CONNECTION_ID frames
// fill `peer_cids`, an increased Retire Prior To retires connection IDs with
// RETIRE_CONNECTION_ID and can move `dcid`, and PATH_CHALLENGE is answered
// with PATH_RESPONSE (§8.2.2).

// local_cid_len is this client's own chosen connection-ID length -- within
// RFC 9000 §17.2's 20-byte v1 limit, matching common real-world practice
// (quiche and others typically use 8).
const local_cid_len = 8

// aead_tag_len is AES-128-GCM's fixed authentication tag length (RFC 9001
// §5.3), confirmed against initial_exchange_test.v's own literal use in the
// same padding-size calculation this file's build_initial_packet mirrors.
const aead_tag_len = 16

// RFC 9000 §20.1, FINAL_SIZE_ERROR.
const quic_error_final_size = u64(0x06)

// quic_error_protocol_violation is RFC 9000 §20.1's PROTOCOL_VIOLATION --
// the fallback CONNECTION_CLOSE error code for an internal failure that
// carries no more specific QUIC error code of its own (see close_with_error).
const quic_error_protocol_violation = u64(0x0a)

// quic_error_connection_id_limit is RFC 9000 §20.1's
// CONNECTION_ID_LIMIT_ERROR.
const quic_error_connection_id_limit = u64(0x09)

// max_pending_path_responses bounds how many PATH_CHALLENGE echoes are held
// for the next send: the first this many challenges since the last send are
// answered and any further ones are dropped, so a burst of tiny frames cannot
// grow this connection's send queue (each answer is a padded 1200-byte
// datagram's worth of work).
const max_pending_path_responses = 16

// max_control_frame_payload bounds one packet's worth of queued
// RETIRE_CONNECTION_ID / PATH_RESPONSE frames, leaving room for the short
// header and AEAD tag inside the 1200-byte minimum datagram.
const max_control_frame_payload = 1000

// max_crypto_frame_data bounds one CRYPTO frame's payload so the encoded
// frame (type + up to 8-byte offset + 2-byte length) stays within
// max_control_frame_payload, leaving room for the packet header and AEAD tag
// under the 1200-byte path limit.
const max_crypto_frame_data = max_control_frame_payload - 16

// PeerConnectionId is one connection ID the peer issued for this endpoint to
// send to, with the stateless reset token that came with it (empty when it
// was not provided, e.g. the handshake connection ID without the transport
// parameter).
struct PeerConnectionId {
	cid   []u8
	token []u8
}

// default_max_ack_delay is RFC 9000 §18.2's stated default for the
// max_ack_delay transport parameter, used until the peer's own value (if
// any) is known.
const default_max_ack_delay_ms = u64(25)

pub enum ConnectionState {
	handshaking
	established
	closing
	draining
	closed
}

// QuicDatagram is one UDP datagram this connection needs the caller to
// actually write to the socket.
pub struct QuicDatagram {
pub:
	bytes []u8
}

pub enum QuicEventKind {
	handshake_confirmed
	connection_closed
	peer_stream_opened
}

// QuicEvent reports one thing that happened during a poll()/
// process_timeouts() call. `error_code`/`reason` are set only for
// connection_closed; `stream_id` is set only for peer_stream_opened.
pub struct QuicEvent {
pub:
	kind       QuicEventKind
	error_code ?u64
	reason     string
	stream_id  ?u64
}

// PollResult reports everything one poll()/process_timeouts() call
// produced: events, datagrams the caller must now send, and when to next
// call process_timeouts() if nothing else arrives first (none means no
// timer is currently armed).
pub struct PollResult {
pub mut:
	events       []QuicEvent
	outgoing     []QuicDatagram
	next_timeout ?u64
}

// DialParams is everything dial() needs beyond what it decides for itself
// (connection IDs, ClientHello random). `transport_parameters` is this
// client's own OFFERED set; dial() overrides its
// initial_source_connection_id with the freshly-picked scid regardless of
// what the caller set there.
pub struct DialParams {
pub:
	// server_name is the name the caller dials: one pair of brackets and one trailing dot are
	// removed, and an IP literal is sent in no server_name extension but still checked against
	// the certificate (see normalise_client_server_name).
	server_name          string
	ca_bundle_pem        string
	alpn_protocols       []string
	transport_parameters QuicTransportParameters
}

@[heap]
pub struct QuicConn {
mut:
	role  QuicRole
	state ConnectionState

	original_dcid []u8
	dcid          []u8
	scid          []u8
	// dcid_sequence is the peer-assigned sequence number of `dcid` (0 for
	// the connection ID the peer chose during the handshake).
	dcid_sequence u64
	// peer_cids holds the peer's active (not retired) connection IDs by
	// sequence number, including the one in use; seeded lazily by
	// track_current_dcid on the first NEW_CONNECTION_ID frame.
	peer_cids        map[u64]PeerConnectionId
	peer_cids_seeded bool
	// largest_retire_prior_to is the highest Retire Prior To received
	// (RFC 9000 §19.15).
	largest_retire_prior_to u64
	// pending_retire_cids and pending_path_responses are control frames
	// owed to the peer, sent by drain_pending_cid_and_path_frames.
	pending_retire_cids    []u64
	pending_path_responses [][]u8
	// retiring holds the sequence numbers retired and not yet acknowledged:
	// queued, in flight or lost (see queue_retirement).
	retiring map[u64]bool
	// *_sent_frames hold, per space, the frames sent again if they are lost
	// (RFC 9000 §13.3): CRYPTO and RETIRE_CONNECTION_ID.
	initial_sent_frames           SentFrames
	handshake_sent_frames         SentFrames
	app_sent_frames               SentFrames
	peer_scid                     []u8
	token                         []u8
	retry_accepted                bool
	processed_first_server_packet bool
	retry_scid                    ?[]u8

	handshake            ?&Tls13ClientHandshake
	handshake_completion &HandshakeCompletionState
	pn_spaces            &QuicPacketNumberSpaces

	initial_keys_client      QuicPacketProtectionKeys
	initial_keys_server      QuicPacketProtectionKeys
	initial_keys_discarded   bool
	handshake_keys_client    ?QuicPacketProtectionKeys
	handshake_keys_server    ?QuicPacketProtectionKeys
	handshake_keys_discarded bool
	// handshake_ack_received records that the peer acknowledged one of this
	// endpoint's Handshake packets (RFC 9002 §6.2.2.1, unvalidated_probe_space).
	handshake_ack_received bool
	app_write_keys         ?QuicPacketProtectionKeys
	app_read_keys          ?&KeyUpdateState

	// app_write_secret/app_write_generation track this endpoint's OWN 1-RTT
	// send-key generation, independently of app_read_keys' read-side
	// generation chain (RFC 9001 §6.1: "each side's traffic secret chain
	// advances on its own schedule" -- key_update.v's own doc comment says
	// the same). RFC 9001 §6.2 requires this side's SEND keys to catch up
	// to whatever generation the PEER has advanced to (see
	// sync_write_keys_to_peer_update) -- the key phase bit sent on the wire
	// is this generation's parity (odd generation -> phase 1), matching RFC
	// 9001 §6's "toggled to signal each subsequent key update".
	app_write_secret     []u8
	app_write_generation int

	initial_crypto               &CryptoStreamReassembler
	initial_crypto_consumed      u64
	handshake_crypto             &CryptoStreamReassembler
	handshake_crypto_consumed    u64
	handshake_crypto_send_offset u64

	client_hello               []u8
	initial_crypto_send_offset u64
	pending_initial_crypto     ?[]u8
	pending_handshake_crypto   ?[]u8
	// Server-role state used by accept() and QuicListener.
	server_handshake       ?&Tls13ServerHandshake
	server_accept_params   ?ServerHandshakeParams
	server_negotiated_alpn string
	amplification          AntiAmplificationLimiter
	resources_freed        bool
	handshake_done_pending bool

	loss_detection     &QuicLossDetectionTimer
	congestion_control NewRenoCongestionControl

	own_max_idle_timeout_ms u64
	idle_timeout            IdleTimeoutState
	connection_close        ConnectionCloseTracker
	stateless_reset         StatelessResetTracker
	ecn                     EcnState

	// *_received hold, per space, the packet numbers this endpoint still
	// acknowledges and the floor below which packets are duplicates (RFC
	// 9000 §12.3, §13.2.3). Ranges stay until an ACK carrying them is
	// itself acknowledged (§13.2.4), not just until one ACK is sent.
	initial_received   ReceivedPacketSet
	handshake_received ReceivedPacketSet
	app_received       ReceivedPacketSet

	// *_ack_eliciting_pending track whether ANY packet received since this
	// space's last ACK was ack-eliciting (RFC 9000 §13.2.1: all frames
	// except ACK, PADDING, and CONNECTION_CLOSE). drain_outgoing's auto-ACK
	// gates on this, not just on *_received being non-empty -- see
	// frame_is_ack_eliciting's own doc comment for why the two must be
	// tracked separately.
	initial_ack_eliciting_pending   bool
	handshake_ack_eliciting_pending bool
	app_ack_eliciting_pending       bool

	connection_start u64

	// -- Phase 9b: steady-state 1-RTT state ---------------------------------
	own_transport_parameters QuicTransportParameters

	streams              &QuicStreamSet
	stream_send_windows  map[u64]&FlowControlWindow
	stream_recv_windows  map[u64]&ReceiveWindow
	pending_stream_write map[u64]PendingStreamWrite
	pending_stream_reset map[u64]u64 // stream_id -> error_code, queued RESET_STREAM frames
	conn_bytes_read      u64
	// Every peer-initiated stream ID a peer_stream_opened event has already
	// been reported for. Keyed on the specific ID handle_stream_frame/
	// handle_reset_stream_frame were actually called with, NEVER derived
	// from c.streams' own existence map -- get_or_create silently
	// auto-creates every lower-numbered same-category sibling as an empty
	// filler (RFC 9000 §2.1), so an out-of-order arrival (ordinary over
	// UDP) would otherwise cause a real stream's own later STREAM/
	// RESET_STREAM frame to hit the fast already-exists path and never be
	// announced. See note_peer_stream_discovered.
	announced_peer_streams map[u64]bool

	conn_send_window FlowControlWindow
	conn_recv_window ReceiveWindow

	// local_max_streams_* are the FIXED caps this endpoint advertised to the
	// peer (via own_transport_parameters) for how many streams the peer may
	// open to us -- v1 simplification: never dynamically raised with a
	// follow-up MAX_STREAMS frame of our own (documented follow-up, not a
	// Phase 9b blocker). peer_max_streams_* are the CURRENT caps the peer
	// has told us (initial transport parameter, then raised by any
	// MAX_STREAMS frames received) for how many streams we may open to it.
	local_max_streams_bidi u64
	local_max_streams_uni  u64
	peer_max_streams_bidi  u64
	peer_max_streams_uni   u64
	// last value we've already told the peer we're blocked at, per
	// direction -- avoids re-sending a redundant STREAMS_BLOCKED for the
	// same still-unraised limit on every subsequent open_stream() call.
	streams_blocked_sent_bidi ?u64
	streams_blocked_sent_uni  ?u64
	pending_streams_blocked   []StreamDirection

	pending_close      ?PendingClose
	sent_close_payload ?[]u8 // Only retained while closing for retransmission.
	closing_deadline   ?u64
}

// PendingStreamWrite accumulates data queued via write_stream() awaiting
// the next drain_outgoing() call -- fin OR-latches (once true, a later
// write_stream(..., fin: false) call never un-sets it; RFC 9000 §3.1 has no
// "un-FIN" operation). `sent` counts the bytes of `data` already sent: a
// large write goes out in chunks, and the entry is removed once all of it,
// FIN included, has been sent.
struct PendingStreamWrite {
mut:
	data []u8
	fin  bool
	sent int
}

// PendingClose is set by the public close() API and drained by the next
// poll()/process_timeouts() call (which has the `now`/PollResult context
// close() itself deliberately doesn't take -- matching the "nothing
// happens off the caller's own call stack" rule the rest of this file
// follows).
struct PendingClose {
	error_code           u64
	reason               string
	is_application_error bool
}

// connection_id returns this connection's own SCID as a string key for
// callers outside module quic (e.g. net.http's H3Server peer table).
pub fn (c &QuicConn) connection_id() string {
	return c.scid.bytestr()
}

// client_handshake returns the client-side TLS handshake state.
fn (c &QuicConn) client_handshake() &Tls13ClientHandshake {
	return c.handshake or { panic('quic: missing client handshake') }
}

// state reports which of RFC 9000's connection lifecycle states this
// connection is currently in.
pub fn (c &QuicConn) state() ConnectionState {
	return c.state
}

// role reports which side of the connection this endpoint is. v1 is always
// .client (see stream.v's QuicRole doc comment).
pub fn (c &QuicConn) role() QuicRole {
	return c.role
}

// negotiated_alpn reports the ALPN protocol the server selected, or none
// before EncryptedExtensions has been processed (i.e. before
// handshake_confirmed can even fire -- ALPN is settled well before the
// handshake completes, so a caller checking this after handshake_confirmed
// always gets a value, never none).
pub fn (c &QuicConn) negotiated_alpn() ?string {
	if h := c.handshake {
		return h.negotiated_alpn()
	}
	if c.server_negotiated_alpn == '' {
		return none
	}
	return c.server_negotiated_alpn
}

// -------------------------------------------------------------------------
// Streams and application data (Phase 9b)
// -------------------------------------------------------------------------

// ensure_stream_windows lazily creates `id`'s per-stream flow-control
// windows the first time this connection sees it -- from either side (a
// local open_stream() call, or the first STREAM/RESET_STREAM/etc. frame
// naming a peer-opened stream). Both directions' windows are always
// created regardless of which half `id`'s category actually has (matches
// new_quic_stream's own "populate exactly the halves this endpoint has"
// pattern being a SEPARATE, QuicStream-level concern -- an unused window
// here just never gets touched, which is cheaper than threading the
// has_send/has_recv distinction through every call site).
fn (mut c QuicConn) ensure_stream_windows(id StreamId) {
	if id.value !in c.stream_send_windows {
		limit := initial_send_limit_for_stream(id, c.role, c.peer_transport_parameters())
		mut w := new_flow_control_window(limit)
		c.stream_send_windows[id.value] = &w
	}
	if id.value !in c.stream_recv_windows {
		limit := initial_receive_limit_for_stream(id, c.role, c.own_transport_parameters)
		mut w := new_receive_window(limit)
		c.stream_recv_windows[id.value] = &w
	}
}

// open_stream opens a new LOCALLY-initiated stream (bidirectional if `bidi`,
// else unidirectional), enforcing RFC 9000 §4.6's peer-imposed MAX_STREAMS
// limit -- QuicStreamSet.open_local_stream itself does NOT check this (see
// its own doc comment), so this is where that check belongs. Queues a
// STREAMS_BLOCKED frame (once per still-unraised limit value, not on every
// call, and at most one queued per direction) when blocked, per RFC 9000
// §19.14.
pub fn (mut c QuicConn) open_stream(bidi bool) !u64 {
	direction := if bidi { StreamDirection.bidirectional } else { StreamDirection.unidirectional }
	opened_count := if bidi { c.streams.next_local_bidi } else { c.streams.next_local_uni }
	limit := if bidi { c.peer_max_streams_bidi } else { c.peer_max_streams_uni }
	if opened_count >= limit {
		already_reported := if bidi {
			c.streams_blocked_sent_bidi
		} else {
			c.streams_blocked_sent_uni
		}
		mut should_report := true
		if v := already_reported {
			should_report = v != limit
		}
		if should_report {
			// One queued frame per direction: the drain reads the limit
			// when it sends, and the queue can wait for the congestion window.
			if direction !in c.pending_streams_blocked {
				c.pending_streams_blocked << direction
			}
			if bidi {
				c.streams_blocked_sent_bidi = limit
			} else {
				c.streams_blocked_sent_uni = limit
			}
		}
		return error('quic: STREAM_LIMIT: peer allows only ${limit} ${direction} stream(s), already opened ${opened_count}')
	}
	stream := c.streams.open_local_stream(direction)
	c.ensure_stream_windows(stream.id)
	return stream.id.value
}

// write_stream queues `data` (and, if `fin`, the end of the stream) to send
// on `stream_id`. Nothing is actually sent until the next poll()/
// process_timeouts() call drains it -- matching this file's own "nothing
// happens off the caller's own call stack" invariant. Actual flow-control
// admission (both this stream's own send window and the connection-level
// one) is checked at DRAIN time, not here, since the available budget can
// change between queuing and draining (a MAX_DATA/MAX_STREAM_DATA frame
// might arrive first). A write larger than those windows, the congestion
// window or one datagram is sent in parts; see drain_pending_stream_writes.
pub fn (mut c QuicConn) write_stream(stream_id u64, data []u8, fin bool) ! {
	stream := c.streams.get(stream_id) or { return error('quic: unknown stream ${stream_id}') }
	if !stream.has_send() {
		return error('quic: stream ${stream_id} has no send side')
	}
	if stream.send.state == .data_sent || stream.send.state == .reset_sent
		|| stream.send.state == .reset_recvd || stream.send.state == .data_recvd {
		return error('quic: stream ${stream_id} send side already closed (state ${stream.send.state})')
	}
	// A stream can exist in c.streams without flow-control windows yet: RFC
	// 9000 §2.1 requires get_or_create to auto-create every LOWER-numbered
	// same-category stream when the peer references a higher one directly,
	// and only the explicitly-named frame.stream_id gets its windows
	// created at that point (handle_stream_frame/handle_reset_stream_frame).
	// Without this call, drain_pending_stream_writes' window lookup for
	// such a sibling would never succeed, and the write would be queued
	// forever with no error (found via /vreview -- see
	// test_write_stream_on_auto_created_sibling_stream_is_not_stuck).
	c.ensure_stream_windows(StreamId{
		value: stream_id
	})
	mut pending := c.pending_stream_write[stream_id] or { PendingStreamWrite{} }
	pending.data << data
	pending.fin = pending.fin || fin
	c.pending_stream_write[stream_id] = pending
}

fn (c &QuicConn) receiving_stopped(stream_id u64) bool {
	return stream_id in c.app_sent_frames.stopped_streams
}

// stop_sending abandons the receive side of a stream. Queue STOP_SENDING
// for the next poll and return discarded bytes to the connection window.
pub fn (mut c QuicConn) stop_sending(stream_id u64, error_code u64) ! {
	mut stream := c.streams.get(stream_id) or { return error('quic: unknown stream ${stream_id}') }
	if !stream.has_recv() { return error('quic: stream ${stream_id} has no receive side') }
	if c.receiving_stopped(stream_id) { return }
	if stream.recv.state in [.recv, .size_known] {
		c.app_sent_frames.pending_stop_sending[stream_id] = encode_stop_sending_frame(stream_id, error_code)!
	}
	c.app_sent_frames.stopped_streams[stream_id] = true
	stream.recv.reassembler = new_stream_reassembler()
	if w := c.stream_recv_windows[stream_id] {
		c.conn_bytes_read += w.received - w.read
		c.conn_recv_window.note_read(c.conn_bytes_read)
	}
}

// read_stream returns and consumes whatever new bytes have arrived on
// `stream_id` since the last read_stream() call (an empty slice if
// nothing new has arrived). Advances the stream's own read-side
// flow-control marker AND the connection-level one -- see
// should_advertise_more's own doc comment for why both must move together.
// Once FIN or RESET_STREAM establishes the final size, reads can still
// increase connection credit, but no longer trigger MAX_STREAM_DATA.
pub fn (mut c QuicConn) read_stream(stream_id u64) ![]u8 {
	mut stream := c.streams.get(stream_id) or { return error('quic: unknown stream ${stream_id}') }
	if !stream.has_recv() {
		return error('quic: stream ${stream_id} has no receive side')
	}
	// See write_stream's identical call for why this is needed even for an
	// already-existing stream (an auto-created sibling may have no windows
	// yet).
	c.ensure_stream_windows(StreamId{
		value: stream_id
	})
	if c.receiving_stopped(stream_id) { return []u8{} }
	data := stream.recv.reassembler.data().clone()
	if data.len == 0 {
		return data
	}
	new_base := stream.recv.reassembler.consumed_len()
	stream.recv.reassembler.discard(new_base)!
	if mut w := c.stream_recv_windows[stream_id] {
		w.note_read(new_base)
	}
	c.conn_bytes_read += u64(data.len)
	c.conn_recv_window.note_read(c.conn_bytes_read)
	return data
}

// free releases TLS resources when the caller is done using the connection.
// It is safe to call more than once. It does not send a CONNECTION_CLOSE frame.
pub fn (mut c QuicConn) free() {
	if c.resources_freed {
		return
	}
	c.resources_freed = true
	if mut h := c.handshake {
		h.free()
	}
	if mut sh := c.server_handshake {
		sh.free()
	}
}

// close requests a graceful, application-initiated shutdown. Like
// write_stream, nothing happens synchronously -- the CONNECTION_CLOSE
// frame is built and sent on the next poll()/process_timeouts() call. A
// no-op once already closing/draining/closed.
pub fn (mut c QuicConn) close(error_code u64, reason string) {
	if c.state == .closing || c.state == .draining || c.state == .closed {
		return
	}
	c.pending_close = PendingClose{
		error_code:           error_code
		reason:               reason
		is_application_error: true
	}
}

// dial starts a new client connection attempt: picks this endpoint's own
// connection IDs, derives Initial secrets, builds the ClientHello, and
// returns the connection object plus the first outgoing datagram (a padded
// Initial packet) the caller must send.
pub fn dial(params DialParams, now u64) !(&QuicConn, QuicDatagram) {
	original_dcid := rand.bytes(local_cid_len) or {
		return error('quic: failed to generate initial destination connection ID: ${err.msg()}')
	}
	scid := rand.bytes(local_cid_len) or {
		return error('quic: failed to generate source connection ID: ${err.msg()}')
	}
	client_random := rand.bytes(32) or {
		return error('quic: failed to generate ClientHello random: ${err.msg()}')
	}

	mut own_params := params.transport_parameters
	own_params.initial_source_connection_id = scid.clone()

	handshake, client_hello := Tls13ClientHandshake.start(ClientHandshakeParams{
		random:               client_random
		server_name:          params.server_name
		transport_parameters: own_params
		ca_bundle_pem:        params.ca_bundle_pem
		alpn_protocols:       params.alpn_protocols
	})!

	initial_secrets := derive_initial_secrets(original_dcid)!
	initial_keys_client := derive_packet_protection_keys(initial_secrets.client)!
	initial_keys_server := derive_packet_protection_keys(initial_secrets.server)!

	own_max_idle_timeout_ms := own_params.max_idle_timeout or { u64(0) }

	mut c := &QuicConn{
		role:                     .client
		state:                    .handshaking
		original_dcid:            original_dcid
		dcid:                     original_dcid.clone()
		scid:                     scid
		peer_scid:                []u8{}
		token:                    []u8{}
		handshake:                handshake
		handshake_completion:     new_handshake_completion_state()
		pn_spaces:                new_packet_number_spaces()
		initial_keys_client:      initial_keys_client
		initial_keys_server:      initial_keys_server
		initial_crypto:           new_crypto_stream_reassembler()
		handshake_crypto:         new_crypto_stream_reassembler()
		client_hello:             client_hello
		loss_detection:           new_quic_loss_detection_timer()
		congestion_control:       new_newreno_congestion_control()
		own_max_idle_timeout_ms:  own_max_idle_timeout_ms
		stateless_reset:          new_stateless_reset_tracker()
		connection_start:         now
		own_transport_parameters: own_params
		streams:                  new_quic_stream_set(.client)
		conn_send_window:         new_flow_control_window(0)
		conn_recv_window:         new_receive_window(own_params.initial_max_data or { u64(0) })
		local_max_streams_bidi:   own_params.initial_max_streams_bidi or { u64(0) }
		local_max_streams_uni:    own_params.initial_max_streams_uni or { u64(0) }
	}

	datagram := c.send_frames(.initial, [
		&SentFrame{
			bytes: encode_crypto_frame(0, client_hello)!
		},
	], now)!
	c.initial_crypto_send_offset = u64(client_hello.len)
	return c, datagram
}

// poll feeds one incoming UDP datagram (or none, to just drain queued
// outgoing data and check timers) and returns what happened. A protocol
// error while processing `incoming` closes the connection (transitions to
// .closing, queues a best-effort CONNECTION_CLOSE datagram, and reports a
// connection_closed event) rather than propagating as a Result error --
// callers see connection failures as ordinary events, matching how a
// caller-driven library is expected to behave, not as exceptions.
// Data beyond a known final size or a conflicting FIN or RESET_STREAM
// closes the connection with FINAL_SIZE_ERROR before consuming more credit.
// Exceeding either receive limit closes it with FLOW_CONTROL_ERROR and
// leaves both receive counters unchanged for the rejected frame.
pub fn (mut c QuicConn) poll(incoming ?[]u8, now u64) !PollResult {
	mut result := PollResult{}
	if c.state == .closed {
		return result
	}
	if data := incoming {
		if c.role == .server && c.state != .draining {
			c.amplification.note_received(u64(data.len))
		}
		c.process_datagram(data, now, mut result) or {
			code := if err.code() != 0 { u64(err.code()) } else { quic_error_protocol_violation }
			c.close_with_error(code, err.msg(), false, now, mut result)
		}
	}
	c.drain_pending_close(now, mut result)
	if c.state == .handshaking || c.state == .established {
		c.drain_outgoing(now, mut result)!
	}
	result.next_timeout = c.compute_next_timeout()
	return result
}

// drain_pending_close actions a close() call queued since the last poll()/
// process_timeouts() -- see close()'s own doc comment for why the actual
// send is deferred to here rather than happening synchronously. A no-op if
// no close is pending, or if this connection has already started closing/
// draining/closed by some other path in the meantime (e.g. a protocol
// violation detected while processing this same call's incoming data).
fn (mut c QuicConn) drain_pending_close(now u64, mut result PollResult) {
	pc := c.pending_close or { return }
	c.pending_close = none
	if c.state == .closing || c.state == .draining || c.state == .closed {
		return
	}
	c.close_with_error(pc.error_code, pc.reason, pc.is_application_error, now, mut result)
}

// process_timeouts is called when a previously-returned next_timeout
// deadline elapses with no new incoming data. Checks idle timeout first
// (a genuinely idle connection has nothing left to time-out into), then
// drives RFC 9002's loss-detection/PTO timer only if its current deadline
// has arrived. An earlier callback may have been superseded by an ACK.
pub fn (mut c QuicConn) process_timeouts(now u64) !PollResult {
	mut result := PollResult{}
	if c.state == .closed {
		return result
	}
	if deadline := c.idle_timeout_deadline() {
		if now >= deadline {
			return c.finish_timeout('idle timeout')
		}
	}
	if c.state == .closing || c.state == .draining {
		if deadline := c.closing_deadline {
			if now >= deadline {
				return c.finish_timeout('closing/draining period elapsed')
			}
		}
	}
	c.drain_pending_close(now, mut result)

	if c.state == .handshaking || c.state == .established {
		mut timeout_result := LossTimeoutResult{}
		if deadline, space, is_pto := c.loss_detection.next_timer(c.is_handshake_confirmed(),
			c.effective_max_ack_delay(), c.unvalidated_probe_space()) {
			if now >= deadline {
				timeout_result = c.loss_detection.fire_timer(now, space, is_pto)
			}
		}
		if timeout_result.pto_fired {
			c.send_pto_probe(timeout_result.pto_space, now, mut result) or {
				code := if err.code() != 0 {
					u64(err.code())
				} else {
					quic_error_protocol_violation
				}
				c.close_with_error(code, err.msg(), false, now, mut result)
			}
		} else if timeout_result.lost.len > 0 {
			c.congestion_control.on_packets_lost(timeout_result.lost, false, now)
			c.sent_frames(timeout_result.loss_space).on_lost(timeout_result.lost)
		}

		if c.state == .handshaking || c.state == .established {
			c.drain_outgoing(now, mut result)!
		}
	}
	result.next_timeout = c.compute_next_timeout()
	return result
}

// Both timeout paths close silently, before pending work can be sent.
fn (mut c QuicConn) finish_timeout(reason string) PollResult {
	c.state = .closed
	c.pending_close = none
	c.sent_close_payload = none
	c.closing_deadline = none
	return PollResult{
		events: [QuicEvent{
			kind:   .connection_closed
			reason: reason
		}]
	}
}

// -------------------------------------------------------------------------
// Incoming datagram processing
// -------------------------------------------------------------------------

fn (mut c QuicConn) process_datagram(datagram []u8, now u64, mut result PollResult) ! {
	if c.state == .draining {
		return
	}
	if c.role == .server && is_undersized_initial_datagram(datagram) {
		return
	}
	packets := split_coalesced_datagram(datagram) or { return }
	for p in packets {
		c.process_one_packet(p, now, mut result)!
	}
	// RFC 9000 §10.2.1: while closing, at most one CONNECTION_CLOSE
	// retransmission per received packet (note_packet_received_while_closing
	// itself enforces the rate limit). Checked AFTER normal processing above
	// (not instead of it) so a peer CONNECTION_CLOSE arriving here still
	// correctly flips c.state to .draining via handle_peer_connection_close
	// first -- in which case this check's own `c.state == .closing` test is
	// already false, correctly skipping the retransmit per §10.2.2's silence
	// requirement.
	if c.state == .closing && c.connection_close.note_packet_received_while_closing() {
		if frame := c.sent_close_payload {
			retransmit := c.build_best_effort_close_packet(frame, now) or { return }
			result.outgoing << retransmit
		}
	}
}

fn (mut c QuicConn) process_one_packet(p CoalescedPacket, now u64, mut result PollResult) ! {
	if p.form == .short {
		c.process_one_rtt_packet(p.bytes, now, mut result)!
		return
	}
	if p.bytes.len < 5 {
		return
	}
	version := (u32(p.bytes[1]) << 24) | (u32(p.bytes[2]) << 16) | (u32(p.bytes[3]) << 8) | u32(p.bytes[4])
	if version == 0 {
		if c.role == .client {
			c.process_version_negotiation(p.bytes)!
		}
		return
	}
	header, offset := parse_long_header(p.bytes) or { return }
	match header.typ {
		.retry {
			if c.role == .client {
				c.process_retry(p.bytes, now)!
			}
		}
		.initial {
			c.process_initial_or_handshake(.initial, p.bytes, header, offset, now, mut result)!
		}
		.handshake {
			c.process_initial_or_handshake(.handshake, p.bytes, header, offset, now, mut result)!
		}
		.zero_rtt {
			// v1 never offers 0-RTT and derives no keys to decrypt one --
			// nothing to do with it (RFC 9000 doesn't require a client to
			// react to an unexpected 0-RTT packet in any particular way).
		}
	}
}

fn (mut c QuicConn) process_version_negotiation(raw []u8) ! {
	vn := parse_version_negotiation(raw) or { return }
	handle_version_negotiation(vn, c.original_dcid, c.scid, c.processed_first_server_packet)!
}

fn (mut c QuicConn) process_retry(raw []u8, now u64) ! {
	accepted := verify_retry_integrity_tag(c.original_dcid, raw, c.processed_first_server_packet)!
	if !accepted {
		return
	}
	retry := parse_retry_packet(raw, c.original_dcid, c.scid)!

	c.retry_accepted = true
	c.processed_first_server_packet = true
	c.retry_scid = retry.scid.clone()
	c.dcid = retry.scid.clone()
	// Only the authenticated Initial fixes the server's connection ID.
	// The Retry SCID is transient and is checked separately via the transport parameters.
	c.token = retry.retry_token.clone()

	// RFC 9001 §5.2: Initial secrets change to key off the new DCID, and the
	// ClientHello is resent under the new keys. Its packet number keeps
	// counting: "A client MUST NOT reset the packet number for any packet
	// number space after processing a Retry packet" (RFC 9000 §17.2.5.3).
	new_secrets := derive_initial_secrets(c.dcid)!
	c.initial_keys_client = derive_packet_protection_keys(new_secrets.client)!
	c.initial_keys_server = derive_packet_protection_keys(new_secrets.server)!
	c.initial_received = ReceivedPacketSet{}
	// RFC 9002 §6.3: "Clients that receive a Retry packet reset congestion
	// control and loss recovery state, including resetting any pending
	// timers." Only Initial packets can have been sent before a Retry.
	c.loss_detection.discard_space(.initial, now)
	c.initial_sent_frames = SentFrames{}
	c.congestion_control = new_newreno_congestion_control()
	c.initial_crypto_send_offset = 0
	c.pending_initial_crypto = c.client_hello
}

fn (mut c QuicConn) process_initial_or_handshake(space QuicPacketNumberSpace, raw []u8, header QuicLongHeader, offset int, now u64, mut result PollResult) ! {
	// RFC 9001 §4.9: once this space's keys are discarded, packets received
	// in it MUST be discarded too -- the key material itself is NOT cleared
	// by discard_initial_keys/discard_handshake_keys (see their own doc
	// comments), so this check is the only thing preventing a stale,
	// replayed, or attacker-injected packet from still being decrypted and
	// processed after the RFC-required discard point.
	if (space == .initial && c.initial_keys_discarded)
		|| (space == .handshake && c.handshake_keys_discarded) {
		return
	}
	// RFC 9000 §7.2: a packet not addressed to this connection's own SCID
	// must be silently dropped. Initial keys are publicly derivable (RFC
	// 9001 §5.2, from the DCID alone), so without this check an off-path
	// attacker who observes the client's chosen DCID could forge a
	// well-encrypted Initial packet with an ARBITRARY destination CID and
	// have it accepted as if it were a legitimate reply, redirecting the
	// client's subsequent packets.
	// Before the first server flight the client only knows its chosen DCID.
	if header.dcid != c.scid
		&& !(c.role == .server && space == .initial && header.dcid == c.original_dcid) {
		return
	}
	// RFC 9000 §7.2 (verbatim): "Once a client has received a valid Initial
	// packet from the server, it MUST discard any subsequent packet it
	// receives on that connection with a different Source Connection ID."
	// Concretely exploitable for Initial packets specifically: Initial keys
	// are derived from the DCID alone (RFC 9001 §5.2), with no dependency
	// on the real server's identity, so an attacker who observes the
	// client's chosen DCID can forge a second, well-encrypted Initial
	// packet claiming an arbitrary source CID and have its frames (e.g.
	// injected CRYPTO data) processed as if from the already-established
	// peer. Checked here (before this connection's own peer_scid is ever
	// latched below) so it applies uniformly to both spaces, matching the
	// RFC's own unscoped "any subsequent packet... on that connection"
	// wording, even though Handshake-space forgery isn't practically
	// exploitable the same way (those keys derive from the real ECDHE
	// shared secret).
	if (c.role == .server || c.peer_scid.len != 0) && header.scid != c.peer_scid {
		return
	}
	// Deliberately an if/else STATEMENT with an explicit assignment in each
	// branch, not `keys := if ... { A } else { B }` -- that if-EXPRESSION
	// form, with an `or {}`-block branch value, hits a cgen bug where the
	// emitted `#line` directive glues onto the following line with no
	// newline, so the C preprocessor swallows the expression as trailing
	// directive tokens and gcc fails with "expected expression before '}'
	// token" (same `#line`-emission family as vlang/v#27495, filed
	// upstream as vlang/v#28163). Only reproduces under CI's exact
	// toolchain (gcc-linux/Windows), not local clang -- keep this shape
	// regardless, since the workaround is free and the bug can't be
	// worked around at the call site once it's an if-expression.
	mut keys := QuicPacketProtectionKeys{}
	if space == .initial {
		keys = if c.role == .server { c.initial_keys_client } else { c.initial_keys_server }
	} else {
		if c.role == .server {
			keys = c.handshake_keys_client or { return }
		} else {
			keys = c.handshake_keys_server or { return }
		}
	}
	mut packet := raw.clone()
	largest_pn := if space == .initial {
		c.pn_spaces.initial.largest_received
	} else {
		c.pn_spaces.handshake.largest_received
	}
	unprotected := unprotect_packet(mut packet, offset, .long, keys, largest_pn) or { return }
	// RFC 9000 §12.3: duplicates are discarded, after removing protection.
	already_received := if space == .initial {
		c.initial_received.contains(unprotected.packet_number)
	} else {
		c.handshake_received.contains(unprotected.packet_number)
	}
	if already_received {
		return
	}

	c.processed_first_server_packet = true
	// RFC 9000 §10.1: receiving and successfully processing ANY packet
	// restarts the idle timer, not just an ack-eliciting one -- see
	// idle_timeout.v's own doc comment.
	c.idle_timeout.note_packet_received(now)
	if c.role == .server && space == .handshake {
		c.amplification.mark_validated()
		if !c.initial_keys_discarded {
			c.discard_initial_keys(now)
		}
	}
	if c.role == .client && c.peer_scid.len == 0 {
		// RFC 9000 §7.2: upon first receiving a packet from the server, the
		// client MUST use its Source Connection ID as the Destination
		// Connection ID for subsequent packets. Done only after a
		// successfully authenticated packet -- never from a spoofed one.
		c.peer_scid = header.scid.clone()
		c.dcid = header.scid.clone()
	}

	frames := parse_frames(unprotected.payload)!
	// RFC 9000 §13.2.1: whether THIS packet is ack-eliciting is determined
	// by its frames, before any of them are dispatched (dispatch can itself
	// close/transition the connection, but the ack-eliciting-ness of the
	// packet that arrived is independent of that).
	mut ack_eliciting := false
	for frame in frames {
		if frame_is_ack_eliciting(frame) {
			ack_eliciting = true
			break
		}
	}

	if space == .initial {
		c.pn_spaces.initial.note_received(unprotected.packet_number)
		c.initial_received.insert(unprotected.packet_number)
		c.initial_ack_eliciting_pending = c.initial_ack_eliciting_pending || ack_eliciting
	} else {
		c.pn_spaces.handshake.note_received(unprotected.packet_number)
		c.handshake_received.insert(unprotected.packet_number)
		c.handshake_ack_eliciting_pending = c.handshake_ack_eliciting_pending || ack_eliciting
	}

	for frame in frames {
		c.dispatch_pre_confirm_frame(space, frame, now, mut result)!
	}
	if c.role == .server && c.state == .handshaking && c.is_handshake_confirmed() {
		c.on_handshake_confirmed(now, mut result)
		c.handshake_done_pending = true
	}
}

// note_one_rtt_processing_failed is called from EVERY failure point in
// process_one_rtt_packet below (header parse, header-protection removal,
// packet-number decode, key resolution, AEAD decrypt) -- RFC 9000
// §10.3.1's stateless-reset check MUST only run as a last-resort fallback
// AFTER normal processing has already failed, never as a first-choice
// interpretation, and any of these steps failing means normal processing
// genuinely failed. Checking on every failure point (rather than only the
// single "final" one) is harmless: is_stateless_reset is a cheap
// constant-time compare against 16 trailing bytes, and `raw` -- the
// ORIGINAL, unmutated datagram -- is what a real stateless reset's
// trailing bytes would appear in regardless of which step first noticed
// something was wrong.
fn (mut c QuicConn) note_one_rtt_processing_failed(raw []u8, now u64, mut result PollResult) {
	if c.state == .draining {
		return
	}
	// The token that matters is the one for the connection ID this endpoint
	// is currently sending to (RFC 9000 §10.3.1), which NEW_CONNECTION_ID
	// retirement can move away from the handshake's peer_scid.
	if c.stateless_reset.is_stateless_reset(c.dcid, raw) {
		c.enter_draining(now)
		result.events << QuicEvent{
			kind:   .connection_closed
			reason: 'stateless reset received'
		}
	}
}

fn (mut c QuicConn) process_one_rtt_packet(raw []u8, now u64, mut result PollResult) ! {
	// A server must not process 1-RTT packets before verifying the client's Finished.
	if c.role == .server && !c.is_handshake_confirmed() {
		return
	}
	mut read_keys := c.app_read_keys or {
		c.note_one_rtt_processing_failed(raw, now, mut result)
		return
	}

	dcid_len := c.scid.len
	short_header, offset := parse_short_header(raw, dcid_len) or {
		c.note_one_rtt_processing_failed(raw, now, mut result)
		return
	}
	// RFC 9000 §7.2: a packet not addressed to this connection's own SCID
	// must be silently dropped -- see process_initial_or_handshake's
	// identical check for the full rationale. Routed through
	// note_one_rtt_processing_failed (not a bare return) rather than
	// dropped outright: a genuine stateless reset (RFC 9000 §10.3) is
	// deliberately shaped like an ordinary short-header packet with
	// unpredictable bytes where a real DCID would be, so it will almost
	// always fail this exact check -- the stateless-reset comparison
	// (against the packet's own trailing bytes, independent of anything
	// parsed here) MUST still get a chance to run for a DCID mismatch, not
	// be short-circuited before it ever fires.
	if short_header.dcid != c.scid {
		c.note_one_rtt_processing_failed(raw, now, mut result)
		return
	}
	mut packet := raw.clone()
	// The header-protection key never changes across a key update within
	// one encryption level (RFC 9001 §6, see
	// derive_updated_packet_protection_keys' own doc comment) -- read it
	// once from current_keys regardless of which generation's AEAD keys
	// this packet's key phase bit (unknown until AFTER this call) will
	// turn out to need.
	hp_key := read_keys.current_keys.hp
	pn_length := unprotect_header(mut packet, offset, hp_key, .short) or {
		c.note_one_rtt_processing_failed(raw, now, mut result)
		return
	}
	if offset + pn_length > packet.len {
		c.note_one_rtt_processing_failed(raw, now, mut result)
		return
	}
	mut truncated := u64(0)
	for i in 0 .. pn_length {
		truncated = (truncated << 8) | u64(packet[offset + i])
	}
	full_pn := decode_packet_number(truncated, pn_length, c.pn_spaces.application_data.largest_received) or {
		c.note_one_rtt_processing_failed(raw, now, mut result)
		return
	}
	packet_phase := packet[0] & 0x04 != 0
	resolution := read_keys.resolve_read_keys(packet_phase, full_pn) or {
		c.note_one_rtt_processing_failed(raw, now, mut result)
		return
	}
	header := packet[..offset + pn_length].clone()
	// unsafe, not .clone(): mirrors unprotect_packet's own identical slice
	// in packet_protection.v -- read-only pass into decrypt_packet_payload,
	// no mutation of `packet` happens after this point.
	ciphertext := unsafe { packet[offset + pn_length..] }
	payload := decrypt_packet_payload(resolution.keys, full_pn, header, ciphertext) or {
		c.note_one_rtt_processing_failed(raw, now, mut result)
		return
	}
	// RFC 9000 §12.3: a duplicate is discarded, and only after removing
	// packet protection, so it neither restarts the idle timer nor counts
	// toward a key update.
	if c.app_received.contains(full_pn) {
		return
	}
	read_keys.note_successful_decrypt(resolution, full_pn)!
	// RFC 9001 §6.2: "Sending keys MUST be updated before sending an
	// acknowledgment for the packet that was received with updated keys."
	// Called here, before this same poll() call's drain_outgoing can send
	// anything (including the auto-ACK for the packet just processed).
	c.sync_write_keys_to_peer_update()!

	c.processed_first_server_packet = true
	// RFC 9000 §10.1: receiving and successfully processing ANY packet
	// restarts the idle timer, not just an ack-eliciting one -- see
	// idle_timeout.v's own doc comment.
	c.idle_timeout.note_packet_received(now)
	c.pn_spaces.application_data.note_received(full_pn)
	c.app_received.insert(full_pn)

	frames := parse_frames(payload)!
	// RFC 9000 §13.2.1: see frame_is_ack_eliciting's own doc comment and
	// process_initial_or_handshake's identical block for the full
	// rationale -- this packet must only ARM the auto-ACK if at least one
	// of its frames is ack-eliciting.
	for frame in frames {
		if frame_is_ack_eliciting(frame) {
			c.app_ack_eliciting_pending = true
			break
		}
	}
	for frame in frames {
		c.dispatch_one_rtt_frame(frame, now, mut result)!
	}
}

// sync_write_keys_to_peer_update advances this endpoint's OWN 1-RTT send
// keys to match however many key updates the peer has initiated so far
// (RFC 9001 §6.2): "If a packet is successfully processed using the next
// key and IV, then the peer has initiated a key update. The endpoint MUST
// update its send keys to the corresponding key phase in response... By
// acknowledging the packet that triggered the key update in a packet
// protected with the updated keys, the endpoint signals that the key
// update is complete." The read and write traffic-secret chains advance
// independently (§6.1; key_update.v's own doc comment says the same), so
// this steps app_write_secret/app_write_generation forward one generation
// at a time -- using the identical derive_updated_secret/
// derive_updated_packet_protection_keys primitives KeyUpdateState uses for
// the read side, since both chains use the same derivation, just seeded
// from a different starting secret. A no-op once caught up (the common
// case: every call after the first packet in a phase). This project's own
// scope note ("client-initiated key rotation deferred past v1") is about
// this endpoint choosing to START a new update on its own, which stays
// unimplemented -- RESPONDING to a peer's update is not optional and is
// exactly what this function does.
fn (mut c QuicConn) sync_write_keys_to_peer_update() ! {
	read_keys := c.app_read_keys or { return }
	target_generation := read_keys.generation()
	for c.app_write_generation < target_generation {
		current_write_keys := c.app_write_keys or {
			return error('quic: internal error: no 1-RTT write keys available to advance for key update')
		}

		next_secret := derive_updated_secret(c.app_write_secret)!
		next_keys := derive_updated_packet_protection_keys(next_secret, current_write_keys.hp)!
		c.app_write_secret = next_secret
		c.app_write_keys = next_keys
		c.app_write_generation++
	}
}

// -------------------------------------------------------------------------
// Frame dispatch
// -------------------------------------------------------------------------

// frame_is_ack_eliciting reports whether `frame` is one of the frame types
// RFC 9000 §13.2.1 requires be acknowledged: "all frames other than ACK,
// PADDING, and CONNECTION_CLOSE are ack-eliciting." This is distinct from
// (and NOT interchangeable with) the *_received bookkeeping used to
// build ACK RANGES -- every successfully-processed packet's number belongs
// in an ACK once one is sent, ack-eliciting or not, but whether a packet
// being non-ack-eliciting-only should by ITSELF trigger sending an ACK at
// all is a separate question: §13.2.1 is explicit that "an endpoint MUST
// NOT send a non-ack-eliciting packet in response to a non-ack-eliciting
// packet ... this avoids an infinite feedback loop of acknowledgments."
fn frame_is_ack_eliciting(frame QuicFrame) bool {
	return match frame {
		AckFrame, PaddingFrame, ConnectionCloseFrame { false }
		else { true }
	}
}

fn (mut c QuicConn) dispatch_pre_confirm_frame(space QuicPacketNumberSpace, frame QuicFrame, now u64, mut result PollResult) ! {
	match frame {
		PaddingFrame {}
		PingFrame {}
		AckFrame {
			c.handle_ack_frame(space, frame, now)
		}
		CryptoFrame {
			c.handle_crypto_frame(space, frame)!
		}
		ConnectionCloseFrame {
			c.handle_peer_connection_close(frame, now, mut result)
		}
		else {
			// STREAM/RESET_STREAM/MAX_DATA/HANDSHAKE_DONE/etc: none of
			// these are legal in the Initial or Handshake packet number
			// space (RFC 9000 §12.4, Table 3) -- a real MUST-violation,
			// not merely something this file doesn't act on yet (contrast
			// with dispatch_one_rtt_frame's own else arm below).
			return error('quic: frame type not legal in ${space} space (RFC 9000 §12.4 PROTOCOL_VIOLATION)')
		}
	}
}

fn (mut c QuicConn) dispatch_one_rtt_frame(frame QuicFrame, now u64, mut result PollResult) ! {
	match frame {
		PaddingFrame {}
		PingFrame {}
		AckFrame {
			c.handle_ack_frame(.application_data, frame, now)
		}
		ConnectionCloseFrame {
			c.handle_peer_connection_close(frame, now, mut result)
		}
		HandshakeDoneFrame {
			// RFC 9000 §19.20: "A HANDSHAKE_DONE frame can only be sent by
			// the server... A server MUST treat receipt of a
			// HANDSHAKE_DONE frame as a connection error of type
			// PROTOCOL_VIOLATION." Currently unreachable in real use (v1
			// only ever constructs clients, role is always .client) but
			// kept so this dispatch code needs no rework when server
			// support (Phase 13) lands -- see
			// test_handshake_done_rejected_when_role_is_server.
			if c.role == .server {
				return error('quic: PROTOCOL_VIOLATION: server received HANDSHAKE_DONE (RFC 9000 §19.20)')
			}
			c.handshake_completion.mark_handshake_done_received()
			if c.is_handshake_confirmed() {
				c.on_handshake_confirmed(now, mut result)
			}
		}
		CryptoFrame {
			// Post-handshake CRYPTO (NewSessionTicket, post-handshake
			// auth) is out of v1 scope -- Tls13ClientHandshake has no
			// handler for it. Legal on the wire, silently not acted upon.
		}
		StreamFrame {
			c.handle_stream_frame(frame, mut result)!
		}
		ResetStreamFrame {
			c.handle_reset_stream_frame(frame, mut result)!
		}
		StopSendingFrame {
			c.handle_stop_sending_frame(frame)
		}
		MaxDataFrame {
			c.conn_send_window.raise_limit(frame.maximum_data)
		}
		MaxStreamDataFrame {
			if mut w := c.stream_send_windows[frame.stream_id] {
				w.raise_limit(frame.maximum_stream_data)
			}
		}
		MaxStreamsFrame {
			if frame.direction == .bidirectional {
				if frame.maximum_streams > c.peer_max_streams_bidi {
					c.peer_max_streams_bidi = frame.maximum_streams
				}
			} else {
				if frame.maximum_streams > c.peer_max_streams_uni {
					c.peer_max_streams_uni = frame.maximum_streams
				}
			}
		}
		NewConnectionIdFrame {
			c.handle_new_connection_id_frame(frame)!
		}
		RetireConnectionIdFrame {
			// RFC 9000 §19.16: this endpoint never sends NEW_CONNECTION_ID,
			// so sequence 0 (the connection ID carried by this very packet)
			// is the only one it ever issued. Retiring anything greater is a
			// MUST-close; retiring the carrying packet's own DCID MAY be one,
			// and with no other connection ID left there is nothing to keep
			// using, so both close the connection.
			return error_with_code('quic: PROTOCOL_VIOLATION: peer retired connection ID sequence ${frame.sequence_number}, but this endpoint only issued sequence 0, the destination of this packet (RFC 9000 §19.16)',
				int(quic_error_protocol_violation))
		}
		PathChallengeFrame {
			// RFC 9000 §8.2.2: MUST echo the data in a PATH_RESPONSE.
			if c.pending_path_responses.len < max_pending_path_responses {
				c.pending_path_responses << frame.data.clone()
			}
		}
		PathResponseFrame {
			// This endpoint never sends PATH_CHALLENGE, so any PATH_RESPONSE
			// is unsolicited; RFC 9000 §19.18 allows (MAY) a
			// PROTOCOL_VIOLATION but ignoring it is also correct.
		}
		NewTokenFrame {
			// RFC 9000 §19.7: "Servers MUST treat receipt of a NEW_TOKEN
			// frame as a connection error of type PROTOCOL_VIOLATION." A
			// client may keep the token for a future connection (§8.1.3);
			// this one has no token cache, so it is accepted and ignored.
			if c.role == .server {
				return error_with_code('quic: PROTOCOL_VIOLATION: server received NEW_TOKEN (RFC 9000 §19.7)',
					int(quic_error_protocol_violation))
			}
		}
		else {
			// DATA_BLOCKED/STREAM_DATA_BLOCKED/STREAMS_BLOCKED: purely
			// informational hints (RFC 9000 §19.12-§19.14 impose no MUST
			// response) -- legal on the wire, accepted, not acted upon.
		}
	}
}

// note_peer_stream_discovered queues a peer_stream_opened event the first
// time this connection ever observes `stream_id` NAMED DIRECTLY by an
// incoming frame -- but only when `stream_id` is genuinely in a
// peer-initiated ID category (StreamId.is_locally_initiated == false).
// This distinction is load-bearing, not defensive: get_or_create's fast
// path (`if existing := s.streams[raw_id] { return existing }`) returns
// early for ANY already-known ID without re-checking who initiated it, so
// a peer's reply on a stream THIS endpoint opened via open_stream() -- an
// entirely ordinary bidi-stream exchange -- reaches this function too;
// without the category check it would be wrongly reported as a
// peer-opened stream every time a first reply arrives on our own stream.
//
// Deliberately NOT keyed on "was `stream_id` newly inserted into
// c.streams" either: get_or_create's RFC 9000 §2.1 sibling-auto-creation
// would otherwise let an out-of-order arrival (ordinary over UDP) silently
// pre-create a lower-numbered peer stream's entry as an empty filler, and
// that stream's own later, explicitly-addressed frame would then hit the
// fast already-exists path and never be announced at all.
//
// Idempotent past the first call for a given ID (a stream can be named by
// many frames over its lifetime).
fn (mut c QuicConn) note_peer_stream_discovered(stream_id u64, mut result PollResult) {
	id := StreamId{
		value: stream_id
	}
	if id.is_locally_initiated(c.role) {
		return
	}
	if stream_id !in c.announced_peer_streams {
		c.announced_peer_streams[stream_id] = true
		result.events << QuicEvent{
			kind:      .peer_stream_opened
			stream_id: stream_id
		}
	}
}

// StreamRecvTerminalState is a simplified view of RecvStreamState (stream.v)
// for callers that only care whether a stream's receive side has reached a
// terminal condition, not the full 6-state machine -- collapses recv into
// open, and both size_known/data_recvd (a FIN has been observed, whether or
// not every byte has actually arrived yet) into fin_received, since for a
// caller checking "did this critical stream close" (RFC 9114 §4.2/§6.2.1),
// the FIN itself is what matters, not full byte-level completion.
pub enum StreamRecvTerminalState {
	open
	fin_received
	reset_received
}

// StreamRecvStatus is stream_recv_status's return shape.
pub struct StreamRecvStatus {
pub:
	state       StreamRecvTerminalState
	reset_error ?u64 // set only when state == .reset_received
}

// stream_recv_status reports `stream_id`'s current receive-side terminal
// status, or none if the ID is unknown to this connection (never seen in
// any frame, and never locally opened) or has no receive side at all (a
// locally-initiated unidirectional stream). reset_recvd/reset_read always
// win over size_known/data_recvd if both have occurred (RFC 9000 §3.2
// permits a RESET_STREAM after all data was already received, and
// mark_reset_recvd applies unconditionally in that case -- see its own doc
// comment), so checking reset first below matches the underlying state
// machine's own precedence, not just this function's own guess at it.
pub fn (c &QuicConn) stream_recv_status(stream_id u64) ?StreamRecvStatus {
	stream := c.streams.get(stream_id) or { return none }
	if !stream.has_recv() {
		return none
	}
	match stream.recv.state {
		.reset_recvd, .reset_read {
			return StreamRecvStatus{
				state:       .reset_received
				reset_error: stream.recv.error_code
			}
		}
		.size_known, .data_recvd, .data_read {
			return StreamRecvStatus{
				state: .fin_received
			}
		}
		.recv {
			return StreamRecvStatus{
				state: .open
			}
		}
	}
}

// Check final sizes before charging either receive window. After a reset
// the receive half ignores reordered data, so reassembly cannot check it.
fn (mut c QuicConn) account_stream_offset(id u64, end u64, final bool, known_size ?u64, stopped bool) ! {
	mut window := c.stream_recv_windows[id] or {
		panic('unreachable: ensure_stream_windows just created it')
	}
	if size := known_size {
		if end > size {
			return error_with_code('quic: FINAL_SIZE_ERROR: stream ${id} offset ${end} exceeds final size ${size}',
				int(quic_error_final_size))
		}
	}
	// The highest received offset includes any earlier FIN or RESET_STREAM.
	if final && end < window.received {
		return error_with_code('quic: FINAL_SIZE_ERROR: stream ${id} final size ${end} is below received offset ${window.received}',
			int(quic_error_final_size))
	}
	if end <= window.received {
		return
	}
	window.check_received(end)!
	delta := end - window.received
	c.conn_recv_window.note_received(c.conn_recv_window.received + delta)!
	window.received = end
	if stopped {
		// Charge late data and RESET_STREAM final size, then immediately
		// release connection credit without extending this stream's limit.
		c.conn_bytes_read += delta
		c.conn_recv_window.note_read(c.conn_bytes_read)
	}
}

fn (mut c QuicConn) handle_stream_frame(frame StreamFrame, mut result PollResult) ! {
	id := StreamId{
		value: frame.stream_id
	}
	max_streams := if id.direction() == .unidirectional {
		c.local_max_streams_uni
	} else {
		c.local_max_streams_bidi
	}
	mut stream := c.streams.get_or_create(frame.stream_id, max_streams)!
	c.note_peer_stream_discovered(frame.stream_id, mut result)
	if !stream.has_recv() {
		return error('quic: STREAM_STATE_ERROR: received STREAM frame for send-only stream ${frame.stream_id}')
	}
	c.ensure_stream_windows(id)

	frame_end := frame.offset + u64(frame.data.len)
	stopped := c.receiving_stopped(frame.stream_id)
	c.account_stream_offset(frame.stream_id, frame_end, frame.fin, stream.recv.final_size, stopped)!
	if !stopped { stream.recv.note_data(frame.offset, frame.data)! }
	if frame.fin {
		stream.recv.note_size_known(frame_end)!
	}
}

fn (mut c QuicConn) handle_reset_stream_frame(frame ResetStreamFrame, mut result PollResult) ! {
	id := StreamId{
		value: frame.stream_id
	}
	max_streams := if id.direction() == .unidirectional {
		c.local_max_streams_uni
	} else {
		c.local_max_streams_bidi
	}
	mut stream := c.streams.get_or_create(frame.stream_id, max_streams)!
	c.note_peer_stream_discovered(frame.stream_id, mut result)
	if !stream.has_recv() {
		return error('quic: STREAM_STATE_ERROR: received RESET_STREAM for send-only stream ${frame.stream_id}')
	}
	c.ensure_stream_windows(id)

	c.account_stream_offset(frame.stream_id, frame.final_size, true, stream.recv.final_size, c.receiving_stopped(frame.stream_id))!
	stream.recv.mark_reset_recvd(frame.error_code, frame.final_size)!
}

// handle_stop_sending_frame reacts to a peer's STOP_SENDING (RFC 9000
// §19.16) by immediately resetting our own send side with the SAME error
// code, per §3.5's SHOULD -- queued for the next drain_outgoing() call to
// actually send the RESET_STREAM, matching write_stream's own deferred-send
// pattern. Silently ignored for an unknown stream (nothing to stop) or one
// whose send side is already closed (mark_reset_sent is itself a safe
// no-op there, but there is also nothing new to queue).
fn (mut c QuicConn) handle_stop_sending_frame(frame StopSendingFrame) {
	mut stream := c.streams.get(frame.stream_id) or { return }
	if !stream.has_send() {
		return
	}
	if stream.send.state == .data_recvd || stream.send.state == .reset_recvd
		|| stream.send.state == .reset_sent {
		return
	}
	// A partially drained write must stop at the final size reported by RESET_STREAM.
	c.pending_stream_write.delete(frame.stream_id)
	stream.send.mark_reset_sent(frame.error_code)
	c.pending_stream_reset[frame.stream_id] = frame.error_code
}

fn (mut c QuicConn) handle_ack_frame(space QuicPacketNumberSpace, frame AckFrame, now u64) {
	handshake_confirmed := c.is_handshake_confirmed()
	max_ack_delay := c.effective_max_ack_delay()
	// on_ack_received's own doc comment: "ack_delay_exponent is the PEER's
	// own ack_delay_exponent transport parameter" -- this ACK frame's raw
	// ack_delay field was encoded by the peer using ITS advertised value
	// (RFC 9000 §18.2), not ours, and not the RFC's own default-if-absent
	// value unconditionally.
	peer_ack_delay_exponent := c.peer_transport_parameters().ack_delay_exponent or {
		default_ack_delay_exponent
	}

	// Checked before on_ack_received, which drops the packets it acknowledges,
	// so this ACK's own pto_count decision already sees the validation.
	if space == .handshake && !c.handshake_ack_received {
		c.handshake_ack_received = c.loss_detection.acks_a_sent_packet(.handshake, frame)
	}
	result := c.loss_detection.on_ack_received(space, frame, peer_ack_delay_exponent, max_ack_delay, handshake_confirmed, c.unvalidated_probe_space(), now)
	// RFC 9000 §13.2.4: "When a packet containing an ACK frame is
	// acknowledged, the receiver can stop acknowledging packets less than or
	// equal to the Largest Acknowledged field in the sent ACK frame."
	mut acked_ack := false
	mut forget_through := u64(0)
	for info in result.newly_acked {
		if largest := info.largest_acked_in_ack {
			if !acked_ack || largest > forget_through {
				forget_through = largest
			}
			acked_ack = true
		}
	}
	if acked_ack {
		c.received_set(space).forget_through(forget_through)
	}
	c.congestion_control.on_packets_acked(result.newly_acked)
	if space == .application_data {
		c.forget_acked_retirements(result.newly_acked)
	}
	c.sent_frames(space).on_acked(result.newly_acked)
	if result.lost.len > 0 {
		c.congestion_control.on_packets_lost(result.lost, result.persistent_congestion, now)
		c.sent_frames(space).on_lost(result.lost)
	}
	if counts := frame.ecn_counts {
		c.ecn.note_ack_ecn_counts(counts)
	}
}

fn (mut c QuicConn) handle_crypto_frame(space QuicPacketNumberSpace, frame CryptoFrame) ! {
	if space == .initial {
		c.initial_crypto.add(frame.offset, frame.data)!
		c.pump_handshake_messages(.initial)!
	} else {
		c.handshake_crypto.add(frame.offset, frame.data)!
		c.pump_handshake_messages(.handshake)!
	}
}

fn (mut c QuicConn) handle_peer_connection_close(frame ConnectionCloseFrame, now u64, mut result PollResult) {
	c.enter_draining(now)
	result.events << QuicEvent{
		kind:       .connection_closed
		error_code: frame.error_code
		reason:     frame.reason
	}
}

// -------------------------------------------------------------------------
// TLS handshake message pump
// -------------------------------------------------------------------------

fn (mut c QuicConn) pump_handshake_messages(space QuicPacketNumberSpace) ! {
	data := if space == .initial { c.initial_crypto.data() } else { c.handshake_crypto.data() }
	mut cursor := if space == .initial {
		c.initial_crypto_consumed
	} else {
		c.handshake_crypto_consumed
	}
	for cursor < u64(data.len) {
		remaining := data[cursor..]
		if remaining.len < 4 {
			break
		}
		length := int((u32(remaining[1]) << 16) | (u32(remaining[2]) << 8) | u32(remaining[3]))
		total := 4 + length
		if remaining.len < total {
			break
		}
		msg, n := parse_handshake_message(remaining)!
		framed := remaining[..n].clone()
		if c.role == .server {
			c.dispatch_server_handshake_message(space, msg, framed)!
		} else {
			c.dispatch_handshake_message(msg, framed)!
		}
		cursor += u64(n)
	}
	if space == .initial {
		c.initial_crypto_consumed = cursor
	} else {
		c.handshake_crypto_consumed = cursor
	}
}

fn (mut c QuicConn) dispatch_handshake_message(msg HandshakeMessage, framed []u8) ! {
	mut hs := c.client_handshake()
	state := hs.state()
	match state {
		.wait_server_hello {
			reply := hs.process_server_hello_or_retry(msg, framed)!
			match reply {
				ClientHelloRetry {
					c.pending_initial_crypto = reply.client_hello
				}
				HandshakeSecrets {
					c.handshake_keys_client = derive_packet_protection_keys(reply.client_secret)!
					c.handshake_keys_server = derive_packet_protection_keys(reply.server_secret)!
				}
			}
		}
		.wait_encrypted_extensions {
			hs.process_encrypted_extensions(msg, framed, c.peer_scid, c.original_dcid, c.retry_scid)!
			peer_params := c.peer_transport_parameters()
			c.conn_send_window.raise_limit(peer_params.initial_max_data or { u64(0) })
			c.peer_max_streams_bidi = peer_params.initial_max_streams_bidi or { u64(0) }
			c.peer_max_streams_uni = peer_params.initial_max_streams_uni or { u64(0) }
			if token := peer_params.stateless_reset_token {
				c.stateless_reset.record_token(c.peer_scid, token)!
			}
		}
		.wait_certificate {
			hs.process_certificate_or_request(msg, framed)!
		}
		.wait_certificate_verify {
			hs.process_certificate_verify(msg, framed)!
		}
		.wait_finished {
			client_finished, app_secrets := hs.process_finished(msg, framed)!
			c.app_write_keys = derive_packet_protection_keys(app_secrets.client_secret)!
			c.app_write_secret = app_secrets.client_secret.clone()
			c.app_write_generation = 0
			c.app_read_keys = new_key_update_state(app_secrets.server_secret)!
			c.handshake_completion.mark_peer_finished_verified()
			c.pending_handshake_crypto = client_finished
		}
		.connected {
			return error('quic: unexpected handshake message after the handshake completed')
		}
	}
}

fn (mut c QuicConn) on_handshake_confirmed(now u64, mut result PollResult) {
	c.state = .established
	result.events << QuicEvent{
		kind: .handshake_confirmed
	}
	if !c.handshake_keys_discarded {
		c.discard_handshake_keys(now)
	}
}

// -------------------------------------------------------------------------
// Key discard (RFC 9001 §4.9)
// -------------------------------------------------------------------------

// discard_initial_keys implements RFC 9001 §4.9.1. Packets still outstanding
// in the space stop counting toward bytes in flight (RFC 9002 §6.4: "The
// sender MUST discard all recovery state associated with those packets and
// MUST remove them from the count of bytes in flight").
fn (mut c QuicConn) discard_initial_keys(now u64) {
	c.initial_keys_discarded = true
	c.pn_spaces.initial = PacketNumberSpaceState{}
	c.congestion_control.discard_packets(c.loss_detection.discard_space(.initial, now))
	c.initial_received = ReceivedPacketSet{}
	c.initial_ack_eliciting_pending = false
	c.pending_initial_crypto = none
	c.initial_crypto_send_offset = 0
	c.initial_sent_frames = SentFrames{}
}

// discard_handshake_keys implements RFC 9001 §4.9.2, with the same RFC 9002
// §6.4 accounting as discard_initial_keys above.
fn (mut c QuicConn) discard_handshake_keys(now u64) {
	c.handshake_keys_discarded = true
	c.pn_spaces.handshake = PacketNumberSpaceState{}
	c.congestion_control.discard_packets(c.loss_detection.discard_space(.handshake, now))
	c.handshake_received = ReceivedPacketSet{}
	c.handshake_ack_eliciting_pending = false
	c.pending_handshake_crypto = none
	c.handshake_sent_frames = SentFrames{}
}

// -------------------------------------------------------------------------
// Outgoing packet construction
// -------------------------------------------------------------------------

fn (mut c QuicConn) drain_outgoing(now u64, mut result PollResult) ! {
	c.drain_lost_frames(.initial, now, mut result)!
	if data := c.pending_initial_crypto {
		frame := encode_crypto_frame(c.initial_crypto_send_offset, data)!
		if !c.can_send_datagram(.initial, frame.len) {
			return
		}
		result.outgoing << c.send_frames(.initial, [
			&SentFrame{
				bytes: frame
			},
		], now)!
		c.initial_crypto_send_offset += u64(data.len)
		c.pending_initial_crypto = none
	}
	// RFC 9000 §13.2.1: gated on *_ack_eliciting_pending, not just
	// *_received being non-empty -- see frame_is_ack_eliciting's own doc
	// comment. A packet whose only frames were ACK/PADDING/CONNECTION_CLOSE
	// must not itself trigger sending this ACK-only (non-ack-eliciting)
	// reply; its packet number stays in *_received to be included once an
	// ack-eliciting packet DOES trigger one. Sending an ACK does not empty
	// *_received: see handle_ack_frame.
	if !c.initial_keys_discarded && !c.initial_received.is_empty()
		&& c.initial_ack_eliciting_pending {
		ack_frame := c.build_ack_frame_for(.initial)!
		if !c.can_send_datagram(.initial, ack_frame.len) {
			return
		}
		datagram := c.build_initial_packet(ack_frame, false, now)!
		c.note_ack_sent(.initial)
		result.outgoing << datagram
		c.initial_ack_eliciting_pending = false
	}

	c.drain_lost_frames(.handshake, now, mut result)!
	if data := c.pending_handshake_crypto {
		mut offset := 0
		for offset < data.len {
			end := if data.len - offset > max_crypto_frame_data {
				offset + max_crypto_frame_data
			} else {
				data.len
			}
			// Read-only view: encode_crypto_frame does not retain `chunk`.
			chunk := unsafe { data[offset..end] }
			crypto_frame := encode_crypto_frame(c.handshake_crypto_send_offset, chunk)!
			if !c.can_send_datagram(.handshake, crypto_frame.len) {
				return
			}
			c.handshake_crypto_send_offset += u64(chunk.len)
			offset = end
			// Keep the queued remainder in step with what was actually
			// sent: a failed send must leave the unsent bytes queued at
			// their original offset.
			if offset == data.len {
				c.pending_handshake_crypto = none
			} else {
				c.pending_handshake_crypto = unsafe { data[offset..] }
			}
			result.outgoing << c.send_frames(.handshake, [
				&SentFrame{
					bytes: crypto_frame
				},
			], now)!
		}
		c.handshake_completion.mark_own_finished_sent()
	}
	if hs_keys := c.own_handshake_keys() {
		_ := hs_keys
		if !c.handshake_keys_discarded && !c.handshake_received.is_empty()
			&& c.handshake_ack_eliciting_pending {
			ack_frame := c.build_ack_frame_for(.handshake)!
			if !c.can_send_datagram(.handshake, ack_frame.len) {
				return
			}
			datagram := c.build_handshake_packet(ack_frame, false, now)!
			c.note_ack_sent(.handshake)
			result.outgoing << datagram
			c.handshake_ack_eliciting_pending = false
		}
	}

	if _ := c.app_write_keys {
		if c.role == .server && !c.is_handshake_confirmed() {
			return
		}
		if c.handshake_done_pending {
			result.outgoing << c.send_frames(.application_data, [
				&SentFrame{
					bytes: encode_handshake_done_frame()!
				},
			], now)!
			c.handshake_done_pending = false
		}
		if !c.app_received.is_empty() && c.app_ack_eliciting_pending {
			ack_frame := c.build_ack_frame_for(.application_data)!
			datagram := c.build_one_rtt_packet(ack_frame, false, now)!
			c.note_ack_sent(.application_data)
			result.outgoing << datagram
			c.app_ack_eliciting_pending = false
		}
		c.drain_lost_frames(.application_data, now, mut result)!
		c.drain_pending_cid_and_path_frames(now, mut result)!
		c.drain_pending_stream_writes(now, mut result)!
		c.drain_pending_stream_resets(now, mut result)!
		for id, frame in c.app_sent_frames.pending_stop_sending {
			if !c.one_rtt_packet_fits(frame.len) { continue }
			result.outgoing << c.send_frames(.application_data, [&SentFrame{ bytes: frame }], now)!
			c.app_sent_frames.pending_stop_sending.delete(id)
		}
		c.drain_pending_streams_blocked(now, mut result)!
		c.drain_flow_control_raises(now, mut result)!
	}
}

// drain_pending_stream_writes sends what write_stream() has queued, one STREAM
// frame per packet, as far as this stream's send window, the connection's
// and the congestion window allow. Each chunk fits a datagram of
// max_datagram_size (RFC 9000 §14.2: without path MTU discovery, no larger
// datagrams); what does not fit stays queued for a later drain, FIN with it.
fn (mut c QuicConn) drain_pending_stream_writes(now u64, mut result PollResult) ! {
	for stream_id, _ in c.pending_stream_write {
		mut pending := c.pending_stream_write[stream_id] or { continue }
		mut send_window := c.stream_send_windows[stream_id] or { continue }
		mut stream := c.streams.get(stream_id) or { continue }
		for {
			remaining := pending.data.len - pending.sent
			if remaining == 0 && !pending.fin {
				c.pending_stream_write.delete(stream_id)
				break
			}
			offset := stream.send.offset
			mut chunk_len := u64(remaining)
			if send_window.available() < chunk_len {
				chunk_len = send_window.available()
			}
			if c.conn_send_window.available() < chunk_len {
				chunk_len = c.conn_send_window.available()
			}
			room := u64(c.stream_chunk_room(stream_id, offset)!)
			if room < chunk_len {
				chunk_len = room
			}
			if remaining > 0 && chunk_len == 0 {
				break
			}
			chunk_fin := pending.fin && chunk_len == u64(remaining)
			end := pending.sent + int(chunk_len)
			stream_frame := encode_stream_frame(stream_id, offset, pending.data[pending.sent..end],
				chunk_fin, true)!
			if !c.one_rtt_packet_fits(stream_frame.len) {
				break
			}
			result.outgoing << c.send_frames(.application_data, [
				&SentFrame{
					bytes: stream_frame
					kind:  .stream
					id:    stream_id
				},
			], now)!
			send_window.consume(chunk_len)!
			c.conn_send_window.consume(chunk_len)!
			stream.send.mark_data_queued()
			stream.send.offset = offset + chunk_len
			pending.sent = end
			if chunk_fin {
				stream.send.mark_fin_sent(stream.send.offset)
				c.pending_stream_write.delete(stream_id)
				break
			}
		}
		if stream_id in c.pending_stream_write {
			c.pending_stream_write[stream_id] = pending
		}
	}
}

// stream_chunk_room leaves room to retransmit the same encoded frame after
// switching to a longer destination ID. A zero-length ID cannot be replaced.
// The two-byte length covers any chunk under 16384 bytes.
fn (c &QuicConn) stream_chunk_room(stream_id u64, offset u64) !int {
	frame_overhead := 1 + varint_len(stream_id)! + varint_len(offset)! + 2
	cid_growth := if c.dcid.len == 0 { 0 } else { quic_v1_max_cid_len - c.dcid.len }
	return int(max_datagram_size) - c.one_rtt_datagram_bound(0) - cid_growth - frame_overhead
}

// one_rtt_datagram_bound is the largest datagram build_one_rtt_packet makes
// for a payload of `payload_len` bytes: the first byte, this connection's
// destination connection ID, the longest packet number, the payload and the
// AEAD tag. The padding of a payload too short to protect fits within the
// packet number bytes the bound already counts.
fn (c &QuicConn) one_rtt_datagram_bound(payload_len int) int {
	return 1 + c.dcid.len + pn_max_length + payload_len + aead_tag_len
}

// one_rtt_packet_fits reports whether an ack-eliciting 1-RTT packet carrying
// `payload_len` bytes of frames may be sent now; see congestion_window_allows.
fn (c &QuicConn) one_rtt_packet_fits(payload_len int) bool {
	return c.congestion_window_allows(c.one_rtt_datagram_bound(payload_len))
}

// congestion_window_allows reports whether an ack-eliciting packet of
// `datagram_len` bytes may be sent now. RFC 9002 §7: "An endpoint MUST NOT
// send a packet if it would cause bytes_in_flight ... to be larger than the
// congestion window, unless the packet is sent on a PTO timer expiration".
// PTO probes therefore do not ask; packets that carry only ACK frames are not
// in flight and do not ask either.
fn (c &QuicConn) congestion_window_allows(datagram_len int) bool {
	return c.congestion_control.bytes_in_flight + u64(datagram_len) <= c.congestion_control.congestion_window
}

// drain_pending_stream_resets sends a RESET_STREAM for every stream
// handle_stop_sending_frame queued (peer-requested) -- an application-
// initiated reset would go through the same queue once a public
// reset_stream() API exists (not yet added; out of Phase 9b's stated scope,
// which names open_stream/write_stream/read_stream/close specifically). A
// reset the congestion window has no room for stays queued.
fn (mut c QuicConn) drain_pending_stream_resets(now u64, mut result PollResult) ! {
	for stream_id, error_code in c.pending_stream_reset {
		stream := c.streams.get(stream_id) or { continue }
		reset_frame := encode_reset_stream_frame(stream_id, error_code, stream.send.offset)!
		if !c.one_rtt_packet_fits(reset_frame.len) {
			continue
		}
		result.outgoing << c.send_frames(.application_data, [
			&SentFrame{
				bytes: reset_frame
			},
		], now)!
		c.pending_stream_reset.delete(stream_id)
	}
}

// handle_new_connection_id_frame applies RFC 9000 §5.1 and §19.15 to a
// NEW_CONNECTION_ID frame from the peer: it records the new connection ID,
// retires every connection ID below an increased Retire Prior To (switching
// `dcid` when the one in use is retired), retires a connection ID that
// arrives already below the retirement point, and enforces this endpoint's
// active_connection_id_limit and the limit on retirements not yet
// acknowledged (queue_retirement).
fn (mut c QuicConn) handle_new_connection_id_frame(f NewConnectionIdFrame) ! {
	// RFC 9000 §19.15: "An endpoint that is sending packets with a
	// zero-length Destination Connection ID MUST treat receipt of a
	// NEW_CONNECTION_ID frame as a connection error of type
	// PROTOCOL_VIOLATION."
	if c.dcid.len == 0 {
		return error_with_code('quic: PROTOCOL_VIOLATION: NEW_CONNECTION_ID received while using a zero-length destination connection ID (RFC 9000 §19.15)',
			int(quic_error_protocol_violation))
	}
	c.track_current_dcid()
	// RFC 9000 §19.15: a sequence number already below Retire Prior To is
	// retired straight away and never added to the peer's connection IDs.
	// queue_retirement bounds how many such retirements wait for an
	// acknowledgment, which a full congestion window can hold back.
	if f.sequence_number < c.largest_retire_prior_to {
		c.queue_retirement(f.sequence_number)!
		return
	}
	// A repeat of a known sequence, connection ID and token adds nothing, but
	// its Retire Prior To is still applied below: only a value that does not
	// increase the retirement point is ignored (RFC 9000 §19.15).
	mut already_known := false
	if existing := c.peer_cids[f.sequence_number] {
		if existing.cid != f.connection_id
			|| (existing.token.len != 0 && existing.token != f.stateless_reset_token) {
			return error_with_code('quic: PROTOCOL_VIOLATION: NEW_CONNECTION_ID reuses sequence number ${f.sequence_number} for a different connection ID or token (RFC 9000 §19.15)',
				int(quic_error_protocol_violation))
		}
		already_known = true
	}
	if !already_known {
		for seq, known in c.peer_cids {
			if known.cid == f.connection_id {
				return error_with_code('quic: PROTOCOL_VIOLATION: NEW_CONNECTION_ID repeats the connection ID of sequence ${seq} under sequence ${f.sequence_number} (RFC 9000 §19.15)',
					int(quic_error_protocol_violation))
			}
			// RFC 9000 §10.3: "An endpoint MUST NOT reuse a stateless reset
			// token within a connection." A token already known under a
			// different sequence is a PROTOCOL_VIOLATION, same as a reused
			// connection ID above.
			if known.token.len > 0 && known.token == f.stateless_reset_token {
				return error_with_code('quic: PROTOCOL_VIOLATION: NEW_CONNECTION_ID reuses the stateless reset token of sequence ${seq} under sequence ${f.sequence_number} (RFC 9000 §10.3)',
					int(quic_error_protocol_violation))
			}
		}
	}
	// RFC 9000 §19.15: retire everything below an increased Retire Prior To
	// BEFORE adding the new connection ID.
	if f.retire_prior_to > c.largest_retire_prior_to {
		c.largest_retire_prior_to = f.retire_prior_to
		mut retired := []u64{}
		for seq, _ in c.peer_cids {
			if seq < f.retire_prior_to {
				retired << seq
			}
		}
		retired.sort()
		for seq in retired {
			c.peer_cids.delete(seq)
			c.queue_retirement(seq)!
		}
	}
	if !already_known {
		c.peer_cids[f.sequence_number] = PeerConnectionId{
			cid:   f.connection_id.clone()
			token: f.stateless_reset_token.clone()
		}
	}
	// RFC 9000 §5.1.1: the connection ID in use counts toward the limit.
	limit := c.own_transport_parameters.active_connection_id_limit or {
		min_active_connection_id_limit
	}
	if u64(c.peer_cids.len) > limit {
		return error_with_code("quic: CONNECTION_ID_LIMIT_ERROR: peer has ${c.peer_cids.len} active connection IDs, above this endpoint's limit of ${limit} (RFC 9000 §5.1.1)",
			int(quic_error_connection_id_limit))
	}
	if c.dcid_sequence < c.largest_retire_prior_to {
		c.switch_to_lowest_peer_cid()!
	}
}

// queue_retirement queues a RETIRE_CONNECTION_ID frame for sequence number
// `seq`, unless one is already retiring and not yet acknowledged. RFC 9000
// §5.1.2: "An endpoint SHOULD limit the number of connection IDs it has
// retired locally for which RETIRE_CONNECTION_ID frames have not yet been
// acknowledged" and allow "at least twice the value of the
// active_connection_id_limit"; beyond that limit it "MAY choose to treat"
// them "as a connection error of type CONNECTION_ID_LIMIT_ERROR". This
// endpoint does, at twice the limit it advertised.
fn (mut c QuicConn) queue_retirement(seq u64) ! {
	if seq in c.retiring {
		return
	}
	limit := 2 * (c.own_transport_parameters.active_connection_id_limit or {
		min_active_connection_id_limit
	})
	if u64(c.retiring.len) >= limit {
		return error_with_code('quic: CONNECTION_ID_LIMIT_ERROR: ${c.retiring.len} retired connection IDs are not yet acknowledged, the most this endpoint tracks (RFC 9000 §5.1.2)',
			int(quic_error_connection_id_limit))
	}
	c.retiring[seq] = true
	c.pending_retire_cids << seq
}

// forget_acked_retirements ends the retirements that the 1-RTT packets in
// `acked` carried: the peer has them. Called before app_sent_frames forgets
// those packets.
fn (mut c QuicConn) forget_acked_retirements(acked []SentPacketInfo) {
	for info in acked {
		frames := c.app_sent_frames.in_flight[info.packet_number] or { continue }
		for frame in frames {
			if frame.kind == .retire_connection_id {
				c.retiring.delete(frame.id)
			}
		}
	}
}

// track_current_dcid seeds peer_cids, once, with the connection ID in use
// and the server's preferred_address connection ID, so both count toward the
// active limit and can be retired.
fn (mut c QuicConn) track_current_dcid() {
	if c.peer_cids_seeded {
		return
	}
	c.peer_cids_seeded = true
	c.peer_cids[c.dcid_sequence] = PeerConnectionId{
		cid:   c.dcid.clone()
		token: c.stateless_reset.known_tokens[c.dcid.hex()] or { []u8{} }
	}
	// RFC 9000 §5.1.1: a connection ID in the server's preferred_address
	// transport parameter has sequence number 1; it counts toward
	// active_connection_id_limit and is retired like any other, even though
	// this endpoint never migrates to that address.
	if pa := c.peer_transport_parameters().preferred_address {
		if pa.connection_id.len > 0 && 1 !in c.peer_cids {
			c.peer_cids[1] = PeerConnectionId{
				cid:   pa.connection_id.clone()
				token: pa.stateless_reset_token.clone()
			}
		}
	}
}

// switch_to_lowest_peer_cid moves `dcid` to the lowest-numbered active peer
// connection ID after the one in use was retired, and arms stateless reset
// detection with its token.
fn (mut c QuicConn) switch_to_lowest_peer_cid() ! {
	mut seqs := c.peer_cids.keys()
	if seqs.len == 0 {
		return error_with_code('quic: PROTOCOL_VIOLATION: peer retired every connection ID this endpoint could send to (RFC 9000 §5.1.2)',
			int(quic_error_protocol_violation))
	}
	seqs.sort()
	next := c.peer_cids[seqs[0]] or { return }
	// The connection ID being replaced was just retired; its reset token
	// goes with it, so rotation cannot grow the tracker.
	c.stateless_reset.forget_token(c.dcid)
	c.dcid = next.cid.clone()
	c.dcid_sequence = seqs[0]
	if next.token.len == stateless_reset_token_length {
		c.stateless_reset.record_token(c.dcid, next.token)!
	}
}

// drain_pending_cid_and_path_frames sends queued RETIRE_CONNECTION_ID and
// PATH_RESPONSE frames, packed together into as few 1-RTT packets as fit.
// RFC 9000 §13.3: the RETIRE_CONNECTION_ID frames each packet carries are
// kept in app_sent_frames until it is acknowledged, and sent again if it is
// lost; a PATH_RESPONSE is never sent again. A packet the congestion window
// has no room for goes back to the queues with every frame after it.
fn (mut c QuicConn) drain_pending_cid_and_path_frames(now u64, mut result PollResult) ! {
	if c.pending_retire_cids.len == 0 && c.pending_path_responses.len == 0 {
		return
	}
	// RETIRE_CONNECTION_ID frames first, then PATH_RESPONSE frames from
	// index first_path_response on.
	retiring := c.pending_retire_cids.clone()
	responses := c.pending_path_responses.clone()
	first_path_response := retiring.len
	mut frames := [][]u8{}
	for seq in retiring {
		frames << encode_retire_connection_id_frame(seq)!
	}
	for data in responses {
		frames << encode_path_response_frame(data)!
	}
	c.pending_retire_cids = []u64{}
	c.pending_path_responses = [][]u8{}
	// RFC 9000 §8.2.2: "An endpoint MUST expand datagrams that contain a
	// PATH_RESPONSE frame to at least the smallest allowed maximum datagram
	// size of 1200 bytes" (a client has no anti-amplification limit).
	mut payload := []u8{}
	mut has_path_response := false
	mut packet_retires := []&SentFrame{}
	// packet_start is the first frame of the packet being filled: when the
	// congestion window has no room for it, that frame and every later one
	// go back to the queues, in their order.
	mut packet_start := 0
	for i, frame in frames {
		if payload.len > 0 && payload.len + frame.len > max_control_frame_payload {
			if !c.send_cid_and_path_packet(payload, has_path_response, packet_retires, now, mut
				result)!
			{
				c.requeue_cid_and_path_frames(retiring, responses, packet_start)
				return
			}
			payload = []u8{}
			has_path_response = false
			packet_retires = []&SentFrame{}
			packet_start = i
		}
		payload << frame
		if i >= first_path_response {
			has_path_response = true
		} else {
			packet_retires << &SentFrame{
				bytes: frame
				kind:  .retire_connection_id
				id:    retiring[i]
			}
		}
	}
	if payload.len > 0 {
		if !c.send_cid_and_path_packet(payload, has_path_response, packet_retires, now, mut
			result)!
		{
			c.requeue_cid_and_path_frames(retiring, responses, packet_start)
		}
	}
}

// requeue_cid_and_path_frames puts the frames of drain_pending_cid_and_path_frames
// from index `from` on back in front of the queues: `retiring` are the first
// frames, `responses` the ones after them.
fn (mut c QuicConn) requeue_cid_and_path_frames(retiring []u64, responses [][]u8, from int) {
	mut kept_retires := []u64{}
	mut kept_responses := [][]u8{}
	for i in from .. retiring.len + responses.len {
		if i < retiring.len {
			kept_retires << retiring[i]
		} else {
			kept_responses << responses[i - retiring.len]
		}
	}
	kept_retires << c.pending_retire_cids
	kept_responses << c.pending_path_responses
	c.pending_retire_cids = kept_retires
	c.pending_path_responses = kept_responses
}

// send_cid_and_path_packet builds one 1-RTT packet of drain_pending_cid_and_path_frames
// and records the RETIRE_CONNECTION_ID frames it carries. It sends nothing and
// returns false when the congestion window has no room for the packet, padded
// to min_initial_datagram_size when it carries a PATH_RESPONSE.
fn (mut c QuicConn) send_cid_and_path_packet(payload []u8, has_path_response bool, retires []&SentFrame, now u64, mut result PollResult) !bool {
	min_len := if has_path_response { min_initial_datagram_size } else { 0 }
	mut bound := c.one_rtt_datagram_bound(payload.len)
	if bound < min_len {
		bound = min_len
	}
	if !c.congestion_window_allows(bound) {
		return false
	}
	result.outgoing << c.build_one_rtt_packet_padded(payload, true, min_len, now)!
	c.app_sent_frames.record(c.last_sent_pn(.application_data), retires)
	return true
}

// sent_frames returns `space`'s frames to send again if they are lost.
fn (mut c QuicConn) sent_frames(space QuicPacketNumberSpace) &SentFrames {
	match space {
		.initial { return &c.initial_sent_frames }
		.handshake { return &c.handshake_sent_frames }
		.application_data { return &c.app_sent_frames }
	}
}

// last_sent_pn is the packet number of the packet just built in `space`.
fn (c &QuicConn) last_sent_pn(space QuicPacketNumberSpace) u64 {
	return match space {
		.initial { c.pn_spaces.initial.next_send_pn - 1 }
		.handshake { c.pn_spaces.handshake.next_send_pn - 1 }
		.application_data { c.pn_spaces.application_data.next_send_pn - 1 }
	}
}

// build_packet builds one packet of `space`.
fn (mut c QuicConn) build_packet(space QuicPacketNumberSpace, payload []u8, is_ack_eliciting bool, now u64) !QuicDatagram {
	return match space {
		.initial { c.build_initial_packet(payload, is_ack_eliciting, now)! }
		.handshake { c.build_handshake_packet(payload, is_ack_eliciting, now)! }
		.application_data { c.build_one_rtt_packet(payload, is_ack_eliciting, now)! }
	}
}

// send_frames builds one packet of `space` carrying `frames`, and records
// them to be sent again if it is lost (RFC 9000 §13.3).
fn (mut c QuicConn) send_frames(space QuicPacketNumberSpace, frames []&SentFrame, now u64) !QuicDatagram {
	mut payload := []u8{}
	for frame in frames {
		payload << frame.bytes
	}
	datagram := c.build_packet(space, payload, true, now)!
	mut sent := c.sent_frames(space)
	sent.record(c.last_sent_pn(space), frames)
	return datagram
}

// is_obsolete reports whether `frame` need not be sent again although it was
// not acknowledged (RFC 9000 §13.3): data of a stream that was reset, a limit
// that was raised since or that its stream no longer needs, and a blocked
// frame for a limit the peer has raised.
fn (c &QuicConn) is_obsolete(frame &SentFrame) bool {
	match frame.kind {
		.other {
			return false
		}
		.stream {
			stream := c.streams.get(frame.id) or { return true }
			return stream.send.state == .reset_sent
		}
		.max_data {
			return frame.limit != c.conn_recv_window.advertised_limit()
		}
		.max_stream_data {
			window := c.stream_recv_windows[frame.id] or { return true }
			stream := c.streams.get(frame.id) or { return true }
			return !stream.has_recv() || c.receiving_stopped(frame.id) || stream.recv.state != .recv
				|| frame.limit != window.advertised_limit()
		}
		.streams_blocked_bidi {
			return frame.limit != c.peer_max_streams_bidi
		}
		.streams_blocked_uni {
			return frame.limit != c.peer_max_streams_uni
		}
		.retire_connection_id {
			return false
		}
	}
}

// drain_lost_frames sends `space`'s lost frames again, in as few packets as
// fit, but those that are obsolete. A CRYPTO or STREAM frame keeps the size it
// was first sent with. In the application data space a packet waits for room
// in the congestion window (congestion_window_allows): it and the frames after
// it stay queued, in their order. Initial and Handshake packets carry the
// handshake and are not held back.
fn (mut c QuicConn) drain_lost_frames(space QuicPacketNumberSpace, now u64, mut result PollResult) ! {
	mut sent := c.sent_frames(space)
	mut packet := []&SentFrame{}
	mut size := 0
	lost := sent.take_lost()
	for i, frame in lost {
		if c.is_obsolete(frame) {
			continue
		}
		if packet.len > 0 && size + frame.bytes.len > max_control_frame_payload {
			if !c.can_send_datagram(space, size) || (space == .application_data && !c.one_rtt_packet_fits(size)) {
				packet << lost[i..]
				sent.lost = packet
				return
			}
			result.outgoing << c.send_frames(space, packet, now)!
			packet = []&SentFrame{}
			size = 0
		}
		packet << frame
		size += frame.bytes.len
	}
	if packet.len > 0 {
		if !c.can_send_datagram(space, size) || (space == .application_data && !c.one_rtt_packet_fits(size)) {
			sent.lost = packet
			return
		}
		result.outgoing << c.send_frames(space, packet, now)!
	}
}

// drain_pending_streams_blocked sends the STREAMS_BLOCKED frames
// open_stream() queued when it was rejected by the peer's current limit; one
// the congestion window has no room for stays queued.
fn (mut c QuicConn) drain_pending_streams_blocked(now u64, mut result PollResult) ! {
	mut kept := []StreamDirection{}
	for direction in c.pending_streams_blocked {
		limit := if direction == .bidirectional {
			c.peer_max_streams_bidi
		} else {
			c.peer_max_streams_uni
		}
		blocked_frame := encode_streams_blocked_frame(direction, limit)!
		if !c.one_rtt_packet_fits(blocked_frame.len) {
			kept << direction
			continue
		}
		result.outgoing << c.send_frames(.application_data, [
			&SentFrame{
				bytes: blocked_frame
				kind:  if direction == .bidirectional {
					.streams_blocked_bidi
				} else {
					.streams_blocked_uni
				}
				limit: limit
			},
		], now)!
	}
	c.pending_streams_blocked = kept
}

// drain_flow_control_raises sends MAX_DATA/MAX_STREAM_DATA once this
// connection's own receive windows (connection-level, then every known
// stream's) cross their auto-tuning threshold -- see ReceiveWindow.
// should_advertise_more's own doc comment for the heuristic. A raise the
// congestion window has no room for is left unadvertised, so a later drain
// sends it.
fn (mut c QuicConn) drain_flow_control_raises(now u64, mut result PollResult) ! {
	if c.conn_recv_window.should_advertise_more() {
		new_limit := c.conn_recv_window.next_advertised_limit()
		max_data_frame := encode_max_data_frame(new_limit)!
		if !c.one_rtt_packet_fits(max_data_frame.len) {
			return
		}
		result.outgoing << c.send_frames(.application_data, [
			&SentFrame{
				bytes: max_data_frame
				kind:  .max_data
				limit: new_limit
			},
		], now)!
		c.conn_recv_window.mark_advertised(new_limit)
	}
	for stream_id, mut recv_window in c.stream_recv_windows {
		// A stream this endpoint only sends on has a window but no receive half,
		// and the peer would answer its limit with STREAM_STATE_ERROR.
		stream := c.streams.get(stream_id) or { continue }
		// Once the final size is known, the peer needs no more stream credit.
		if !stream.has_recv() || c.receiving_stopped(stream_id) || stream.recv.state != .recv {
			continue
		}
		if recv_window.should_advertise_more() {
			new_limit := recv_window.next_advertised_limit()
			msd_frame := encode_max_stream_data_frame(stream_id, new_limit)!
			if !c.one_rtt_packet_fits(msd_frame.len) {
				return
			}
			result.outgoing << c.send_frames(.application_data, [
				&SentFrame{
					bytes: msd_frame
					kind:  .max_stream_data
					id:    stream_id
					limit: new_limit
				},
			], now)!
			recv_window.mark_advertised(new_limit)
		}
	}
}

fn (mut c QuicConn) build_ack_frame_for(space QuicPacketNumberSpace) ![]u8 {
	return encode_ack_frame(c.received_set(space).ranges, 0, none)
}

fn (mut c QuicConn) received_set(space QuicPacketNumberSpace) &ReceivedPacketSet {
	match space {
		.initial { return &c.initial_received }
		.handshake { return &c.handshake_received }
		.application_data { return &c.app_received }
	}
}

// note_ack_sent records, on the packet just built in `space`, the Largest
// Acknowledged of the ACK frame it carried, so handle_ack_frame can stop
// acknowledging up to it once the peer acknowledges that packet (RFC 9000
// §13.2.4).
fn (mut c QuicConn) note_ack_sent(space QuicPacketNumberSpace) {
	ranges := c.received_set(space).ranges
	if ranges.len == 0 {
		return
	}
	c.loss_detection.note_ack_frame_sent(space, c.last_sent_pn(space), ranges[0].largest)
}

// build_initial_packet builds one Initial-space packet, always padded to
// RFC 9000 §14.1's 1200-byte floor (pad_initial_payload). Every Initial
// packet this client sends is therefore always "in flight" for RFC 9002
// purposes (ack-eliciting OR contains PADDING), regardless of whether
// `is_ack_eliciting` itself is true.
fn (mut c QuicConn) build_initial_packet(payload []u8, is_ack_eliciting bool, now u64) !QuicDatagram {
	pn := c.pn_spaces.initial.next_packet_number()!
	pn_bytes, pn_length := encode_packet_number(pn, c.pn_spaces.initial.largest_acked_by_peer)!

	h_probe := QuicLongHeader{
		typ:     .initial
		version: quic_v1
		dcid:    c.dcid
		scid:    c.scid
		token:   c.token
		length:  u64(pn_length) + u64(payload.len) + aead_tag_len
	}
	header_probe := encode_long_header(h_probe, 0, u8(pn_length - 1))!
	padded_payload := pad_initial_payload(payload, header_probe.len + pn_length, aead_tag_len)

	h := QuicLongHeader{
		typ:     .initial
		version: quic_v1
		dcid:    c.dcid
		scid:    c.scid
		token:   c.token
		length:  u64(pn_length) + u64(padded_payload.len) + aead_tag_len
	}
	mut header := encode_long_header(h, 0, u8(pn_length - 1))!
	header << pn_bytes

	keys := if c.role == .server { c.initial_keys_server } else { c.initial_keys_client }
	protected := protect_packet(header, .long, pn, pn_length, padded_payload, keys)!
	if c.role == .server {
		c.amplification.note_sent(u64(protected.len))!
	}

	c.loss_detection.on_packet_sent(.initial, pn, u64(protected.len), is_ack_eliciting, true, now)
	c.congestion_control.on_packet_sent_cc(u64(protected.len))
	c.idle_timeout.note_packet_sent(now)
	return QuicDatagram{
		bytes: protected
	}
}

fn (mut c QuicConn) build_handshake_packet(payload []u8, is_ack_eliciting bool, now u64) !QuicDatagram {
	keys := c.own_handshake_keys() or {
		return error('quic: internal error: no Handshake write keys available yet')
	}

	pn := c.pn_spaces.handshake.next_packet_number()!
	pn_bytes, pn_length := encode_packet_number(pn, c.pn_spaces.handshake.largest_acked_by_peer)!

	h := QuicLongHeader{
		typ:     .handshake
		version: quic_v1
		dcid:    c.dcid
		scid:    c.scid
		token:   []u8{}
		length:  u64(pn_length) + u64(payload.len) + aead_tag_len
	}
	mut header := encode_long_header(h, 0, u8(pn_length - 1))!
	header << pn_bytes

	protected := protect_packet(header, .long, pn, pn_length, payload, keys)!
	if c.role == .server {
		c.amplification.note_sent(u64(protected.len))!
	}

	in_flight := is_ack_eliciting
	c.loss_detection.on_packet_sent(.handshake, pn, u64(protected.len), is_ack_eliciting, in_flight, now)
	if in_flight {
		c.congestion_control.on_packet_sent_cc(u64(protected.len))
	}
	c.idle_timeout.note_packet_sent(now)

	// RFC 9001 §4.9.1: discard Initial keys once the first Handshake-space
	// packet has been sent.
	if c.role == .client {
		c.handshake_completion.mark_sent_first_handshake_packet()
		if c.handshake_completion.should_discard_initial_keys() && !c.initial_keys_discarded {
			c.discard_initial_keys(now)
		}
	}
	return QuicDatagram{
		bytes: protected
	}
}

fn (mut c QuicConn) build_one_rtt_packet(payload []u8, is_ack_eliciting bool, now u64) !QuicDatagram {
	return c.build_one_rtt_packet_padded(payload, is_ack_eliciting, 0, now)
}

// build_one_rtt_packet_padded is build_one_rtt_packet that appends PADDING
// frames until the protected datagram is at least `min_datagram_len` bytes
// (0 for no minimum), computed once the packet number length is known. It
// always pads enough for the header protection sample (RFC 9001 §5.4.2).
fn (mut c QuicConn) build_one_rtt_packet_padded(payload []u8, is_ack_eliciting bool, min_datagram_len int, now u64) !QuicDatagram {
	write_keys := c.app_write_keys or {
		return error('quic: internal error: no 1-RTT write keys available yet')
	}

	pn := c.pn_spaces.application_data.next_packet_number()!
	pn_bytes, pn_length := encode_packet_number(pn, c.pn_spaces.application_data.largest_acked_by_peer)!

	// key_phase reflects app_write_generation's parity -- generation 0 is
	// phase false (RFC 9000 §17.3.1's own initial value), toggling each
	// time sync_write_keys_to_peer_update advances a generation (RFC 9001
	// §6.2). This endpoint never INITIATES its own key update (v1 scope,
	// key_update.v's own doc comment) but MUST follow a peer-initiated one,
	// which is exactly what app_write_generation tracks.
	key_phase := c.app_write_generation % 2 == 1
	header_prefix := encode_short_header(c.dcid, false, 0, key_phase, u8(pn_length - 1))!
	mut header := header_prefix.clone()
	header << pn_bytes

	// RFC 9001 §5.4.2: header protection samples 16 bytes starting 4 bytes
	// past the start of the packet number, so packet number plus payload must
	// be at least 4 bytes; a tiny payload with a short packet number (e.g. a
	// lone RETIRE_CONNECTION_ID) would otherwise be unprotectable.
	mut pad := pn_max_length - (pn_length + payload.len)
	if min_datagram_len > 0 {
		short_of := min_datagram_len - (header.len + payload.len + aead_tag_len)
		if short_of > pad {
			pad = short_of
		}
	}
	mut body := payload
	if pad > 0 {
		body = payload.clone()
		body << []u8{len: pad} // PADDING frames are single 0x00 bytes
	}
	protected := protect_packet(header, .short, pn, pn_length, body, write_keys)!

	in_flight := is_ack_eliciting
	c.loss_detection.on_packet_sent(.application_data, pn, u64(protected.len), is_ack_eliciting, in_flight, now)
	if in_flight {
		c.congestion_control.on_packet_sent_cc(u64(protected.len))
	}
	c.idle_timeout.note_packet_sent(now)
	return QuicDatagram{
		bytes: protected
	}
}

// send_pto_probe sends one RFC 9002 §6.2.4 PTO probe in the space the timer
// identified: the oldest unacknowledged frames of that space, or a PING when
// it has none to send again. A PING alone would never deliver a lost
// ClientHello or Finished.
fn (mut c QuicConn) send_pto_probe(space QuicPacketNumberSpace, now u64, mut result PollResult) ! {
	match space {
		.initial {
			if c.initial_keys_discarded {
				return
			}
		}
		.handshake {
			if c.handshake_keys_discarded {
				return
			}
			_ := c.own_handshake_keys() or { return }
		}
		.application_data {
			_ := c.app_write_keys or { return }
		}
	}

	mut sent := c.sent_frames(space)
	for _, mut in_packet in sent.in_flight {
		for mut frame in in_packet {
			if c.is_obsolete(frame) {
				frame.acked = true
			}
		}
	}
	frames := sent.oldest_unacked()
	if frames.len > 0 {
		mut size := 0
		for frame in frames {
			size += frame.bytes.len
		}
		if !c.can_send_datagram(space, size) {
			return
		}
		result.outgoing << c.send_frames(space, frames, now)!
		return
	}
	if c.can_send_datagram(space, 1) {
		result.outgoing << c.build_packet(space, encode_varint(frame_type_ping)!, true, now)!
	}
}

// closing_or_draining_deadline computes the RFC 9000 §10.2 closing/draining
// period end (recommended 3x PTO, the same bound for both states) from
// `now`. Shared by close_with_error (.closing) and enter_draining
// (.draining) so both states are bounded identically -- see enter_draining's
// own doc comment for why a missing deadline here is a real, not
// theoretical, bug. `now` is a `time.sys_mono_now()`-sourced nanosecond
// instant throughout this module (see IdleTimeoutState.last_reset's own
// doc comment, and loss_detection_test.v's own RTT-sample assertions, e.g.
// `ld.rtt.latest_rtt == 1000 * time.nanosecond`) -- `pto_period()` is
// ALREADY a real, nanosecond-scale `time.Duration`, so it must be added
// directly, never routed through `.milliseconds()` first (that would
// shrink it to a tiny millisecond COUNT before adding it to a
// nanosecond-scale `now`, landing the deadline almost immediately instead
// of ~3xPTO out). Found self-inflicted while re-verifying a maintainer
// "Local AI Review" idle-timeout finding on PR #28083 surfaced the exact
// same mistake freshly introduced in idle_timeout_deadline().
fn (c &QuicConn) closing_or_draining_deadline(now u64) u64 {
	return now + 3 * u64(c.loss_detection.rtt.pto_period())
}

// enter_draining transitions to RFC 9000 §10.2.2's draining state -- used
// both when the peer sends CONNECTION_CLOSE (handle_peer_connection_close)
// and when a stateless reset is detected (note_one_rtt_processing_failed).
// Setting closing_deadline here is required, not optional: process_timeouts'
// own draining-timeout check is gated on it being Some, so a connection
// that enters draining without it would sit there forever, never reaching
// .closed -- found via /vreview (this is the MORE common real-world close
// path than our own close_with_error, yet was the one missing the bound).
//
// If closing_deadline is ALREADY set (this connection was already .closing
// -- e.g. it sent its own CONNECTION_CLOSE and is now receiving the peer's
// in reply, a real and reachable path since process_datagram only
// special-cases .draining, not .closing, before dispatching frames), it
// MUST NOT be recomputed from the current `now`: RFC 9000 §10.2.2 "the
// endpoint uses the same end time but ceases transmission of any packets."
// Recomputing here would extend the period every time a further packet
// happened to arrive while closing, rather than preserving the original
// bound. Self-found while auditing this function for the conformance
// matrix's new §10.2 section; test:
// test_closing_deadline_not_extended_by_peer_close_while_already_closing.
fn (mut c QuicConn) enter_draining(now u64) {
	c.connection_close.enter_draining()
	c.sent_close_payload = none
	c.state = .draining
	if c.closing_deadline == none {
		c.closing_deadline = c.closing_or_draining_deadline(now)
	}
}

// close_with_error transitions to .closing and sends a best-effort
// CONNECTION_CLOSE using whichever packet protection keys are currently
// available, most-advanced first (RFC 9000 §10.2.3). Never itself returns
// an error -- a failure to even build/send the close packet still leaves
// the connection correctly marked closing and the event reported; the peer
// simply won't receive an explicit notification (it will eventually reach
// the same conclusion via its own idle timeout).
fn (mut c QuicConn) close_with_error(error_code u64, reason string, is_application_error bool, now u64, mut result PollResult) {
	c.connection_close.enter_closing()
	c.state = .closing
	c.closing_deadline = c.closing_or_draining_deadline(now)
	// RFC 9000 §10.2.3: a CONNECTION_CLOSE of application-error type (0x1d)
	// MUST be replaced by the transport-error type (0x1c), with the Reason
	// Phrase field cleared, when sent in an Initial or Handshake packet --
	// those levels aren't backed by the fully-authenticated 1-RTT keys yet,
	// so an application-supplied reason string could leak application state
	// to an observer before the peer is confirmed. build_best_effort_close_packet
	// picks 1-RTT only when app_write_keys is available; every other branch
	// falls back to Handshake or Initial, so that's the exact condition to
	// mirror here, decided BEFORE encoding rather than after (the encoded
	// frame is also what gets replayed verbatim on every §10.2.1 closing-state
	// retransmission, so getting this right once here is sufficient).
	mut wire_is_application_error := is_application_error
	mut wire_reason := reason
	if c.app_write_keys == none || (c.role == .server && !c.is_handshake_confirmed()) {
		wire_is_application_error = false
		wire_reason = ''
	}
	frame := encode_connection_close_frame(wire_is_application_error, error_code, 0, wire_reason) or {
		result.events << QuicEvent{
			kind:       .connection_closed
			error_code: error_code
			reason:     reason
		}
		return
	}
	datagram := c.build_best_effort_close_packet(frame, now) or {
		result.events << QuicEvent{
			kind:       .connection_closed
			error_code: error_code
			reason:     reason
		}
		return
	}
	c.sent_close_payload = frame
	result.outgoing << datagram
	result.events << QuicEvent{
		kind:       .connection_closed
		error_code: error_code
		reason:     reason
	}
}

fn (mut c QuicConn) build_best_effort_close_packet(frame []u8, now u64) !QuicDatagram {
	if _ := c.app_write_keys {
		if c.role == .client || c.is_handshake_confirmed() {
			return c.build_one_rtt_packet(frame, false, now)
		}
	}
	if !c.handshake_keys_discarded {
		if _ := c.own_handshake_keys() {
			if !c.can_send_datagram(.handshake, frame.len) {
				return error('quic: not enough amplification budget for CONNECTION_CLOSE')
			}
			return c.build_handshake_packet(frame, false, now)
		}
	}
	if !c.initial_keys_discarded {
		if !c.can_send_datagram(.initial, frame.len) {
			return error('quic: not enough amplification budget for CONNECTION_CLOSE')
		}
		return c.build_initial_packet(frame, false, now)
	}
	return error('quic: no packet protection keys available to send CONNECTION_CLOSE')
}

// -------------------------------------------------------------------------
// Timers
// -------------------------------------------------------------------------

fn (c &QuicConn) effective_max_ack_delay() time.Duration {
	if !c.handshake_completion.is_complete() {
		return time.Duration(0)
	}
	v := c.peer_transport_parameters().max_ack_delay or { default_max_ack_delay_ms }
	return time.Duration(i64(v) * i64(time.millisecond))
}

// idle_timeout_deadline computes the absolute `now`-scale time (a
// `time.sys_mono_now()`-sourced nanosecond instant throughout this module
// -- see IdleTimeoutState.last_reset's own doc comment) at which RFC 9000
// §10.1's idle timeout elapses. `effective_idle_timeout` already returns a
// real, nanosecond-scale `time.Duration` (correctly converted from the
// millisecond WIRE value via `clamped_ms_to_duration`) -- add it to
// `baseline` directly, never through `.milliseconds()` first, which would
// shrink it to a tiny millisecond COUNT before adding it to a
// nanosecond-scale baseline, making the deadline arrive almost immediately
// instead of the real configured timeout. (A prior version of this
// function briefly "fixed" this into the wrong shape while investigating a
// maintainer "Local AI Review" finding on PR #28083 -- the ORIGINAL bare
// `u64(timeout)` was correct all along; the real, adjacent bug was in
// `closing_or_draining_deadline`, which had the identical mistake.)
fn (c &QuicConn) idle_timeout_deadline() ?u64 {
	peer_max := c.peer_transport_parameters().max_idle_timeout or { u64(0) }
	timeout := effective_idle_timeout(c.own_max_idle_timeout_ms, peer_max) or { return none }
	baseline := c.idle_timeout.last_reset or { c.connection_start }
	return baseline + u64(timeout)
}

// unvalidated_probe_space is none once the server has validated this
// client's address -- a Handshake packet was acknowledged or the handshake
// is confirmed (RFC 9002 Appendix A.8's PeerCompletedAddressValidation) --
// and otherwise the space of the anti-deadlock probe: Handshake once this
// client has Handshake keys, Initial before (RFC 9002 §6.2.2.1).
fn (c &QuicConn) unvalidated_probe_space() ?QuicPacketNumberSpace {
	if c.role == .server || c.handshake_ack_received || c.is_handshake_confirmed() {
		return none
	}
	if _ := c.own_handshake_keys() {
		if !c.handshake_keys_discarded {
			return .handshake
		}
	}
	return .initial
}

// Select the timer process_timeouts can act on in this state, then
// compare it with the idle deadline shared by all live connections.
fn (mut c QuicConn) compute_next_timeout() ?u64 {
	mut deadline := ?u64(none)
	match c.state {
		.closed {
			return none
		}
		.closing, .draining {
			// No probes are sent during shutdown. The closing deadline must
			// still wake the caller even when idle expiry is disabled.
			deadline = c.closing_deadline
		}
		.handshaking, .established {
			if t, _ := c.loss_detection.next_timeout(c.is_handshake_confirmed(),
				c.effective_max_ack_delay(), c.unvalidated_probe_space()) {
				deadline = t
			}
		}
	}
	if idle := c.idle_timeout_deadline() {
		active := deadline or { return idle }
		if idle < active {
			return idle
		}
	}
	return deadline
}
