module quic

// H3Conn wires HTTP/3 framing (h3_frame.v et al, Phase 10) and QPACK
// (qpack_*.v, Phase 11) onto a real `QuicConn` (Phase 9): opening this
// endpoint's own control and QPACK streams, classifying and driving the
// peer's, running the per-request-stream message-framing state machine
// (h3_request_stream.v), and retrying field sections QPACK reports as
// blocked once more encoder-stream data arrives. This is the file every
// "deferred to Phase 12" doc comment across h3_*.v/qpack_*.v pointed at.
//
// Role-aware: a CLIENT-role H3Conn opens its own request streams
// (open_request_stream/send_request_headers/send_request_data) and treats
// every HEADERS/DATA/trailing-HEADERS sequence on one as the SERVER's
// response (response_headers/response_data/response_trailers/response_ended
// events); a SERVER-role H3Conn instead treats a PEER-opened (client-
// initiated) bidirectional stream as an incoming REQUEST (request_headers/
// request_data/request_trailers/request_ended events) and answers on that
// SAME stream via send_response_headers/send_response_data -- it never
// calls open_request_stream itself (HTTP/3 request streams are always
// client-initiated, RFC 9114 §6.1, so a server has nothing of its own to
// open). Both roles share the identical underlying per-stream message-
// framing state machine (h3_request_stream.v) and QPACK encode/decode
// path: RFC 9114 §4.1's HEADERS -> DATA* -> optional trailing HEADERS
// grammar, and the field-section wire format, are symmetric between a
// request and a response, so nothing about the state machine itself needed
// to change -- only which EVENT KIND a decoded HEADERS/DATA block is
// reported as, and whether a first HEADERS block is checked for an RFC
// 9110 §15.2 1xx informational status (a response-only concept; a
// request's :method/:path/:scheme/:authority pseudo-headers have no
// analogous interim form, so a server-role connection never applies that
// check -- see deliver_decoded_headers).
//
// Scope decision, documented here and in PROGRESS.md/the conformance
// matrix: this implementation never creates pushes. A server still tracks
// a client's legal MAX_PUSH_ID increases; PUSH_PROMISE and CANCEL_PUSH
// remain unsupported. CONNECT is similarly out of scope -- nothing in
// H3ClientRequest (net.http) or the server-role path ever constructs or
// accepts one.

// max_h3_control_plane_buffered_bytes bounds how many not-yet-decoded
// bytes this connection will buffer for a CONTROL-PLANE stream (the HTTP/3
// control stream, or either QPACK stream) before treating it as a
// connection error. Mirrors crypto_stream.v's max_crypto_stream_buffered_
// bytes reasoning exactly: control-plane messages (SETTINGS, GOAWAY,
// QPACK instructions) never legitimately need anywhere near this much.
// Not applied to a request stream: H3RequestStreamReader (h3_frame.v) hands
// DATA on as it arrives and drops unknown frames as they arrive, so a
// request stream holds at most one frame header and one HEADERS or
// PUSH_PROMISE payload of max_h3_request_headers_frame_payload bytes.
pub const max_h3_control_plane_buffered_bytes = u64(65536)

// max_h3_blocked_field_section_bytes bounds the aggregate encoded field
// sections retained while waiting for QPACK inserts. The peer-controlled
// blocked-stream setting limits distinct streams, but one stream can also
// queue trailers, so a separate connection-wide byte budget is required.
const max_h3_blocked_field_section_bytes = u64(8 * 1024 * 1024)

// max_h3_uni_stream_header_buffered_bytes bounds how many bytes this
// connection will buffer for a peer-initiated unidirectional stream whose
// TYPE has not yet been determined (the Stream Type varint, plus a Push
// ID varint for a push stream) -- both are single small varints (RFC 9114
// §6.2 Figure 1 / RFC 9204 §4.2), so any peer sending more than this
// before completing its own header is malformed, not merely slow.
const max_h3_uni_stream_header_buffered_bytes = 32

// H3EventKind is one kind of thing an H3Conn.poll()/process_timeouts()
// call can report. The response_*/request_* pairs are mutually exclusive
// per connection, not per event: a CLIENT-role H3Conn only ever produces
// response_*, a SERVER-role one only ever produces request_* (both members
// exist so a caller handling either role never has to cross-reference
// which role a given H3Conn was to know what an event actually means).
pub enum H3EventKind {
	settings_received
	response_headers
	response_data
	response_trailers
	response_ended
	request_headers
	request_data
	request_trailers
	request_ended
	request_error
	goaway
	connection_error
}

// H3Event reports one thing that happened. Which fields are meaningful
// depends on `kind`: `stream_id` is set for every per-request-stream kind
// (response_headers/response_data/response_trailers/response_ended/
// request_headers/request_data/request_trailers/request_ended/
// request_error); `headers` for response_headers/response_trailers/
// request_headers/request_trailers; `data` for response_data/request_data;
// `error_code`/`reason` for request_error/connection_error; `goaway_id`
// for goaway.
pub struct H3Event {
pub:
	kind       H3EventKind
	stream_id  ?u64
	headers    []QpackFieldLine
	data       []u8
	error_code ?u64
	reason     string
	goaway_id  ?u64
}

// H3PollResult reports everything one H3Conn.poll()/process_timeouts()
// call produced -- mirrors QuicConn.PollResult's shape exactly, with
// `outgoing`/`next_timeout` passed straight through from the wrapped
// QuicConn (this layer adds no timers or datagrams of its own beyond what
// writing to QUIC streams already queues).
pub struct H3PollResult {
pub mut:
	events       []H3Event
	outgoing     []QuicDatagram
	next_timeout ?u64
}

// H3ConnParams configures a new H3Conn.
pub struct H3ConnParams {
pub:
	// settings is this client's own outgoing SETTINGS frame contents (RFC
	// 9114 §7.2.4). Must include SETTINGS_QPACK_MAX_TABLE_CAPACITY /
	// SETTINGS_QPACK_BLOCKED_STREAMS (RFC 9204 §5) for QPACK to have any
	// dynamic-table capacity at all -- an H3Conn does not invent these
	// values itself, matching qpack_settings.v's own "pure extraction, no
	// opinion on what to send" scope.
	settings []H3Setting
	// own_qpack_max_table_capacity configures this endpoint's OWN QPACK
	// decoder (RFC 9204 §3.2.3) -- separate from `settings` above (which
	// only carries the WIRE bytes) since new_qpack_decoder needs the raw
	// value, not a re-parse of what this connection just encoded.
	own_qpack_max_table_capacity u64
	// max_inbound_data_frame_payload rejects an incoming request-stream DATA
	// frame as soon as its declared length is decoded, before its payload is
	// buffered. Zero leaves the payload size unrestricted.
	max_inbound_data_frame_payload u64
}

// UniStreamKind classifies a peer-initiated unidirectional stream once
// enough of its header has arrived to tell -- the union of h3_stream_
// type.v's and qpack_stream_type.v's two separate codepoint spaces, which
// neither file's own classifier alone can resolve (QPACK's 0x02/0x03 are
// not part of RFC 9114's own registry, so classify_h3_unidirectional_
// stream_type would wrongly bucket them as .unknown if consulted first).
enum UniStreamGroup {
	h3
	qpack
}

struct UniStreamKind {
	group   UniStreamGroup
	h3_kind H3UnidirectionalStreamKind
	q_kind  QpackStreamKind
}

// classify_peer_uni_stream_header attempts to decode a peer unidirectional
// stream's header from the START of `buf` -- QPACK's codepoint space
// (0x02/0x03) is checked FIRST, since h3_stream_type.v's own classifier
// has no knowledge of it and would otherwise misclassify it as `.unknown`.
// Returns none (not an error) if `buf` does not yet hold a complete
// header, matching every other resumable parser in this module.
fn classify_peer_uni_stream_header(buf []u8) ?(UniStreamKind, int) {
	raw_type, type_len := decode_varint(buf) or { return none }
	if q_kind := classify_qpack_stream_type(raw_type) {
		return UniStreamKind{
			group:  .qpack
			q_kind: q_kind
		}, type_len
	}
	h3_kind := classify_h3_unidirectional_stream_type(raw_type)
	if h3_kind == .push {
		_, id_len := decode_varint(buf[type_len..]) or { return none }
		return UniStreamKind{
			group:   .h3
			h3_kind: .push
		}, type_len + id_len
	}
	return UniStreamKind{
		group:   .h3
		h3_kind: h3_kind
	}, type_len
}

// BlockedFieldSection is one HEADERS frame this connection could not yet
// decode because QpackDecoder.decode_field_section reported it blocked
// (RFC 9204 §2.1.2/§2.2.1 -- the section's Required Insert Count has not
// been satisfied by this decoder's own Insert Count yet). `is_trailers` is
// captured at QUEUE time (from the request stream's phase immediately
// BEFORE this frame's own note_frame_kind call advanced it) since, by the
// time a retry finally succeeds, the state machine has already moved on
// and can no longer answer "which HEADERS block was this."
struct BlockedFieldSection {
	stream_id   u64
	buf         []u8
	is_trailers bool
}

// H3Conn is one HTTP/3 connection: a wrapped QuicConn plus every piece of
// session state h3_message_state.v/h3_frame.v/h3_stream_type.v/qpack_*.v
// left for "a real connection" to own.
@[heap]
pub struct H3Conn {
mut:
	qc &QuicConn

	own_settings                   []H3Setting
	own_qpack_max_table_capacity   u64
	own_qpack_blocked_streams      u64
	max_inbound_data_frame_payload u64

	own_control_stream_id       ?u64
	own_qpack_encoder_stream_id ?u64
	own_qpack_decoder_stream_id ?u64

	// pending_own_encoder_instructions buffers bytes apply_peer_settings
	// generates (h3_control_stream.v) for OUR OWN QPACK encoder stream
	// before that stream has actually been opened yet. The peer's own
	// SETTINGS frame can arrive, and be processed, before this
	// connection's own open_own_streams_if_ready() call has had a chance
	// to run (confirmed against a real server: Google's QUIC endpoints
	// are fast enough to trigger this ordering on essentially every
	// connection) -- silently dropping the instruction in that window
	// left this encoder's LOCAL capacity state raised (so it went on to
	// insert dynamic-table entries) while the PEER's decoder never learned
	// of the same capacity increase, since the Set Dynamic Table Capacity
	// instruction that would have told it never reached the wire. Flushed
	// by open_own_streams_if_ready once the real stream ID exists.
	pending_own_encoder_instructions []u8

	// Peer-initiated uni streams whose type is still unknown: raw
	// accumulated header bytes, keyed by stream_id. Removed once
	// classified (bounded by max_h3_uni_stream_header_buffered_bytes per
	// entry, and by MAX_STREAMS -- the same locally-controlled cap that
	// bounds conn.v's announced_peer_streams -- for entry count).
	pending_peer_uni_headers map[u64][]u8

	peer_control_stream_id       ?u64
	peer_control_state           H3ControlStreamState
	peer_control_decoder         &H3FrameDecoder = unsafe { nil }
	peer_qpack_encoder_stream_id ?u64
	peer_qpack_decoder_stream_id ?u64
	peer_qpack_encoder_buf       []u8
	peer_qpack_decoder_buf       []u8
	peer_max_push_id             ?u64
	peer_goaway_id               ?u64
	qpack_stream_registry        QpackStreamRegistry
	// Every OTHER classified-but-uninteresting peer uni stream (push,
	// reserved/grease, or genuinely unknown -- RFC 9114 §6.2/§6.2.3/§9 all
	// require these to be silently tolerated, never treated as an error).
	// Bytes arriving on one of these are never read again (the "abort or
	// discard" §6.2 MAY is satisfied by simply not reading further).
	ignored_peer_streams map[u64]bool

	qpack_encoder QpackEncoder
	qpack_decoder QpackDecoder

	request_streams      map[u64]&H3RequestStreamState
	request_decoders     map[u64]&H3RequestStreamReader
	dead_request_streams map[u64]bool

	blocked_sections []BlockedFieldSection

	closed bool
}

// new_h3_conn wraps `qc` (already dial()'d, not yet necessarily
// established) with HTTP/3 + QPACK session state. Nothing is sent yet --
// this endpoint's own control/QPACK streams open lazily, the first time
// poll()/process_timeouts() observes handshake_confirmed.
pub fn new_h3_conn(mut qc QuicConn, params H3ConnParams) &H3Conn {
	return &H3Conn{
		qc:                             qc
		own_settings:                   params.settings
		own_qpack_max_table_capacity:   params.own_qpack_max_table_capacity
		own_qpack_blocked_streams:      qpack_blocked_streams_from_settings(params.settings)
		max_inbound_data_frame_payload: params.max_inbound_data_frame_payload
		peer_control_decoder:           new_h3_frame_decoder()
		qpack_decoder:                  new_qpack_decoder(params.own_qpack_max_table_capacity)
		qpack_encoder:                  new_qpack_encoder()
		request_streams:                map[u64]&H3RequestStreamState{}
		request_decoders:               map[u64]&H3RequestStreamReader{}
	}
}

// free releases native resources owned by the wrapped QUIC connection.
// It is idempotent and must be called once the H3Conn will no longer be polled.
pub fn (mut h H3Conn) free() {
	h.qc.free()
}

// established reports whether the wrapped QuicConn has reached RFC 9000's
// `.established` state -- the earliest point at which this connection's
// own control/QPACK streams are queued to open, and the signal net.http
// (Phase 12c) needs before it may start draining queued requests.
pub fn (h &H3Conn) established() bool {
	return h.qc.state() == .established
}

// closed reports whether this connection has observed a connection_closed
// event -- the signal a caller driving an H3Conn over an externally owned
// QuicConn (net.http's H3Server) uses to stop polling it and release it.
pub fn (h &H3Conn) closed() bool {
	return h.closed
}

// is_server_role reports whether the wrapped QuicConn is playing the server
// role -- the one fact this file's request/response event-kind and
// 1xx-informational-status branching all key off of. A tiny named helper
// rather than repeating `h.qc.role() == .server` at each call site.
fn (h &H3Conn) is_server_role() bool {
	return h.qc.role() == .server
}

// poll feeds one datagram (or none) through the wrapped QuicConn, then
// drives every consequence: opening our own control/QPACK streams once
// established, classifying/dispatching every newly peer_stream_opened
// stream by role, decoding and applying whatever new bytes arrived on any
// already-known stream, retrying blocked field sections, and translating
// QuicEvents into H3Events.
pub fn (mut h H3Conn) poll(incoming ?[]u8, now u64) !H3PollResult {
	qc_result := h.qc.poll(incoming, now)!
	return h.drive(qc_result)!
}

// process_timeouts mirrors poll(), for when a previously-returned
// next_timeout deadline elapses with no new datagram.
pub fn (mut h H3Conn) process_timeouts(now u64) !H3PollResult {
	qc_result := h.qc.process_timeouts(now)!
	return h.drive(qc_result)!
}

// drive_events drives this H3Conn with events a caller already obtained from
// its wrapped QuicConn -- the seam net.http's H3Server needs, since its
// QuicListener owns and polls the QuicConns itself and can only hand this
// layer the resulting QuicEvents, never a datagram.
pub fn (mut h H3Conn) drive_events(events []QuicEvent) !H3PollResult {
	return h.drive(PollResult{
		events: events
	})!
}

// drive is poll()/process_timeouts()' shared body.
fn (mut h H3Conn) drive(qc_result PollResult) !H3PollResult {
	mut result := H3PollResult{
		outgoing:     qc_result.outgoing
		next_timeout: qc_result.next_timeout
	}
	h.handle_quic_events(qc_result.events, mut result)!
	if !h.closed {
		h.open_own_streams_if_ready()!
		h.drain_known_peer_streams(mut result)!
	}
	h.prune_terminal_dead_streams()
	return result
}

// handle_quic_events translates each QuicEvent into this layer's own
// consequences. A peer_stream_opened unidirectional stream ID is queued
// into pending_peer_uni_headers so drain_known_peer_streams' next pass
// reads and classifies it -- classification needs actual header BYTES,
// which may not have arrived yet even though the stream is now known to
// exist. A server-opened bidirectional stream is returned as a
// connection error of type H3_STREAM_CREATION_ERROR (RFC 9114 §6.1).
fn (mut h H3Conn) handle_quic_events(events []QuicEvent, mut result H3PollResult) ! {
	for ev in events {
		match ev.kind {
			.connection_closed {
				h.closed = true
				result.events << H3Event{
					kind:       .connection_error
					error_code: ev.error_code
					reason:     ev.reason
				}
			}
			.peer_stream_opened {
				stream_id := ev.stream_id or { continue }
				id := StreamId{
					value: stream_id
				}
				if id.direction() == .unidirectional {
					h.pending_peer_uni_headers[stream_id] = []u8{}
				} else if h.is_server_role() {
					// A peer-initiated (client-initiated) bidirectional
					// stream IS this server's defined use of one: RFC 9114
					// §6.1 request streams are always client-initiated, so
					// this is a new incoming request. Register it exactly
					// like open_request_stream does for a CLIENT's own
					// outgoing stream -- dispatch_request_stream_frames
					// (below) then drives it identically regardless of
					// which side actually opened it.
					h.request_streams[stream_id] = new_h3_request_stream_state()
					h.request_decoders[stream_id] = new_h3_request_stream_reader()
				} else {
					// RFC 9114 §6.1: "Clients MUST treat receipt of a
					// server-initiated bidirectional stream as a connection error
					// of type H3_STREAM_CREATION_ERROR unless such an extension
					// has been negotiated." This client negotiates none.
					return error_with_code('h3: the server opened bidirectional stream ${stream_id}', int(H3ErrorCode.stream_creation_error))
				}
			}
			.handshake_confirmed {}
		}
	}
}

// open_own_streams_if_ready queues this endpoint's own control stream
// (header + SETTINGS) and both QPACK streams (header only -- nothing to
// say yet) once this connection is established. Queue-now-drain-later,
// matching QuicConn.write_stream's own contract: the actual bytes reach
// the wire on the NEXT poll()/process_timeouts() call, not this one.
//
// Each of the three streams is opened independently, gated on its own ID
// still being none -- NOT on one shared "already attempted" flag. QUIC's
// own peer-imposed unidirectional stream limit (RFC 9000 §4.6) could in
// principle be small enough that the second or third open_stream() call
// here fails (STREAM_LIMIT) even though the first succeeded; a single
// shared flag set before any of the three attempts would then permanently
// strand the connection with fewer than 3 streams opened and this
// function never trying again on a later poll(), since open_stream()
// mints a fresh ID on every call and is not itself safe to retry
// blindly. Gating per-stream on its own optional ID makes a partial
// failure naturally resumable: already-opened streams are never reopened,
// and only the ones still missing are retried next time.
fn (mut h H3Conn) open_own_streams_if_ready() ! {
	if !h.established() {
		return
	}
	if h.own_control_stream_id == none {
		control_id := h.qc.open_stream(false)!
		h.own_control_stream_id = control_id
		mut control_bytes := encode_h3_control_stream_header()!
		control_bytes << encode_settings_frame(h.own_settings)!
		h.qc.write_stream(control_id, control_bytes, false)!
	}
	if h.own_qpack_encoder_stream_id == none {
		enc_id := h.qc.open_stream(false)!
		h.own_qpack_encoder_stream_id = enc_id
		mut enc_bytes := encode_qpack_encoder_stream_header()!
		// Flush anything apply_peer_settings buffered before this stream
		// existed (H3Conn.pending_own_encoder_instructions' own doc
		// comment) -- appended after the stream-type header but in the
		// SAME write, so it can never land as a separate, differently-
		// ordered write relative to the header it must follow.
		enc_bytes << h.pending_own_encoder_instructions
		h.pending_own_encoder_instructions = []u8{}
		h.qc.write_stream(enc_id, enc_bytes, false)!
	}
	if h.own_qpack_decoder_stream_id == none {
		dec_id := h.qc.open_stream(false)!
		h.own_qpack_decoder_stream_id = dec_id
		h.qc.write_stream(dec_id, encode_qpack_decoder_stream_header()!, false)!
	}
}

// drain_known_peer_streams reads and processes any new bytes on every
// peer stream this connection currently knows about: unclassified uni
// streams (attempt classification), the peer's control/QPACK streams
// (dispatch to their dedicated handlers, h3_control_stream.v/h3_qpack_
// streams.v), and every open request stream (h3_request_stream.v's state
// machine via dispatch_request_stream_frames).
fn (mut h H3Conn) drain_known_peer_streams(mut result H3PollResult) ! {
	// Snapshot the key list before iterating: pump_pending_uni_header can
	// delete from pending_peer_uni_headers as a stream gets classified,
	// which V does not guarantee is safe to do while ranging over the same
	// map directly.
	for stream_id in h.pending_peer_uni_headers.keys() {
		h.pump_pending_uni_header(stream_id)!
	}

	if control_id := h.peer_control_stream_id {
		h.drive_peer_control_stream(control_id, mut result)!
	}
	if enc_id := h.peer_qpack_encoder_stream_id {
		h.drive_peer_qpack_encoder_stream(enc_id, mut result)!
	}
	if dec_id := h.peer_qpack_decoder_stream_id {
		h.drive_peer_qpack_decoder_stream(dec_id)!
	}
	// ignored_peer_streams (push/reserved/unknown uni streams) are
	// deliberately never read again -- see the field's own doc comment; no
	// loop over it belongs here at all.
	for stream_id in h.request_streams.keys() {
		if stream_id in h.dead_request_streams {
			continue
		}
		h.dispatch_request_stream_frames(stream_id, mut result)!
	}
	h.retry_blocked_sections(mut result)!
}

// pump_pending_uni_header reads any new bytes on a not-yet-classified
// peer uni stream and attempts to complete its header. Once classified,
// routes the stream into the right typed slot (erroring, per RFC 9114
// §6.2.1/RFC 9204's own uniqueness rule, if it is a SECOND control/QPACK-
// encoder/QPACK-decoder stream) and forwards any bytes that arrived past
// the header to that stream's real handler immediately, rather than
// waiting for the next poll() cycle to notice them.
fn (mut h H3Conn) pump_pending_uni_header(stream_id u64) ! {
	mut buf := h.pending_peer_uni_headers[stream_id] or { return }
	new_bytes := h.qc.read_stream(stream_id)!
	if new_bytes.len > 0 {
		buf << new_bytes
	}
	// RFC 9114 §6.2.2 permits only servers to initiate push streams. Reject
	// one from a client as soon as its Stream Type varint is complete; waiting
	// for the following Push ID would needlessly retain attacker-controlled
	// header bytes for a stream that can never be valid in the server role.
	if h.is_server_role() {
		raw_type, _ := decode_varint(buf) or {
			h.pending_peer_uni_headers[stream_id] = buf
			return
		}
		if raw_type == h3_push_stream_type {
			h.pending_peer_uni_headers.delete(stream_id)
			return error_with_code('h3: a client cannot initiate a push stream', int(H3ErrorCode.stream_creation_error))
		}
	}
	kind, consumed := classify_peer_uni_stream_header(buf) or {
		// Only a genuine "still not enough bytes for even the type
		// varint (plus, for a push stream, its Push ID)" case reaches
		// here -- checked AFTER attempting classification, not before:
		// RFC 9114 places no requirement that a stream's type header
		// arrive in its own STREAM frame separate from whatever legal
		// payload follows it (SETTINGS, QPACK instructions, ...), so a
		// real peer writing its header and immediately-following data in
		// ONE write is completely normal, RFC-compliant behavior, not a
		// slow/malicious peer trickling a header in byte by byte. Gating
		// the length cap on a FAILED classification (rather than on raw
		// buf.len regardless of outcome) means a fully-classifiable
		// buffer plus a large legitimate payload afterward is never
		// mistaken for one still stuck incomplete. Confirmed against
		// real interop: Google's and http3.is's QUIC stacks write the
		// entire control-stream header + SETTINGS frame as one 45-byte
		// STREAM frame -- classification succeeds instantly on byte 0,
		// but the OLD unconditional buf.len check (evaluated before ever
		// trying to classify) rejected it outright as "sent more than 32
		// bytes without completing its header," when the header itself
		// was one byte. Cloudflare's own stack happens to write a
		// smaller first STREAM frame, which is why this bug never
		// reproduced against it.
		if u64(buf.len) > max_h3_uni_stream_header_buffered_bytes {
			return error_with_code('h3: peer unidirectional stream ${stream_id} sent more than ${max_h3_uni_stream_header_buffered_bytes} bytes without completing its type header', int(H3ErrorCode.general_protocol_error))
		}
		h.pending_peer_uni_headers[stream_id] = buf
		return
	}
	rest := buf[consumed..].clone()
	h.pending_peer_uni_headers.delete(stream_id)

	match kind.group {
		.qpack {
			h.qpack_stream_registry.note_stream_opened(kind.q_kind) or {
				return error_with_code('h3: ${err.msg()}', int(H3ErrorCode.stream_creation_error))
			}
			match kind.q_kind {
				.encoder {
					h.peer_qpack_encoder_stream_id = stream_id
					h.peer_qpack_encoder_buf << rest
				}
				.decoder {
					h.peer_qpack_decoder_stream_id = stream_id
					h.peer_qpack_decoder_buf << rest
				}
			}
		}
		.h3 {
			match kind.h3_kind {
				.control {
					if h.peer_control_stream_id != none {
						return error_with_code('h3: peer opened a second control stream', int(H3ErrorCode.stream_creation_error))
					}
					h.peer_control_stream_id = stream_id
					h.peer_control_decoder.push(rest)
				}
				.push, .reserved, .unknown {
					// RFC 9114 §6.2/§6.2.3/§9: never an error. A v1 client never
					// authorizes push (see this file's module doc comment), so a
					// push stream is exactly as inert to us as a genuinely
					// unrecognized type.
					h.ignored_peer_streams[stream_id] = true
				}
			}
		}
	}
}

// require_valid_frame_for_role rejects any frame RFC 9114 §7 Table 1 does
// not permit on a stream playing `role` (is_h3_frame_valid_on_stream,
// Phase 10) as a CONNECTION error -- mirrors how a malformed frame
// envelope from H3FrameDecoder.next() is always connection-scoped (its own
// doc comment): a wrong-frame-type-for-this-role violation reflects a
// fundamental confusion about what the peer thinks this stream is, not a
// fault isolated to one request/response exchange.
fn (mut h H3Conn) require_valid_frame_for_role(frame H3Frame, role H3StreamRole) ! {
	if !is_h3_frame_valid_on_stream(frame, role) {
		return error_with_code('h3: frame type is not valid for this stream role', int(H3ErrorCode.frame_unexpected))
	}
}

// -----------------------------------------------------------------------
// Request-stream API (queue-now-drain-later, mirroring QuicConn's own
// open_stream/write_stream/read_stream shape). Field lines only -- no
// HTTP-semantic awareness; pseudo-headers are just ordinary QpackFieldLine
// entries, matching QPACK's own lack of a separate pseudo-header concept.
// net.http (Phase 12d) owns turning a Request/Response into/out of these.
// -----------------------------------------------------------------------

// open_request_stream opens a new client-initiated bidirectional request
// stream and begins tracking its response message-framing state. CLIENT role
// only -- RFC 9114 §6.1 request streams are always client-initiated, so a
// server has no legal use for opening one of its own; it answers on whichever
// stream ID the PEER opened instead (send_response_headers/send_response_data).
pub fn (mut h H3Conn) open_request_stream() !u64 {
	if h.is_server_role() {
		return error('h3: open_request_stream is client-role only -- a server answers on the stream the peer opened (RFC 9114 §6.1)')
	}
	stream_id := h.qc.open_stream(true)!
	h.request_streams[stream_id] = new_h3_request_stream_state()
	h.request_decoders[stream_id] = new_h3_request_stream_reader()
	return stream_id
}

// send_request_headers QPACK-encodes `lines` and queues the resulting
// HEADERS frame onto `stream_id` (opened via open_request_stream). Errors
// if this connection's own QPACK encoder stream has not been opened yet
// (open_own_streams_if_ready runs once this connection reaches
// .established) -- calling this any earlier would silently drop any new
// dynamic-table-insert instructions QPACK needs to send alongside the
// field section, corrupting the peer's mirrored table without it ever
// knowing an insertion happened.
pub fn (mut h H3Conn) send_request_headers(stream_id u64, lines []QpackFieldLine, fin bool) ! {
	enc_id := h.own_qpack_encoder_stream_id or {
		return error('h3: cannot send request headers before this connection has opened its own QPACK encoder stream (wait for established())')
	}

	encoded := h.qpack_encoder.encode_field_section(stream_id, lines)!
	if encoded.encoder_instructions.len > 0 {
		h.qc.write_stream(enc_id, encoded.encoder_instructions, false)!
	}
	frame_bytes := encode_headers_frame(encoded.field_section)!
	h.qc.write_stream(stream_id, frame_bytes, fin)!
}

// send_request_data queues a DATA frame onto `stream_id`.
pub fn (mut h H3Conn) send_request_data(stream_id u64, data []u8, fin bool) ! {
	frame_bytes := encode_data_frame(data)!
	h.qc.write_stream(stream_id, frame_bytes, fin)!
}

// send_response_headers is the SERVER-role counterpart of
// send_request_headers, for `stream_id` a PEER opened (an incoming request)
// rather than one this endpoint opened itself. Functionally identical --
// QPACK-encoding a field section and queuing it as a HEADERS frame doesn't
// care which endpoint opened the stream it's writing to -- this exists as a
// separately named entry point purely so a server caller's own code reads as
// "sending a response", not "sending a request" onto a stream it never opened.
pub fn (mut h H3Conn) send_response_headers(stream_id u64, lines []QpackFieldLine, fin bool) ! {
	h.send_request_headers(stream_id, lines, fin)!
}

// send_response_data is send_request_data's identical server-role
// counterpart -- see send_response_headers' own doc comment.
pub fn (mut h H3Conn) send_response_data(stream_id u64, data []u8, fin bool) ! {
	h.send_request_data(stream_id, data, fin)!
}

// -----------------------------------------------------------------------
// Request-stream response dispatch
// -----------------------------------------------------------------------

// set_request_read_paused suspends or resumes reads on one request stream.
// While paused, polling still drives other streams and connection timers.
pub fn (mut h H3Conn) set_request_read_paused(stream_id u64, paused bool) {
	mut decoder := h.request_decoders[stream_id] or { return }
	decoder.paused = paused
}

// dispatch_request_stream_frames reads any new bytes on `stream_id` and
// takes every item its H3RequestStreamReader can give from them. DATA
// payload is handed on as it arrives, one response_data event per
// non-empty piece; unknown frames are dropped by the reader. HEADERS and
// PUSH_PROMISE are read whole, up to max_h3_request_headers_frame_payload,
// and drive both h3_request_stream.v's message-framing state machine and
// QPACK field-section decoding. A larger HEADERS or PUSH_PROMISE, a
// message-framing failure, or a QPACK decompression failure on THIS
// stream is request-scoped (RFC 9204 §2.2.3 explicitly calls a
// field-section decode failure "a stream error of type
// QPACK_DECOMPRESSION_FAILED" -- QPACK's dynamic table is mutated only by
// separate encoder-stream instructions, already applied independently, so
// a decode failure on one section does not desync it the way an HPACK
// failure would) -- reported as a request_error event and the stream
// marked dead. A frame type that is not allowed on a request stream is
// returned as a connection error of type H3_FRAME_UNEXPECTED.
fn (mut h H3Conn) dispatch_request_stream_frames(stream_id u64, mut result H3PollResult) ! {
	mut decoder := h.request_decoders[stream_id] or { return }
	if decoder.paused { return }
	new_bytes := h.qc.read_stream(stream_id)!
	if new_bytes.len > 0 {
		decoder.push(new_bytes)
	}
	for {
		decoded := decoder.next_with_data_limit(h.max_inbound_data_frame_payload) or {
			if err.code() != int(H3ErrorCode.excessive_load) {
				return err
			}
			h.fail_request_stream(stream_id, H3ErrorCode.excessive_load.code(), err.msg(), mut
				result)
			return
		}
		if !decoded.has_item {
			break
		}
		if decoded.is_data {
			if decoded.data_start {
				mut state := h.request_streams[stream_id] or { return }
				if h.is_server_role() && state.phase() == .awaiting_response_headers
					&& h.has_blocked_section_for(stream_id) {
					state.note_data_behind_blocked_headers() or {
						h.fail_request_stream(stream_id, u64(err.code()), err.msg(), mut result)
						return
					}
				} else {
					state.note_frame_kind(false, true) or {
						h.fail_request_stream(stream_id, u64(err.code()), err.msg(), mut result)
						return
					}
				}
			}
			if decoded.data.len > 0 {
				result.events << H3Event{
					kind:      if h.is_server_role() {
						H3EventKind.request_data
					} else {
						H3EventKind.response_data
					}
					stream_id: stream_id
					data:      decoded.data
				}
			}
			continue
		}
		h.require_valid_frame_for_role(decoded.frame, .request)!
		match decoded.frame {
			PushPromiseFrame {
				if h.is_server_role() {
					return error_with_code('h3: a client cannot send PUSH_PROMISE', int(H3ErrorCode.frame_unexpected))
				}
				// Table-1-legal on a request stream, but v1 never authorizes
				// push -- request-scoped here (tied to this one exchange),
				// unlike the identical rejection on the control stream, which
				// is connection-scoped (MAX_PUSH_ID there implies a peer that
				// may be confused about push in general, not just this
				// request). Server role has already returned the mandatory
				// connection-level FRAME_UNEXPECTED error above.
				h.fail_request_stream(stream_id, H3ErrorCode.id_error.code(), 'push is never authorized by this client', mut result)
				return
			}
			HeadersFrame {
				mut state := h.request_streams[stream_id] or { return }
				initial_request_headers_blocked := h.is_server_role()
					&& state.phase() == .awaiting_response_headers
					&& h.has_blocked_section_for(stream_id)
				if initial_request_headers_blocked {
					state.note_trailers_behind_blocked_headers() or {
						h.fail_request_stream(stream_id, u64(err.code()), err.msg(), mut result)
						return
					}
					h.queue_blocked_section(stream_id, decoded.frame.encoded_field_section.clone(), true)!
					continue
				}
				is_trailers := state.phase() == .in_body
				state.note_frame_kind(true, false) or {
					h.fail_request_stream(stream_id, u64(err.code()), err.msg(), mut result)
					return
				}
				h.decode_or_queue_headers(stream_id, decoded.frame.encoded_field_section, is_trailers, mut result)!
			}
			else {
				// H3RequestStreamReader hands on DATA as data items and
				// drops unknown frames itself, so only HEADERS and
				// PUSH_PROMISE reach this match.
			}
		}
	}
	h.finalize_request_stream_if_done(stream_id, mut result)!
}

// decode_or_queue_headers attempts to QPACK-decode one HEADERS frame's
// field section; queues it (BlockedFieldSection) instead of delivering it
// if QPACK reports the section blocked (RFC 9204 §2.1.2/§2.2.1).
fn (mut h H3Conn) decode_or_queue_headers(stream_id u64, buf []u8, is_trailers bool, mut result H3PollResult) ! {
	decoded := h.qpack_decoder.decode_field_section(stream_id, buf) or {
		if err.code() == int(H3ErrorCode.excessive_load) {
			h.fail_request_stream(stream_id, H3ErrorCode.excessive_load.code(), err.msg(), mut result)
			return
		}
		h.fail_request_stream(stream_id, u64(err.code()), err.msg(), mut result)
		return
	}
	if decoded.blocked {
		h.queue_blocked_section(stream_id, buf, is_trailers)!
		return
	}
	h.deliver_decoded_headers(stream_id, decoded, is_trailers, mut result)!
}

// h3_blocked_field_section_budget_allows reports whether another encoded
// field section fits without overflowing the connection-wide retention cap.
fn h3_blocked_field_section_budget_allows(retained u64, incoming u64) bool {
	return retained <= max_h3_blocked_field_section_bytes
		&& incoming <= max_h3_blocked_field_section_bytes - retained
}

// queue_blocked_section retains one QPACK-blocked field section while
// enforcing both this endpoint's advertised distinct-stream limit and a
// separate aggregate byte budget.
fn (mut h H3Conn) queue_blocked_section(stream_id u64, buf []u8, is_trailers bool) ! {
	if !h.has_blocked_section_for(stream_id) {
		mut blocked_streams := u64(0)
		mut seen := map[u64]bool{}
		for section in h.blocked_sections {
			if section.stream_id !in seen {
				seen[section.stream_id] = true
				blocked_streams++
			}
		}
		if blocked_streams >= h.own_qpack_blocked_streams {
			return error_with_code('qpack: blocked field section exceeds the advertised ${h.own_qpack_blocked_streams}-stream limit', int(QpackErrorCode.decompression_failed))
		}
	}
	mut retained := u64(0)
	for section in h.blocked_sections {
		section_len := u64(section.buf.len)
		if !h3_blocked_field_section_budget_allows(retained, section_len) {
			return error_with_code('qpack: blocked field sections exceed the ${max_h3_blocked_field_section_bytes}-byte retention limit', int(QpackErrorCode.decompression_failed))
		}
		retained += section_len
	}
	if !h3_blocked_field_section_budget_allows(retained, u64(buf.len)) {
		return error_with_code('qpack: blocked field sections exceed the ${max_h3_blocked_field_section_bytes}-byte retention limit', int(QpackErrorCode.decompression_failed))
	}
	h.blocked_sections << BlockedFieldSection{
		stream_id:   stream_id
		buf:         buf
		is_trailers: is_trailers
	}
}

// deliver_decoded_headers relays a successfully decoded field section's
// resulting decoder-stream bytes (a Section Acknowledgment, if any -- see
// QpackDecoder.decode_field_section's own doc comment for when one is
// produced) and emits the matching H3Event.
//
// A `!is_trailers` block (a response-headers CANDIDATE -- the first HEADERS
// this stream has seen, or another one arriving while still awaiting the
// final response) is inspected for RFC 9110 §15.2's 1xx informational
// range: a well-formed 1xx :status is discarded here entirely (this v1
// client has no Expect:100-continue/early-hints support to hand it to) and
// the stream's phase is left unchanged, so the NEXT HEADERS block -- final
// or another interim one -- is still treated as a response-headers
// candidate rather than trailers. Only once a non-1xx (or malformed/
// missing, left for net.http's own :status validation to reject) status is
// seen does this advance the phase and emit `.response_headers`. Mirrors
// h2_mux_conn.v's identical "discard 1xx, keep waiting for the real
// response" handling for HTTP/2.
fn (mut h H3Conn) deliver_decoded_headers(stream_id u64, decoded QpackDecodeFieldSectionResult, is_trailers bool, mut result H3PollResult) ! {
	if decoded.decoder_instructions.len > 0 {
		if dec_id := h.own_qpack_decoder_stream_id {
			h.qc.write_stream(dec_id, decoded.decoder_instructions, false)!
		}
	}
	is_server := h.is_server_role()
	if !is_trailers && !is_server && h3_status_is_informational(decoded.lines) {
		return
	}
	if !is_trailers {
		mut state := h.request_streams[stream_id] or { return }
		state.note_final_response_headers()
	}
	result.events << H3Event{
		kind:      if is_trailers {
			if is_server { H3EventKind.request_trailers } else { H3EventKind.response_trailers }
		} else {
			if is_server { H3EventKind.request_headers } else { H3EventKind.response_headers }
		}
		stream_id: stream_id
		headers:   decoded.lines
	}
}

// h3_status_is_informational reports whether `lines` carries a well-formed
// RFC 9110 §15.2 1xx informational :status (100-199). A missing or
// malformed :status is deliberately NOT treated as informational -- it is
// left for net.http's own :status validation (h3_mux_conn.v's wait_
// response) to reject, matching this layer's existing division of labor
// (it never itself rejects a malformed :status).
fn h3_status_is_informational(lines []QpackFieldLine) bool {
	for f in lines {
		if f.name == ':status' {
			return f.value.len == 3 && f.value[0] == `1` && h3_value_all_digits(f.value)
		}
	}
	return false
}

fn h3_value_all_digits(s string) bool {
	if s.len == 0 {
		return false
	}
	for c in s {
		if c < `0` || c > `9` {
			return false
		}
	}
	return true
}

// retry_blocked_sections re-attempts every currently blocked field
// section -- called after every successful encoder-stream instruction
// application (h3_qpack_streams.v), since any one of them can be what
// finally satisfies a blocked section's Required Insert Count.
fn (mut h H3Conn) retry_blocked_sections(mut result H3PollResult) ! {
	if h.blocked_sections.len == 0 {
		return
	}
	mut still_blocked := []BlockedFieldSection{}
	mut resolved_streams := []u64{}
	mut blocked_initial_by_stream := map[u64]bool{}
	for section in h.blocked_sections {
		if section.stream_id in h.dead_request_streams {
			continue
		}
		if section.is_trailers && section.stream_id in blocked_initial_by_stream {
			still_blocked << section
			continue
		}
		decoded := h.qpack_decoder.decode_field_section(section.stream_id, section.buf) or {
			h.fail_request_stream(section.stream_id, u64(err.code()), err.msg(), mut result)
			continue
		}
		if decoded.blocked {
			still_blocked << section
			if !section.is_trailers {
				blocked_initial_by_stream[section.stream_id] = true
			}
			continue
		}
		h.deliver_decoded_headers(section.stream_id, decoded, section.is_trailers, mut result)!
		resolved_streams << section.stream_id
	}
	h.blocked_sections = still_blocked
	for stream_id in resolved_streams {
		h.finalize_request_stream_if_done(stream_id, mut result)!
	}
}

// finalize_request_stream_if_done checks whether `stream_id`'s receive
// side has reached a terminal condition (12a's QuicConn.stream_recv_
// status) AND every consequence of that has actually been drained --
// every already-arrived frame handled (at_frame_boundary())
// and no blocked field section still outstanding for it -- before
// reporting it done. A reset is always immediately terminal (nothing left
// to wait for); a FIN is only terminal once nothing is left pending.
fn (mut h H3Conn) finalize_request_stream_if_done(stream_id u64, mut result H3PollResult) ! {
	if stream_id in h.dead_request_streams {
		return
	}
	status := h.qc.stream_recv_status(stream_id) or { return }
	match status.state {
		.reset_received {
			h.fail_request_stream(stream_id, status.reset_error or {
				H3ErrorCode.request_cancelled.code()
			}, 'stream reset by peer', mut result)
		}
		.fin_received {
			// FIN can arrive before earlier STREAM data. Wait for reassembly
			// before deciding whether the final HTTP/3 frame is complete.
			stream := h.qc.streams.get(stream_id) or { return }
			// A QPACK retry can reach here while reads are paused and
			// reassembled bytes have yet to reach the frame decoder.
			if stream.recv.state == .size_known || stream.recv.reassembler.data().len > 0 {
				return
			}
			decoder := h.request_decoders[stream_id] or { return }
			if !decoder.at_frame_boundary() {
				// RFC 9114 section 7.1 requires a connection error on clean EOF.
				return error_with_code('h3: truncated frame on request stream ${stream_id}', int(H3ErrorCode.frame_error))
			}
			if h.has_blocked_section_for(stream_id) {
				return
			}
			mut state := h.request_streams[stream_id] or { return }
			if state.phase() == .done {
				return
			}
			if h.is_server_role() && state.phase() == .awaiting_response_headers {
				h.fail_request_stream(stream_id, H3ErrorCode.request_incomplete.code(), 'request stream ended before its initial HEADERS', mut result)
				return
			}
			state.note_fin()
			result.events << H3Event{
				kind:      if h.is_server_role() {
					H3EventKind.request_ended
				} else {
					H3EventKind.response_ended
				}
				stream_id: stream_id
			}
			// This stream will never be dispatched to again (note_fin is
			// terminal, and finalize_request_stream_if_done's own guards
			// above already require the receive side to be fully drained):
			// request_streams/request_decoders would otherwise grow with
			// the TOTAL number of requests ever opened on a long-lived
			// pooled connection, not the number currently in flight (see
			// fail_request_stream's identical pruning, and its own doc
			// comment, for the failure-path counterpart of this).
			h.request_streams.delete(stream_id)
			h.request_decoders.delete(stream_id)
		}
		.open {}
	}
}

// cancel_request stops receiving a response without closing other streams.
// Completion can race with cancellation on the requester's thread.
pub fn (mut h H3Conn) cancel_request(stream_id u64) ! {
	if stream_id !in h.request_streams { return }
	h.qc.stop_sending(stream_id, H3ErrorCode.request_cancelled.code())!
	// RFC 9204 section 2.2.2.2 also covers unread field sections.
	if h.own_qpack_max_table_capacity > 0 {
		if dec_id := h.own_qpack_decoder_stream_id {
			h.qc.write_stream(dec_id, encode_qpack_stream_cancellation(stream_id), false)!
		}
	}
	h.retire_request(stream_id)
}

fn (mut h H3Conn) fail_request_stream(stream_id u64, error_code u64, reason string, mut result H3PollResult) {
	h.retire_request(stream_id)
	result.events << H3Event{
		kind:       .request_error
		stream_id:  stream_id
		error_code: error_code
		reason:     reason
	}
}

fn (mut h H3Conn) retire_request(stream_id u64) {
	h.dead_request_streams[stream_id] = true
	mut kept := []BlockedFieldSection{}
	for section in h.blocked_sections {
		if section.stream_id != stream_id {
			kept << section
		}
	}
	h.blocked_sections = kept
	// request_streams/request_decoders would otherwise grow with the total
	// number of requests ever opened on a long-lived pooled connection, not
	// the number currently in flight -- see the identical pruning (and this
	// same reasoning) in finalize_request_stream_if_done's success path.
	// dead_request_streams itself is NOT deleted here (unlike these two):
	// the peer may still legally send more STREAM frames for `stream_id`
	// after this call (even after sending STOP_SENDING), and
	// drain_known_peer_streams/retry_blocked_sections/finalize_request_
	// stream_if_done all rely on membership here to keep ignoring those --
	// deleting it now would let a same-poll-cycle re-entry into
	// finalize_request_stream_if_done (from dispatch_request_stream_frames
	// falling through after this call, e.g. via decode_or_queue_headers)
	// double-fail this same stream. prune_terminal_dead_streams() removes
	// the entry once the QUIC layer confirms no further frames can ever
	// arrive for it, bounding this map instead of leaving it permanent.
	h.request_streams.delete(stream_id)
	h.request_decoders.delete(stream_id)
}

// prune_terminal_dead_streams drops any dead_request_streams entry whose
// underlying QUIC receive side has itself reached a terminal state
// (reset_recvd/reset_read or size_known/data_recvd/data_read): once that
// has happened, the transport guarantees no further STREAM frames for that
// ID can ever arrive (RFC 9000 -- a stream ID is never reused within a
// connection), so this layer no longer needs to remember it was locally
// failed. Runs once per drive() cycle, strictly after drain_known_peer_
// streams/retry_blocked_sections have both finished processing this
// cycle's frames -- never mid-dispatch, so it cannot retire an ID out from
// under fail_request_stream's own same-poll-cycle reentrancy guard in
// finalize_request_stream_if_done. Bounds dead_request_streams to the
// number of failed streams the peer hasn't finished draining yet, instead
// of the total ever failed over the connection's lifetime (see fail_
// request_stream's own doc comment for why the entry can't just be
// deleted immediately on failure). If the QUIC layer has no record of the
// ID at all (stream_recv_status returns none), the entry is left alone
// rather than guessed at -- a rare, harmless conservative miss, not a
// correctness risk.
fn (mut h H3Conn) prune_terminal_dead_streams() {
	mut terminal := []u64{}
	for stream_id, _ in h.dead_request_streams {
		status := h.qc.stream_recv_status(stream_id) or { continue }
		if status.state == .reset_received || status.state == .fin_received {
			terminal << stream_id
		}
	}
	for stream_id in terminal {
		h.dead_request_streams.delete(stream_id)
	}
}

// has_blocked_section_for reports whether any queued blocked field
// section still belongs to `stream_id`.
fn (h &H3Conn) has_blocked_section_for(stream_id u64) bool {
	for section in h.blocked_sections {
		if section.stream_id == stream_id {
			return true
		}
	}
	return false
}
