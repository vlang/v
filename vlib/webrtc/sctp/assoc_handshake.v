module sctp

import time
import webrtc.internal.randutil

// Association establishment and teardown (RFC 4960 section 5).
//
// The four-way handshake exists because SCTP runs over an unauthenticated
// datagram transport in the general case: the server commits no memory until
// the client echoes a cookie proving it can receive at its claimed address.
// Over DTLS the peer is already authenticated, so the exchange is mostly
// ceremony here - but a peer that expects it will not proceed without it.

// connect establishes the association and blocks until it is usable.
pub fn (mut a Association) connect(timeout time.Duration) ! {
	a.mu.lock()
	if a.closed || a.threads.len > 0 || a.state != .closed {
		state := a.state
		a.mu.unlock()
		return AssociationError{
			reason: .wrong_state
			detail: 'the association is already ${state}'
		}
	}
	is_client := a.is_client
	a.threads << spawn a.run()
	a.mu.unlock()

	if is_client {
		a.send_init()!
	}

	deadline := time.now().add(timeout)
	for time.now() < deadline {
		state := a.state()
		match state {
			.established {
				return
			}
			.aborted {
				a.mu.lock()
				reason := a.abort_reason
				a.mu.unlock()
				return AssociationError{
					reason: .aborted
					detail: if reason != '' { reason } else { 'the association was aborted' }
				}
			}
			.closed {
				a.mu.lock()
				torn_down := a.torn_down
				reason := a.abort_reason
				a.mu.unlock()
				if torn_down {
					return AssociationError{
						reason: .closed
						detail: if reason != '' {
							reason
						} else {
							'the association closed while connecting'
						}
					}
				}
			}
			else {}
		}

		time.sleep(5 * time.millisecond)
	}
	return AssociationError{
		reason: .timed_out
		detail: 'the association did not establish within ${timeout.milliseconds()}ms'
	}
}

// send_init sends the first chunk of the handshake.
fn (mut a Association) send_init() ! {
	a.mu.lock()
	defer {
		a.mu.unlock()
	}
	if a.closed {
		return AssociationError{
			reason: .closed
			detail: 'the association closed before INIT'
		}
	}
	init := Init{
		initiate_tag:               a.my_verification_tag
		advertised_receiver_window: a.my_receive_window
		outbound_streams:           a.config.streams
		inbound_streams:            a.config.streams
		initial_tsn:                a.my_next_tsn
		// Advertising partial reliability up front is what lets a data channel
		// later use maxRetransmits; a peer that does not answer in kind simply
		// gets reliable delivery.
		parameters:                 a.negotiated_parameters()
	}
	a.set_state(.cookie_wait)

	// An INIT is sent with a zero verification tag: the peer has not told us
	// its tag yet, and this is the packet that asks for it.
	a.send_chunks(0, [
		RawChunk{
			typ:   u8(ChunkType.init)
			value: init.marshal()!
		},
	])!
}

// handle_init answers a peer's INIT. The caller must hold the mutex.
fn (mut a Association) handle_init(init Init) ! {
	if a.state !in [.closed, .cookie_wait] {
		return
	}
	// A cookie the peer must echo back. RFC 4960 makes this a self-contained
	// authenticated blob so a server can stay stateless under flood; here the
	// association already exists behind an authenticated DTLS connection with
	// exactly one peer, so a remembered random value gives the same guarantee
	// without the machinery.
	a.cookie = randutil.bytes(32)!

	a.peer_verification_tag = init.initiate_tag
	a.peer_receive_window = init.advertised_receiver_window
	a.negotiate_extensions(init)
	// Everything below the peer's initial TSN counts as already received, so
	// the first data chunk closes the gap rather than opening one.
	a.last_received_tsn = init.initial_tsn - 1

	ack := Init{
		initiate_tag:               a.my_verification_tag
		advertised_receiver_window: a.my_receive_window
		outbound_streams:           min_u16(a.config.streams, init.inbound_streams)
		inbound_streams:            min_u16(a.config.streams, init.outbound_streams)
		initial_tsn:                a.my_next_tsn
		parameters:                 a.negotiated_parameters_with_cookie()
	}

	a.queue_outbound(RawChunk{
		typ:   u8(ChunkType.init_ack)
		value: ack.marshal()!
	})
}

// handle_init_ack completes the client's half of the handshake.
fn (mut a Association) handle_init_ack(init Init) ! {
	if a.state != .cookie_wait {
		// A duplicate INIT_ACK for a handshake already past this point.
		return
	}
	cookie := init.state_cookie() or {
		a.abort('the INIT_ACK carried no state cookie')
		return AssociationError{
			reason: .protocol
			detail: 'the INIT_ACK carried no state cookie'
		}
	}

	a.peer_verification_tag = init.initiate_tag
	a.peer_receive_window = init.advertised_receiver_window
	a.negotiate_extensions(init)
	a.last_received_tsn = init.initial_tsn - 1
	a.set_state(.cookie_echoed)

	a.queue_outbound(RawChunk{
		typ:   u8(ChunkType.cookie_echo)
		value: cookie
	})
}

// handle_cookie_echo completes the server's half.
fn (mut a Association) handle_cookie_echo(value []u8) ! {
	if a.cookie.len == 0 {
		return AssociationError{
			reason: .protocol
			detail: 'a COOKIE_ECHO arrived before any INIT'
		}
	}
	// The comparison is not constant-time on purpose: the cookie is not a
	// secret that survives the handshake, and both ends are already
	// authenticated by DTLS. What it stops is a stale or misdirected echo, not
	// an attacker who can already read the connection.
	if value != a.cookie {
		a.abort('the COOKIE_ECHO did not match the cookie we issued')
		return AssociationError{
			reason: .protocol
			detail: 'the COOKIE_ECHO did not match'
		}
	}

	a.queue_outbound(RawChunk{
		typ: u8(ChunkType.cookie_ack)
	})
	a.set_state(.established)
	a.log.info('association established as ${a.role()}')
}

// handle_cookie_ack is the last message of the handshake.
fn (mut a Association) handle_cookie_ack() {
	if a.state != .cookie_echoed {
		return
	}
	a.set_state(.established)
	a.log.info('association established as ${a.role()}')
}

// shutdown closes the association gracefully, letting data already queued be
// delivered first (RFC 4960 section 9.2).
pub fn (mut a Association) shutdown(timeout time.Duration) ! {
	a.mu.lock()
	if a.state != .established {
		a.mu.unlock()
		a.close()
		return
	}
	a.set_state(.shutdown_pending)
	a.mu.unlock()

	deadline := time.now().add(timeout)
	for time.now() < deadline {
		state := a.state()
		if state == .closed || state == .aborted {
			break
		}
		time.sleep(5 * time.millisecond)
	}
	a.close()
}

// abort tears the association down and tells the peer why. The caller must hold
// the mutex.
fn (mut a Association) abort(reason string) {
	if a.state == .aborted || a.state == .closed {
		return
	}
	a.log.warn('aborting: ${reason}')
	a.abort_reason = reason

	mut causes := []ErrorCause{}
	causes << ErrorCause{
		code:  cause_user_initiated_abort
		value: reason.bytes()
	}
	if body := marshal_error_causes(causes) {
		a.queue_outbound(RawChunk{
			typ:   u8(ChunkType.abort)
			value: body
		})
	}
	a.set_state(.aborted)
}

// close shuts the association down immediately, without waiting for the peer.
pub fn (mut a Association) close() {
	a.mu.lock()
	if a.closed {
		a.mu.unlock()
		return
	}
	if a.state == .established {
		// An immediate close can't wait for the SHUTDOWN exchange. Send
		// ABORT alone before DTLS goes away (RFC 4960 sections 3.3.7 and 9.1).
		if body := marshal_error_causes([ErrorCause{ code: cause_user_initiated_abort }]) {
			a.send_chunks_locked(a.peer_verification_tag, [RawChunk{
				typ:   u8(ChunkType.abort)
				value: body
			}])
		}
	}
	a.closed = true
	a.torn_down = true
	if a.state != .aborted {
		a.set_state(.closed)
	}
	a.mu.unlock()

	a.delivered.close()
	for handle in a.threads {
		handle.wait()
	}
	a.mu.lock()
	a.threads.clear()
	a.mu.unlock()
}

fn min_u16(a u16, b u16) u16 {
	return if a < b { a } else { b }
}

fn (mut a Association) negotiate_extensions(init Init) {
	a.resets.enabled = init.supports_extension(.reconfig)
	a.resets.expected = init.initial_tsn
	a.resets.next = a.my_next_tsn
	a.interleaving = a.config.message_interleaving && init.supports_extension(.i_data)
	a.peer_supports_forward_tsn = if a.interleaving {
		init.supports_extension(.i_forward_tsn)
	} else {
		init.supports_forward_tsn()
	}
}

fn (a &Association) negotiated_parameters() []Parameter {
	mut out := []Parameter{}
	mut extensions := [u8(ChunkType.reconfig)]
	if a.config.partial_reliability {
		out << Parameter{
			typ: param_forward_tsn_supported
		}
		extensions << u8(ChunkType.forward_tsn)
	}
	if a.config.message_interleaving {
		extensions << u8(ChunkType.i_data)
		if a.config.partial_reliability {
			extensions << u8(ChunkType.i_forward_tsn)
		}
	}
	out << Parameter{
		typ:   param_supported_extensions
		value: extensions
	}
	return out
}

// negotiated_parameters_with_cookie is the same for an INIT ACK, which must
// also carry the state cookie.
fn (a &Association) negotiated_parameters_with_cookie() []Parameter {
	mut out := [
		Parameter{
			typ:   param_state_cookie
			value: a.cookie
		},
	]
	out << a.negotiated_parameters()
	return out
}
