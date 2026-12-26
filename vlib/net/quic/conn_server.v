module quic

// A server confirms the handshake by verifying its peer's Finished. A client
// waits for an explicit HANDSHAKE_DONE as well (RFC 9001 section 4.1.2).
fn (c &QuicConn) is_handshake_confirmed() bool {
	if c.role == .server {
		return c.handshake_completion.is_complete()
	}
	return c.handshake_completion.is_confirmed()
}

fn (c &QuicConn) own_handshake_keys() ?QuicPacketProtectionKeys {
	if c.role == .server {
		return c.handshake_keys_server
	}
	return c.handshake_keys_client
}

fn (c &QuicConn) peer_transport_parameters() QuicTransportParameters {
	if h := c.handshake {
		return h.peer_transport_parameters
	}
	if h := c.server_handshake {
		return h.peer_transport_parameters
	}
	return QuicTransportParameters{}
}

// Capacity must be checked before consuming pending data or advancing the
// packet number. Bound both CIDs at 20 bytes, the length and token length
// at eight bytes, and the packet number at four. Account actual bytes once
// the packet has been built. Only validated peers receive 1-RTT packets.
fn (c &QuicConn) can_send_datagram(space QuicPacketNumberSpace, payload_len int) bool {
	if c.role == .client || c.amplification.is_validated() {
		return true
	}
	if space == .application_data {
		return false
	}
	mut bound := payload_len + 1 + 4 + 2 * (1 + 20) + 8 + 4 + aead_tag_len
	if space == .initial {
		bound += 8 + c.token.len
		// Padding can grow the length varint from one byte to two.
		if bound < min_initial_datagram_size + 1 {
			bound = min_initial_datagram_size + 1
		}
	}
	return u64(bound) <= c.amplification.available_to_send()
}

fn (mut c QuicConn) dispatch_server_handshake_message(space QuicPacketNumberSpace, msg HandshakeMessage, framed []u8) ! {
	if mut hs := c.server_handshake {
		if hs.state() == .wait_finished {
			if space != .handshake {
				return handshake_error(.unexpected_message, 'quic: expected Finished at Handshake level')
			}
			hs.process_finished(msg, framed)!
			c.handshake_completion.mark_peer_finished_verified()
			return
		}
		if hs.state() != .wait_client_hello2 || space != .initial {
			return handshake_error(.unexpected_message, 'quic: unexpected message after server handshake')
		}
		params := c.server_accept_params or { return error('quic: missing server handshake parameters') }
		next, flight := hs.process_client_hello2(msg, framed, params)!
		hs.free()
		c.install_server_flight(next, flight)!
		return
	}
	if space != .initial {
		return handshake_error(.unexpected_message, 'quic: expected ClientHello at Initial level')
	}
	params := c.server_accept_params or { return error('quic: missing server handshake parameters') }
	hs, reply := Tls13ServerHandshake.start(msg, framed, params)!
	match reply {
		HelloRetryRequestFlight {
			c.server_handshake = hs
			c.pending_initial_crypto = reply.hello_retry_request
		}
		ServerHandshakeFlight {
			c.install_server_flight(hs, reply)!
		}
	}
}

fn (mut c QuicConn) install_server_flight(hs &Tls13ServerHandshake, flight ServerHandshakeFlight) ! {
	c.server_handshake = hs
	c.server_accept_params = none
	peer := hs.peer_transport_parameters
	scid := peer.initial_source_connection_id or {
		return transport_parameter_error('quic: missing client initial_source_connection_id')
	}
	if scid != c.peer_scid {
		return transport_parameter_error('quic: client initial_source_connection_id differs from its first Initial SCID')
	}
	c.handshake_keys_client = derive_packet_protection_keys(flight.handshake_secrets.client_secret)!
	c.handshake_keys_server = derive_packet_protection_keys(flight.handshake_secrets.server_secret)!
	c.app_write_keys = derive_packet_protection_keys(flight.application_secrets.server_secret)!
	c.app_write_secret = flight.application_secrets.server_secret.clone()
	c.app_read_keys = new_key_update_state(flight.application_secrets.client_secret)!
	c.server_negotiated_alpn = flight.negotiated_alpn
	c.pending_initial_crypto = flight.server_hello
	c.pending_handshake_crypto = flight.handshake_messages
	c.conn_send_window.raise_limit(peer.initial_max_data or { u64(0) })
	c.peer_max_streams_bidi = peer.initial_max_streams_bidi or { u64(0) }
	c.peer_max_streams_uni = peer.initial_max_streams_uni or { u64(0) }
}
