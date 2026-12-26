module dtls

import crypto.ecdsa
import webrtc.srtp

// Building and applying the individual handshake messages: the key exchange,
// the signatures that authenticate it, and the parameter negotiation.

// local_ecdh_point returns our ephemeral public key as an uncompressed point.
fn (c &Conn) local_ecdh_point() ![]u8 {
	point := c.ecdh_public.uncompressed_bytes() or {
		return ConnError{
			reason: .handshake_failure
			detail: 'encoding the ephemeral public key: ${err.msg()}'
		}
	}
	return point
}

// build_client_hello assembles our offer. The cookie is empty on the first
// hello and echoes the server's HelloVerifyRequest on the second.
fn (mut c Conn) build_client_hello(cookie []u8) !ClientHello {
	mut extensions := [
		Extension(SupportedGroups{
			curves: [NamedCurve.secp256r1]
		}),
		Extension(SupportedEcPointFormats{
			formats: [EcPointFormat.uncompressed]
		}),
		Extension(SupportedSignatureAlgorithms{
			schemes: [ecdsa_sha256]
		}),
		// RFC 7627: bind the master secret to the handshake transcript.
		Extension(ExtendedMasterSecret{}),
		// RFC 5746: several stacks refuse a handshake that omits this even
		// though nothing here ever renegotiates.
		Extension(RenegotiationInfo{}),
	]
	if c.config.srtp_profiles.len > 0 {
		extensions << UseSrtp{
			profiles: c.config.srtp_profiles.clone()
		}
	}

	return ClientHello{
		version:       .dtls_1_2
		random:        c.local_random
		cookie:        cookie.clone()
		cipher_suites: [CipherSuite.ecdhe_ecdsa_with_aes_128_gcm_sha256]
		extensions:    extensions
	}
}

// select_parameters is the server's half of the negotiation: it checks the
// client offered something we can use and records what was chosen.
fn (mut c Conn) select_parameters(hello ClientHello) ! {
	if CipherSuite.ecdhe_ecdsa_with_aes_128_gcm_sha256 !in hello.cipher_suites {
		c.send_alert(alert_handshake_failure)
		return ConnError{
			reason: .handshake_failure
			detail: 'the client offered no cipher suite we implement'
		}
	}
	if extension := find_extension(hello.extensions, ext_supported_groups) {
		if extension is SupportedGroups {
			if NamedCurve.secp256r1 !in extension.curves {
				c.send_alert(alert_handshake_failure)
				return ConnError{
					reason: .handshake_failure
					detail: 'the client does not support secp256r1'
				}
			}
		}
	}

	// Extended master secret is used only when both sides ask for it.
	c.use_extended_master = find_extension(hello.extensions, ext_extended_master_secret) != none

	if c.config.srtp_profiles.len > 0 {
		if extension := find_extension(hello.extensions, ext_use_srtp) {
			if extension is UseSrtp {
				// The choice is made from our preference order, not theirs: a
				// peer listing a weaker profile first must not be able to talk
				// us into it.
				c.negotiated_srtp_profile = negotiate_srtp_profile(extension.profiles,
					c.config.srtp_profiles)
				if c.negotiated_srtp_profile == none {
					c.send_alert(alert_handshake_failure)
					return ConnError{
						reason: .no_srtp_profile
						detail: 'no SRTP protection profile in common'
					}
				}
			}
		}
	}
}

// build_server_hello assembles our answer.
fn (mut c Conn) build_server_hello() !ServerHello {
	mut extensions := [
		Extension(SupportedEcPointFormats{
			formats: [EcPointFormat.uncompressed]
		}),
		Extension(RenegotiationInfo{}),
	]
	if c.use_extended_master {
		extensions << ExtendedMasterSecret{}
	}
	if profile := c.negotiated_srtp_profile {
		extensions << UseSrtp{
			profiles: [profile]
		}
	}
	return ServerHello{
		version:      .dtls_1_2
		random:       c.local_random
		cipher_suite: .ecdhe_ecdsa_with_aes_128_gcm_sha256
		extensions:   extensions
	}
}

// build_server_key_exchange signs our ephemeral public key.
//
// The signature covers both randoms as well as the key. Without the randoms it
// could be lifted from one handshake into another; without the signature,
// anyone on the path could substitute their own key and read everything.
fn (mut c Conn) build_server_key_exchange() !ServerKeyExchange {
	point := c.local_ecdh_point()!
	signed := c.key_exchange_signature_input(point)

	signature := c.local_certificate.private_key.sign(signed) or {
		return ConnError{
			reason: .handshake_failure
			detail: 'signing the key exchange: ${err.msg()}'
		}
	}
	return ServerKeyExchange{
		curve:      .secp256r1
		public_key: point
		signature:  signature
	}
}

// key_exchange_signature_input builds the bytes a ServerKeyExchange signature
// covers: client random, server random, then the ECDH parameters.
//
// The client and server randoms go in the order RFC 4492 section 5.4 gives, not
// in local-then-remote order, so it is built from the connection's role rather
// than from whichever side is calling.
fn (c &Conn) key_exchange_signature_input(point []u8) []u8 {
	client_random, server_random := c.client_and_server_randoms()
	mut out := []u8{cap: 2 * random_size + 4 + point.len}
	out << client_random
	out << server_random
	out << server_ecdh_params(.secp256r1, point)
	return out
}

// build_certificate_verify proves we hold the key for the certificate we sent,
// by signing everything exchanged so far.
fn (mut c Conn) build_certificate_verify() !CertificateVerify {
	signature := c.local_certificate.private_key.sign(c.transcript) or {
		return ConnError{
			reason: .handshake_failure
			detail: 'signing the handshake transcript: ${err.msg()}'
		}
	}
	return CertificateVerify{
		signature: signature
	}
}

// apply_server_message folds one message of the server's flight into our state,
// returning true when the flight is complete.
fn (mut c Conn) apply_server_message(message HandshakeMessage) !bool {
	match message {
		ServerHello {
			c.remote_random = message.random
			c.use_extended_master = find_extension(message.extensions, ext_extended_master_secret) != none
			if extension := find_extension(message.extensions, ext_use_srtp) {
				if extension is UseSrtp {
					if extension.profiles.len != 1 {
						return ConnError{
							reason: .no_srtp_profile
							detail: 'the server selected ${extension.profiles.len} SRTP profiles, expected exactly 1'
						}
					}
					chosen := extension.profiles[0]
					// A server may only select from what we offered. Accepting
					// anything else would let it choose a profile we rejected.
					if chosen !in c.config.srtp_profiles {
						c.send_alert(alert_illegal_parameter)
						return ConnError{
							reason: .no_srtp_profile
							detail: 'the server selected ${chosen}, which we did not offer'
						}
					}
					c.negotiated_srtp_profile = chosen
				}
			} else if c.config.srtp_profiles.len > 0 {
				c.log.warn('the server did not select an SRTP profile; media cannot be keyed')
			}
		}
		CertificateMessage {
			c.accept_peer_certificate(message)!
		}
		ServerKeyExchange {
			c.accept_server_key_exchange(message)!
		}
		CertificateRequest {
			// Mutual authentication is what WebRTC always does, and this
			// implementation always sends its certificate, so there is nothing
			// to record.
		}
		ServerHelloDone {
			if c.remote_certificate == none || !c.key_exchange_verified {
				return c.reject_handshake(alert_handshake_failure,
					'the server flight ended without a certificate and a verified key exchange')
			}
			return true
		}
		else {
			return ConnError{
				reason: .handshake_failure
				detail: 'unexpected ${message.handshake_type()} from the server'
			}
		}
	}

	return false
}

// apply_client_message folds one message of the client's flight into our state.
//
// The flight is Certificate, ClientKeyExchange, CertificateVerify, Finished
// (RFC 5246 section 7.3). collect_handshake has already put the messages in
// message_seq order, so what is checked here is the order the client chose and
// not the order its datagrams arrived in.
fn (mut c Conn) apply_client_message(message HandshakeMessage) ! {
	match message {
		CertificateMessage {
			c.accept_peer_certificate(message)!
		}
		ClientKeyExchange {
			if c.remote_certificate == none {
				return c.reject_handshake(alert_handshake_failure,
					'the client sent no certificate')
			}
			if c.peer_ecdh != none {
				return c.reject_handshake(alert_unexpected_message,
					'the client sent a second ClientKeyExchange')
			}
			share := parse_peer_point(message.public_key) or {
				c.send_alert(alert_illegal_parameter)
				return ConnError{
					reason: .handshake_failure
					detail: 'the client key share is not a valid P-256 point'
				}
			}
			c.set_peer_share(share)
			// RFC 7627's session hash covers the handshake up to and including
			// this message. Hashing the CertificateVerify in as well would give a
			// secret the client did not compute.
			c.derive_secrets(c.transcript_at_client_key_exchange)!
		}
		CertificateVerify {
			if c.peer_ecdh == none || c.certificate_verified {
				return c.reject_handshake(alert_unexpected_message,
					'the client sent a CertificateVerify out of order')
			}
			c.verify_certificate_verify(message)!
		}
		else {
			return c.reject_handshake(alert_unexpected_message,
				'unexpected ${message.handshake_type()} from the client')
		}
	}
}

// accept_peer_certificate parses the peer's certificate and checks it against
// the fingerprints the signalling channel carried.
//
// This is the whole of peer authentication in WebRTC. There is no CA and no
// name to check; the certificate is trusted precisely because its fingerprint
// matches one that arrived over a channel the application already trusts. If
// this check does not happen, nothing authenticates the peer at all.
fn (mut c Conn) accept_peer_certificate(message CertificateMessage) ! {
	if c.remote_certificate != none {
		return c.reject_handshake(alert_unexpected_message, 'the peer sent a second Certificate')
	}
	if message.certificates.len == 0 {
		// An empty list is how a client says it has no certificate, and
		// handshake_failure is the answer RFC 5246 section 7.4.6 gives.
		c.send_alert(alert_handshake_failure)
		return ConnError{
			reason: .bad_certificate
			detail: 'the peer sent an empty certificate chain'
		}
	}
	// The end-entity certificate is first. Any others would be issuers, which
	// are meaningless without a CA.
	parsed := parse_certificate(message.certificates[0]) or {
		c.send_alert(alert_bad_certificate)
		return ConnError{
			reason: .bad_certificate
			detail: 'the peer certificate did not parse: ${err.msg()}'
		}
	}
	if previous := c.remote_certificate {
		previous.free()
	}
	c.remote_certificate = parsed

	if c.config.insecure_skip_fingerprint_verification {
		c.log.warn('accepting the peer certificate without checking its fingerprint')
		return
	}

	for expected in c.config.remote_fingerprints {
		if fingerprint_of(parsed.der, expected.algorithm).matches(expected) {
			c.log.debug('peer certificate matches the signalled ${expected.algorithm} fingerprint')
			return
		}
	}

	c.send_alert(alert_certificate_unknown)
	return ConnError{
		reason: .fingerprint_mismatch
		detail: 'the peer certificate matches none of the ${c.config.remote_fingerprints.len} signalled fingerprints'
	}
}

// accept_server_key_exchange checks the signature over the server's key share
// and records the share.
fn (mut c Conn) accept_server_key_exchange(message ServerKeyExchange) ! {
	if message.curve != .secp256r1 {
		c.send_alert(alert_illegal_parameter)
		return ConnError{
			reason: .handshake_failure
			detail: 'the server chose curve ${message.curve}; only secp256r1 is supported'
		}
	}
	certificate := c.remote_certificate or {
		return ConnError{
			reason: .handshake_failure
			detail: 'a ServerKeyExchange arrived before the certificate that would verify it'
		}
	}

	signed := c.key_exchange_signature_input(message.public_key)
	ok := certificate.public_key.verify(signed, message.signature) or {
		c.send_alert(alert_decrypt_error)
		return ConnError{
			reason: .bad_signature
			detail: 'verifying the key exchange signature: ${err.msg()}'
		}
	}
	if !ok {
		c.send_alert(alert_decrypt_error)
		return ConnError{
			reason: .bad_signature
			detail: 'the key exchange signature did not verify'
		}
	}

	share := parse_peer_point(message.public_key) or {
		c.send_alert(alert_illegal_parameter)
		return ConnError{
			reason: .handshake_failure
			detail: 'the server key share is not a valid P-256 point'
		}
	}
	c.set_peer_share(share)
	c.key_exchange_verified = true
}

// verify_certificate_verify checks that the peer signed the transcript with the
// key belonging to the certificate it sent.
fn (mut c Conn) verify_certificate_verify(message CertificateVerify) ! {
	certificate := c.remote_certificate or {
		return ConnError{
			reason: .handshake_failure
			detail: 'a CertificateVerify arrived before the certificate that would verify it'
		}
	}

	ok := certificate.public_key.verify(c.transcript_at_certificate_verify, message.signature) or {
		c.send_alert(alert_decrypt_error)
		return ConnError{
			reason: .bad_signature
			detail: 'verifying the CertificateVerify: ${err.msg()}'
		}
	}
	if !ok {
		c.send_alert(alert_decrypt_error)
		return ConnError{
			reason: .bad_signature
			detail: 'the CertificateVerify did not verify; the peer does not hold the key for its certificate'
		}
	}
	c.certificate_verified = true
}

// set_peer_share records the peer's key share, in place of any earlier one.
fn (mut c Conn) set_peer_share(share ecdsa.PublicKey) {
	if previous := c.peer_ecdh {
		previous.free()
	}
	c.peer_ecdh = share
}

// parse_peer_point decodes an uncompressed P-256 point.
//
// `crypto.ecdsa` validates that the point is on the curve, which is what stops an
// invalid-curve attack: a point on a different, weaker curve would let the peer
// recover our private key from a handful of handshakes.
fn parse_peer_point(point []u8) ?ecdsa.PublicKey {
	return ecdsa.PublicKey.from_uncompressed_bytes(point, nid: .prime256v1) or { none }
}

// derive_secrets computes the master secret from the two key shares. The
// transcript is the handshake up to and including the ClientKeyExchange.
fn (mut c Conn) derive_secrets(transcript []u8) ! {
	if c.master_secret.len > 0 {
		return
	}
	peer := c.peer_ecdh or {
		return ConnError{
			reason: .handshake_failure
			detail: 'no peer key share; the key exchange did not complete'
		}
	}

	// The pre-master secret is the X coordinate of the shared point, per
	// RFC 4492 section 5.10 - not the full point.
	pre_master_secret := c.ecdh_private.derive_shared_secret(peer) or {
		return ConnError{
			reason: .handshake_failure
			detail: 'ECDH agreement failed: ${err.msg()}'
		}
	}

	client_random, server_random := c.client_and_server_randoms()

	c.master_secret = if c.use_extended_master {
		// RFC 7627: derive from the transcript rather than the randoms, which
		// stops two connections being made to share a master secret.
		extended_master_secret(pre_master_secret, transcript_hash_of(transcript))
	} else {
		master_secret(pre_master_secret, client_random, server_random)
	}
}

// record_keys expands the master secret into the record protection keys.
fn (c &Conn) record_keys() !KeySet {
	if c.master_secret.len == 0 {
		return ConnError{
			reason: .handshake_failure
			detail: 'record keys were requested before the master secret was derived'
		}
	}
	client_random, server_random := c.client_and_server_randoms()
	block := key_block(c.master_secret, client_random, server_random, gcm_key_block_length)
	return expand_key_block(block)!
}

// srtp_profiles_offered reports what this connection would negotiate, which an
// application needs when writing the SDP before the handshake runs.
pub fn (c &Conn) srtp_profiles_offered() []srtp.Profile {
	return c.config.srtp_profiles.clone()
}
