module quic

import crypto.ecdsa
import crypto.sha256
import encoding.base64
import net.mbedtls
import crypto.x25519

// ServerHandshakeState tracks a server-role handshake's progress. Simpler
// than ClientHandshakeState (tls13_handshake.v): a server builds its ENTIRE
// response flight (ServerHello through its own Finished) synchronously in
// one call, with no peer message arriving in between to wait on -- there is
// no wait_encrypted_extensions/wait_certificate/wait_certificate_verify
// equivalent, since this server never RECEIVES those message types.
pub enum ServerHandshakeState {
	wait_finished
	connected
	wait_client_hello2
}

// ServerHandshakeParams is everything
// Tls13ServerHandshake.respond_to_client_hello needs beyond what's fixed by
// v1's scope decisions (single cipher suite, single named group -- see
// tls13_client_hello.v).
pub struct ServerHandshakeParams {
pub:
	// This SERVER's own transport parameters (own SCID via
	// initial_source_connection_id, the client's observed Initial DCID via
	// original_destination_connection_id -- both validated as present by
	// build_encrypted_extensions itself, RFC 9000 §7.3).
	transport_parameters QuicTransportParameters
	// Application protocols this server supports, most preferred first --
	// RFC 7301 §3.2: the SERVER picks, from among protocols the client also
	// offered, in the SERVER's own preference order (not just the first
	// thing the client happened to list first).
	supported_alpn_protocols []string
	// This server's own certificate chain, leaf-first (RFC 8446 §4.4.2).
	// Loading these from a PEM file is a future caller's job (13e's
	// h3_server.v wiring), not this state machine's.
	certificate_chain []CertificateEntry
	// This server's own long-lived identity private key, matching the leaf
	// certificate's public key. UNLIKE the ephemeral ECDHE keypair this
	// state machine generates internally per-handshake (single-use, owned
	// and freed by the Tls13ServerHandshake object -- see free()),
	// signing_key is the caller's LONG-LIVED key, reused across every
	// incoming connection -- this state machine only ever BORROWS it for
	// one signing operation and never frees it.
	signing_key ecdsa.PrivateKey
	// Random bytes for this server's own ServerHello.random. Caller
	// supplies so a real caller can use a genuine CSPRNG while tests stay
	// deterministic, the same convention as ClientHandshakeParams.random.
	server_hello_random []u8
}

// ServerHandshakeFlight is everything a caller needs to actually send this
// server's response and install the resulting keys. `server_hello` MUST be
// sent under Initial-level packet protection; `handshake_messages`
// (EncryptedExtensions, Certificate, CertificateVerify, and this server's
// own Finished, concatenated in that order) MUST be sent under
// Handshake-level protection -- RFC 8446/9001 protect these two groups
// under different keys, so a caller cannot simply concatenate and send
// everything as one CRYPTO-stream write the way this state machine's
// internal transcript accounting does.
pub struct ServerHandshakeFlight {
pub:
	server_hello        []u8
	handshake_messages  []u8
	handshake_secrets   HandshakeSecrets
	application_secrets ApplicationSecrets
	negotiated_alpn     string
}

// HelloRetryRequestFlight is the server's reply when the ClientHello needs a
// second round trip: send this HRR, then call process_client_hello2 with the
// next ClientHello.
pub struct HelloRetryRequestFlight {
pub:
	hello_retry_request []u8
}

// ServerClientHelloReply is what Tls13ServerHandshake.start produces: either
// a HelloRetryRequest to send and wait out, or the full server flight.
pub type ServerClientHelloReply = HelloRetryRequestFlight | ServerHandshakeFlight

// GroupSet holds TLS named-group numbers, one bit for each possible u16 value.
// It has no hash, so no list of numbers that a client sends can slow or fail it.
struct GroupSet {
mut:
	bits []u8 = []u8{len: 8192}
}

fn (s &GroupSet) has(group u16) bool {
	return s.bits[group >> 3] & (u8(1) << (group & 7)) != 0
}

fn (mut s GroupSet) add(group u16) {
	s.bits[group >> 3] |= u8(1) << (group & 7)
}

// HelloRetryState is the ClientHello1/HelloRetryRequest pair kept while
// waiting for ClientHello2 (RFC 8446 §4.1.4).
struct HelloRetryState {
	client_hello        []u8
	hello_retry_request []u8
	group               u16
}

// ServerEphemeralKey owns the one ephemeral ECDHE key this handshake
// generated, whichever group was negotiated. Exactly one of the two key
// fields is live, selected by `group`; free() releases that one and is
// idempotent, so every error path can call it unconditionally.
struct ServerEphemeralKey {
mut:
	group          u16
	ecdsa_private  ?ecdsa.PrivateKey
	x25519_private ?&x25519.PrivateKey
	freed          bool
}

fn (mut k ServerEphemeralKey) free() {
	if k.freed {
		return
	}
	k.freed = true
	if k.group == named_group_x25519 {
		mut key := k.x25519_private or { return }
		unsafe {
			key.free()
		}
	} else {
		mut key := k.ecdsa_private or { return }
		key.free()
	}
}

// Tls13ServerHandshake drives a single QUIC-scoped TLS 1.3 SERVER
// handshake, the mirror of Tls13ClientHandshake (tls13_handshake.v) for the
// other role. See that struct's own doc comment for the shared error/
// lifecycle contract (any process_* error is fatal to the whole handshake;
// the caller must call free() exactly once, successful or not).
pub struct Tls13ServerHandshake {
mut:
	state ServerHandshakeState
	// Running concatenation of every handshake message's bytes, same
	// convention as Tls13ClientHandshake.transcript -- populated once, at
	// construction time (respond_to_client_hello builds the entire
	// ClientHello...server-Finished prefix in one call), then only ever
	// extended by process_finished's own client Finished.
	transcript []u8
	// This server's own ephemeral ECDHE keypair, generated fresh per
	// handshake -- single-use, owned and freed by this object, unlike
	// ServerHandshakeParams.signing_key (see that field's own doc comment).
	ephemeral         ServerEphemeralKey
	handshake_secrets HandshakeSecrets
	// Set only while state is .wait_client_hello2: the framed ClientHello1,
	// the framed HelloRetryRequest, and the group it requested.
	retry_client_hello []u8
	retry_server_hello []u8
	retry_group        u16
	freed              bool
pub mut:
	peer_transport_parameters QuicTransportParameters
}

// state returns which handshake message this server is currently waiting
// to receive.
pub fn (h &Tls13ServerHandshake) state() ServerHandshakeState {
	return h.state
}

// free releases ecdhe_private (an OpenSSL EVP_PKEY, Phase 1's
// crypto.ecdsa). Idempotent: safe to call more than once, guarded by
// `freed` -- the exact same double-free hazard and fix
// Tls13ClientHandshake.free() documents for its own identical field
// (ecdsa.PrivateKey.free() has no self-guard of its own).
pub fn (mut h Tls13ServerHandshake) free() {
	if h.freed {
		return
	}
	h.freed = true
	h.ephemeral.free()
}

fn (mut h Tls13ServerHandshake) accumulate(framed_message []u8) {
	h.transcript << framed_message
}

fn (h &Tls13ServerHandshake) transcript_hash() []u8 {
	return sha256.sum256(h.transcript)
}

// Tls13ServerHandshake.respond_to_client_hello processes a ClientHello (RFC
// 8446 §4.1.2) and builds this server's ENTIRE response flight in one call
// -- ServerHello through this server's own Finished -- since nothing from
// the peer arrives in between (RFC 8446 §4.1.4's server flow sends all of
// these back-to-back). Returns the new handshake object (state
// .wait_finished) and the flight to send; see ServerHandshakeFlight's own
// doc comment for why it is split into two byte groups rather than one.
//
// Every peer-input validation happens BEFORE any resource is allocated
// (the ephemeral ECDHE keypair, in particular) -- the same ordering
// Tls13ClientHandshake.start uses for its own ClientHello construction, so
// a rejected ClientHello never leaks a generated keypair through an error
// path.
//
// HelloRetryRequest is not sent here: if the ClientHello's key_share does
// not offer secp256r1, a real server would request it via a
// HelloRetryRequest (build_hello_retry_request, tls13_server_hello.v,
// already exists and is unit-tested at the message layer) -- wiring that
// into a full ClientHello2 round trip is deliberately deferred, the SAME
// scope choice tls13_handshake.v's own process_server_hello already
// documents for the client's identical first-HRR gap.
//
// A refusal that carries a code keeps it; a plain parse error becomes decode_error. The
// exit table in tls13_server_handshake_test.v lists each exit with its code.
fn respond_to_client_hello_internal(msg HandshakeMessage, framed_client_hello []u8, params ServerHandshakeParams, retry ?HelloRetryState) !(&Tls13ServerHandshake, ServerClientHelloReply) {
	if msg.typ != .client_hello {
		return handshake_error(.unexpected_message, 'quic: expected ClientHello, got ${msg.typ}')
	}
	parsed := parse_client_hello(msg.body) or {
		// Same convention as every process_* method in tls13_handshake.v:
		// parse_client_hello carries its own error code: a QUIC code for the
		// non-empty-legacy_session_id class of failure, TLS alert codes (via
		// handshake_error) for the version and compression refusals; only a
		// genuine structural parse failure (plain error(), code 0) should be remapped to
		// the generic decode_error alert here.
		if err.code() != 0 {
			return err
		}
		return handshake_error(.decode_error, err.msg())
	}

	mut transcript_prefix := framed_client_hello.clone()
	if retry_state := retry {
		first_framed, _ := parse_handshake_message(retry_state.client_hello) or {
			return handshake_error(.handshake_failure, 'quic: stored ClientHello1 is not a handshake message')
		}
		first := parse_client_hello(first_framed.body) or {
			return handshake_error(.handshake_failure, 'quic: stored ClientHello1 does not parse')
		}
		if parsed.random != first.random || parsed.cipher_suites != first.cipher_suites
			|| client_hello_retry_comparable(parsed) != client_hello_retry_comparable(first) {
			return handshake_error(.illegal_parameter, 'quic: second ClientHello differs from the first outside key_share, cookie, early_data and padding (RFC 8446 §4.1.4)')
		}
		transcript_prefix = synthetic_client_hello1_hash(retry_state.client_hello)
		transcript_prefix << retry_state.hello_retry_request
		transcript_prefix << framed_client_hello
	}

	if cipher_suite_tls_aes_128_gcm_sha256 !in parsed.cipher_suites {
		return handshake_error(.handshake_failure, 'quic: ClientHello did not offer TLS_AES_128_GCM_SHA256, the only cipher suite this server supports')
	}

	sg_ext := find_extension(parsed.extensions, ext_supported_groups) or {
		return handshake_error(.missing_extension, 'quic: ClientHello missing mandatory supported_groups extension')
	}
	offered_groups := parse_supported_groups_extension_client(sg_ext.data) or {
		return handshake_error(.decode_error, err.msg())
	}

	ks_ext := find_extension(parsed.extensions, ext_key_share) or {
		return handshake_error(.missing_extension, 'quic: ClientHello missing mandatory key_share extension')
	}
	offered_shares := parse_key_share_extension_client(ks_ext.data) or {
		return handshake_error(.decode_error, err.msg())
	}
	mut secp256r1_share := []u8{}
	mut x25519_share := []u8{}
	// A set of group numbers, not a search of offered_groups for every share:
	// the client chooses how long both lists are and every number in them.
	mut listed_groups := GroupSet{}
	for group in offered_groups {
		listed_groups.add(group)
	}
	mut seen_key_share_groups := GroupSet{}
	for entry in offered_shares {
		if seen_key_share_groups.has(entry.group) {
			return handshake_error(.illegal_parameter, 'quic: ClientHello key_share contains duplicate group 0x${entry.group:04x}')
		}
		seen_key_share_groups.add(entry.group)
		if !listed_groups.has(entry.group) {
			return handshake_error(.illegal_parameter, 'quic: ClientHello key_share group 0x${entry.group:04x} is absent from supported_groups')
		}
		if entry.group == named_group_secp256r1 && secp256r1_share.len == 0 {
			secp256r1_share = entry.key_exchange.clone()
		} else if entry.group == named_group_x25519 && x25519_share.len == 0 {
			x25519_share = entry.key_exchange.clone()
		}
	}
	// Prefer X25519 when the client offers it: modern clients lead with it
	// and its scalar multiplication is cheaper than P-256's. Fall back to
	// secp256r1, which this repo's own client offers.
	mut chosen_group := u16(0)
	mut client_key_exchange := []u8{}
	if x25519_share.len > 0 {
		chosen_group = named_group_x25519
		client_key_exchange = x25519_share.clone()
	} else if secp256r1_share.len > 0 {
		chosen_group = named_group_secp256r1
		client_key_exchange = secp256r1_share.clone()
	} else {
		if retry_state := retry {
			return handshake_error(.illegal_parameter, 'quic: second ClientHello does not offer a key_share for the requested group 0x${retry_state.group:04x}')
		}
		mut requested_group := u16(0)
		if named_group_x25519 in offered_groups {
			requested_group = named_group_x25519
		} else if named_group_secp256r1 in offered_groups {
			requested_group = named_group_secp256r1
		}
		if requested_group == 0 {
			return handshake_error(.handshake_failure, 'quic: ClientHello offered no key_share for a supported group, and no supported group in supported_groups')
		}
		hrr := build_hello_retry_request(selected_group: requested_group) or {
			return handshake_error(.handshake_failure, 'quic: failed to build HelloRetryRequest: ${err.msg()}')
		}
		mut h := &Tls13ServerHandshake{
			state:              .wait_client_hello2
			transcript:         framed_client_hello.clone()
			retry_client_hello: framed_client_hello.clone()
			retry_server_hello: hrr.clone()
			retry_group:        requested_group
		}
		return h, HelloRetryRequestFlight{
			hello_retry_request: hrr
		}
	}

	sa_ext := find_extension(parsed.extensions, ext_signature_algorithms) or {
		return handshake_error(.missing_extension, 'quic: ClientHello missing mandatory signature_algorithms extension')
	}
	offered_sig_algs := parse_signature_algorithms_extension_client(sa_ext.data) or {
		return handshake_error(.decode_error, err.msg())
	}
	// encode_certificate_verify (tls13_certificate.v) only signs
	// ecdsa_secp256r1_sha256 today -- RFC 8446 §4.4.3: "the signature
	// algorithm MUST be one offered in the [client's] 'signature_
	// algorithms' extension."
	if sig_scheme_ecdsa_secp256r1_sha256 !in offered_sig_algs {
		return handshake_error(.handshake_failure, 'quic: ClientHello signature_algorithms does not include ecdsa_secp256r1_sha256, the only CertificateVerify algorithm this server can sign with')
	}
	mut offered_cert_sig_algs := offered_sig_algs.clone()
	mut cert_sig_offer_name := 'signature_algorithms (fallback because signature_algorithms_cert is absent)'
	if sac_ext := find_extension(parsed.extensions, ext_signature_algorithms_cert) {
		offered_cert_sig_algs = parse_signature_algorithms_cert_extension_client(sac_ext.data) or {
			return handshake_error(.decode_error, err.msg())
		}
		cert_sig_offer_name = 'signature_algorithms_cert'
	}

	alpn_ext := find_extension(parsed.extensions, ext_alpn) or {
		return handshake_error(.no_application_protocol, 'quic: ClientHello missing mandatory alpn extension')
	}
	offered_alpn := decode_alpn_offer(alpn_ext.data) or {
		return handshake_error(.decode_error, err.msg())
	}
	mut negotiated_alpn := ''
	for candidate in params.supported_alpn_protocols {
		if candidate in offered_alpn {
			negotiated_alpn = candidate
			break
		}
	}
	if negotiated_alpn == '' {
		return handshake_error(.no_application_protocol, 'quic: no ALPN protocol in common between this server and the ClientHello offer')
	}

	tp_ext := find_extension(parsed.extensions, ext_quic_transport_parameters) or {
		return handshake_error(.missing_extension, 'quic: ClientHello missing mandatory quic_transport_parameters extension')
	}
	peer_params := decode_transport_parameters(tp_ext.data) or {
		return transport_parameter_error('quic: malformed quic_transport_parameters: ${err.msg()}')
	}
	if peer_params.initial_source_connection_id == none {
		return transport_parameter_error('quic: ClientHello transport parameters missing mandatory initial_source_connection_id')
	}
	// RFC 9000 §18.2: these four are server-only ("This transport parameter
	// is only sent by a server" / stateless_reset_token's "MUST NOT be sent
	// by a client") -- build_client_hello's own doc comment already
	// enforces the identical restriction from the sending side; this is
	// the RECEIVING side's mirror, the SAME division of labor as
	// process_encrypted_extensions's peer_params checks (this file) on the
	// client side.
	if peer_params.original_destination_connection_id != none {
		return transport_parameter_error('quic: ClientHello transport parameters must not include original_destination_connection_id (server-only)')
	}
	if peer_params.stateless_reset_token != none {
		return transport_parameter_error('quic: ClientHello transport parameters must not include stateless_reset_token (client MUST NOT send)')
	}
	if peer_params.preferred_address != none {
		return transport_parameter_error('quic: ClientHello transport parameters must not include preferred_address (server-only)')
	}
	if peer_params.retry_source_connection_id != none {
		return transport_parameter_error('quic: ClientHello transport parameters must not include retry_source_connection_id (server-only)')
	}

	mut acknowledge_server_name := false
	if server_name_ext := find_extension(parsed.extensions, ext_server_name) {
		acknowledge_server_name = parse_server_name_extension_client(server_name_ext.data) or {
			if err.code() != 0 {
				return err
			}
			return handshake_error(.decode_error, err.msg())
		}
	}

	// RFC 8446 §4.2.3 gives signature_algorithms_cert precedence for
	// signatures in the Certificate chain and falls back to
	// signature_algorithms only when extension 50 is absent. This server has
	// one configured chain rather than a set to select among, so an
	// incompatible chain ends the handshake before any flight or ECDHE resource
	// is constructed.
	validate_certificate_chain_signature_algorithms(params.certificate_chain, offered_cert_sig_algs, cert_sig_offer_name) or {
		return handshake_error(.handshake_failure, 'quic: configured certificate chain is incompatible with the ClientHello: ${err.msg()}')
	}
	certificate := encode_certificate(params.certificate_chain) or {
		return handshake_error(.handshake_failure, 'quic: failed to build Certificate: ${err.msg()}')
	}

	// Every peer-input validation above has passed -- only internal
	// failures (ECDHE keygen, key-schedule/message-construction errors)
	// remain possible from here on, matching Tls13ClientHandshake.start's
	// identical validate-then-allocate ordering.
	mut ephemeral := ServerEphemeralKey{ group: chosen_group }
	mut ecdhe_public_bytes := []u8{}
	mut shared_secret := []u8{}
	if chosen_group == named_group_x25519 {
		mut x25519_private := x25519.PrivateKey.new() or {
			return handshake_error(.handshake_failure, 'quic: failed to generate ephemeral X25519 keypair: ${err.msg()}')
		}
		x25519_public := x25519_private.public_key() or {
			unsafe {
				x25519_private.free()
			}
			return handshake_error(.handshake_failure, 'quic: failed to encode ephemeral X25519 public key: ${err.msg()}')
		}
		ecdhe_public_bytes = x25519_public.bytes() or {
			unsafe {
				x25519_private.free()
			}
			return handshake_error(.handshake_failure, 'quic: failed to encode ephemeral X25519 public key: ${err.msg()}')
		}
		shared_secret = x25519_private.x25519(client_key_exchange) or {
			unsafe {
				x25519_private.free()
			}
			return handshake_error(.illegal_parameter, 'quic: malformed ClientHello X25519 key_share: ${err.msg()}')
		}
		ephemeral.x25519_private = x25519_private
	} else {
		ecdhe_public, ecdhe_private := ecdsa.generate_key(nid: .prime256v1) or {
			return handshake_error(.handshake_failure, 'quic: failed to generate ephemeral ECDHE keypair: ${err.msg()}')
		}
		ephemeral.ecdsa_private = ecdhe_private
		defer {
			ecdhe_public.free()
		}
		ecdhe_public_bytes = ecdhe_public.uncompressed_bytes() or {
			ephemeral.free()
			return handshake_error(.handshake_failure, 'quic: failed to encode ephemeral ECDHE public key: ${err.msg()}')
		}

		client_public := ecdsa.PublicKey.from_uncompressed_bytes(client_key_exchange,
			nid: .prime256v1
		) or {
			ephemeral.free()
			return handshake_error(.illegal_parameter, 'quic: malformed ClientHello key_share: ${err.msg()}')
		}
		defer {
			client_public.free()
		}
		shared_secret = ecdhe_private.derive_shared_secret(client_public) or {
			ephemeral.free()
			return handshake_error(.decrypt_error, 'quic: ECDHE shared secret derivation failed: ${err.msg()}')
		}
	}

	mut transcript := transcript_prefix

	server_hello := build_server_hello(
		random:           params.server_hello_random
		group:            chosen_group
		ecdhe_public_key: ecdhe_public_bytes
	) or {
		ephemeral.free()
		return handshake_error(.handshake_failure, 'quic: failed to build ServerHello: ${err.msg()}')
	}
	transcript << server_hello

	early_secret := derive_early_secret() or {
		ephemeral.free()
		return handshake_error(.handshake_failure, err.msg())
	}
	handshake_secrets := derive_handshake_secrets(early_secret, shared_secret, sha256.sum256(transcript)) or {
		ephemeral.free()
		return handshake_error(.handshake_failure, err.msg())
	}

	encrypted_extensions := build_encrypted_extensions(
		transport_parameters:    params.transport_parameters
		selected_alpn:           negotiated_alpn
		acknowledge_server_name: acknowledge_server_name
	) or {
		ephemeral.free()
		return handshake_error(.handshake_failure, 'quic: failed to build EncryptedExtensions: ${err.msg()}')
	}
	transcript << encrypted_extensions

	transcript << certificate
	// Transcript-Hash(ClientHello...Certificate) -- RFC 8446 §4.4.3's
	// "Transcript-Hash(Handshake Context, Certificate)" input to
	// certificate_verify_signed_content, computed at exactly this
	// checkpoint, the same moment Tls13ClientHandshake captures its own
	// certificate_transcript_hash when processing the server's Certificate.
	certificate_transcript_hash := sha256.sum256(transcript)

	certificate_verify := encode_certificate_verify(sig_scheme_ecdsa_secp256r1_sha256, params.signing_key, certificate_transcript_hash) or {
		ephemeral.free()
		return handshake_error(.handshake_failure, 'quic: failed to build CertificateVerify: ${err.msg()}')
	}
	transcript << certificate_verify

	server_finished := build_finished(handshake_secrets.server_secret, sha256.sum256(transcript)) or {
		ephemeral.free()
		return handshake_error(.handshake_failure, err.msg())
	}
	transcript << server_finished

	// RFC 8446 §7.1/Figure 3: both application traffic secrets derive from
	// Transcript-Hash(ClientHello...server Finished) -- available as soon
	// as THIS server's own Finished is built, with no dependency on the
	// client's Finished arriving. This is what lets a server send Half-RTT
	// application data (RFC 8446 §4.4.4) before the handshake fully
	// completes; this state machine doesn't build a Half-RTT sender, but
	// the underlying key-derivation timing is the same fact.
	application_secrets := derive_application_secrets(handshake_secrets.handshake_secret, sha256.sum256(transcript)) or {
		ephemeral.free()
		return handshake_error(.handshake_failure, err.msg())
	}

	mut h := &Tls13ServerHandshake{
		state:                     .wait_finished
		transcript:                transcript
		ephemeral:                 ephemeral
		handshake_secrets:         handshake_secrets
		peer_transport_parameters: peer_params
	}

	mut handshake_messages := []u8{}
	handshake_messages << encrypted_extensions
	handshake_messages << certificate
	handshake_messages << certificate_verify
	handshake_messages << server_finished

	return h, ServerHandshakeFlight{
		server_hello:        server_hello
		handshake_messages:  handshake_messages
		handshake_secrets:   handshake_secrets
		application_secrets: application_secrets
		negotiated_alpn:     negotiated_alpn
	}
}

// client_hello_retry_comparable drops the extensions RFC 8446 §4.1.4 allows
// a second ClientHello to change, leaving the part that must be identical.
fn client_hello_retry_comparable(p ParsedClientHello) []TlsExtension {
	mut comparable := []TlsExtension{}
	for e in p.extensions {
		// key_share (51), cookie (44), early_data (42) and padding (21)
		// are exactly the extensions RFC 8446 §4.1.4 lets ClientHello2
		// change.
		if e.typ == ext_key_share || e.typ == 44 || e.typ == 42 || e.typ == 21 {
			continue
		}
		comparable << e
	}
	return comparable
}

// start begins a server-role handshake from a ClientHello. It replies with
// either a HelloRetryRequest (then call process_client_hello2 with the next
// ClientHello) or the complete server flight.
pub fn Tls13ServerHandshake.start(msg HandshakeMessage, framed_client_hello []u8, params ServerHandshakeParams) !(&Tls13ServerHandshake, ServerClientHelloReply) {
	return respond_to_client_hello_internal(msg, framed_client_hello, params, none)
}

// respond_to_client_hello keeps the pre-HelloRetryRequest contract: it
// returns the server flight directly and fails if the ClientHello needs a
// retry. Callers that can handle a retry use start instead.
pub fn Tls13ServerHandshake.respond_to_client_hello(msg HandshakeMessage, framed_client_hello []u8, params ServerHandshakeParams) !(&Tls13ServerHandshake, ServerHandshakeFlight) {
	h, reply := respond_to_client_hello_internal(msg, framed_client_hello, params, none)!
	match reply {
		ServerHandshakeFlight {
			return h, reply
		}
		else {
			unsafe {
				h.free()
			}
			return handshake_error(.handshake_failure, 'quic: ClientHello requires a HelloRetryRequest; use Tls13ServerHandshake.start')
		}
	}
}

// process_client_hello2 continues after a HelloRetryRequest: it validates
// the second ClientHello against the first (RFC 8446 §4.1.4) and returns a
// new connection with the full server flight. The receiver h (returned by
// start) is not consumed; the caller frees both.
pub fn (h &Tls13ServerHandshake) process_client_hello2(msg HandshakeMessage, framed_client_hello []u8, params ServerHandshakeParams) !(&Tls13ServerHandshake, ServerHandshakeFlight) {
	if h.state != .wait_client_hello2 {
		return handshake_error(.unexpected_message, 'quic: process_client_hello2 called in state ${h.state}')
	}
	next, reply := respond_to_client_hello_internal(msg, framed_client_hello, params, HelloRetryState{
		client_hello:        h.retry_client_hello
		hello_retry_request: h.retry_server_hello
		group:               h.retry_group
	})!
	match reply {
		ServerHandshakeFlight {
			return next, reply
		}
		else {
			unsafe {
				next.free()
			}
			return handshake_error(.handshake_failure, 'quic: second ClientHello must not be answered with another HelloRetryRequest')
		}
	}
}

// process_finished handles the client's Finished (RFC 8446 §4.4.4),
// verifying its verify_data against Transcript-Hash(ClientHello...server
// Finished) -- the SAME checkpoint respond_to_client_hello already used to
// derive Application secrets, since the client's Finished does not extend
// that transcript prefix (a Finished message's own verify_data covers
// everything BEFORE itself, never itself). Unlike
// Tls13ClientHandshake.process_finished, this returns nothing new to send
// or derive -- respond_to_client_hello already produced both traffic
// secrets; this call is purely the confirmation checkpoint (RFC 8446's
// "the handshake is confirmed" moment from the server's side, mirroring
// RFC 9001 §4.1.2's HANDSHAKE_DONE trigger condition, though sending that
// frame is the caller's job, not this state machine's).
pub fn (mut h Tls13ServerHandshake) process_finished(msg HandshakeMessage, framed_message []u8) ! {
	if h.state != .wait_finished {
		return handshake_error(.unexpected_message, 'quic: received Finished while in state ${h.state}')
	}
	if msg.typ != .finished {
		return handshake_error(.unexpected_message, 'quic: expected Finished, got ${msg.typ}')
	}
	ok := verify_finished(h.handshake_secrets.client_secret, h.transcript_hash(), msg.body) or {
		return handshake_error(.decrypt_error, err.msg())
	}
	if !ok {
		return handshake_error(.decrypt_error, 'quic: client Finished verify_data does not match')
	}

	h.accumulate(framed_message)
	h.state = .connected
}

// ServerCredentials is a server's long-lived identity: the certificate
// chain it presents (leaf first, RFC 8446 §4.4.2) and the private key that
// signs CertificateVerify.
pub struct ServerCredentials {
pub:
	certificate_chain []CertificateEntry
	signing_key       ecdsa.PrivateKey
}

// free releases the loaded signing key.
pub fn (c &ServerCredentials) free() {
	c.signing_key.free()
}

// refuse_private_key_blocks returns an error when `pem_text` holds a PEM block
// whose label ends in PRIVATE KEY (PRIVATE KEY, EC PRIVATE KEY, RSA PRIVATE KEY,
// ENCRYPTED PRIVATE KEY). A chain file is public, so a key in it is a mistake the
// owner should hear about; other labels are left for the certificate parser to skip.
fn refuse_private_key_blocks(pem_text string) ! {
	marker := '-----BEGIN '
	mut rest := pem_text
	for {
		start := rest.index(marker) or { break }
		after := rest[start + marker.len..]
		label_end := after.index('-----') or { break }
		label := after[..label_end].trim_space()
		if label.ends_with('PRIVATE KEY') {
			return error('quic: the certificate chain holds a ${label} block; keep the private key out of the chain file')
		}
		rest = after[label_end + 5..]
	}
}

// refuse_bytes_after_certificates returns an error when a certificate block
// holds more bytes than its certificate, such as a second certificate in the
// same block. mbedTLS accepts such input and ignores the rest, but the whole
// block would be sent to the peer as one certificate.
fn refuse_bytes_after_certificates(chain []CertificateEntry) ! {
	for i, entry in chain {
		parsed := mbedtls.parsed_der_length(entry.cert_data)!
		if parsed < entry.cert_data.len {
			return error('quic: certificate block ${i} holds ${entry.cert_data.len - parsed} bytes after the certificate')
		}
	}
}

// load_server_credentials parses a PEM certificate chain (leaf first) and
// an unencrypted PEM EC private key (SEC1 or PKCS#8), and proves the key
// matches the leaf certificate's public key before returning them.
// It refuses chain text that holds a private key block, and a certificate
// block that holds bytes after its certificate.
pub fn load_server_credentials(certificate_chain_pem string, private_key_pem string) !ServerCredentials {
	certificate_chain := parse_certificate_chain_pem(certificate_chain_pem)!
	refuse_bytes_after_certificates(certificate_chain)!
	mut signing_key := ecdsa.privkey_from_string(private_key_pem)!
	match_signing_key_to_leaf(certificate_chain, signing_key) or {
		signing_key.free()
		return err
	}
	return ServerCredentials{
		certificate_chain: certificate_chain
		signing_key:       signing_key
	}
}

// parse_certificate_chain_pem splits a PEM bundle into DER CertificateEntry
// values, preserving the bundle's order (the leaf must come first).
// It refuses text that holds a private key block (see refuse_private_key_blocks).
fn parse_certificate_chain_pem(pem_text string) ![]CertificateEntry {
	refuse_private_key_blocks(pem_text)!
	mut entries := []CertificateEntry{}
	blocks := pem_text.split('-----BEGIN CERTIFICATE-----')
	for i in 1 .. blocks.len {
		pieces := blocks[i].split('-----END CERTIFICATE-----')
		if pieces.len < 2 {
			return error('quic: PEM certificate block is missing its END marker')
		}
		encoded := pieces[0].replace('\r', '').replace('\n', '').trim_space()
		if encoded == '' {
			return error('quic: empty PEM certificate block')
		}
		der := base64.decode(encoded)
		if der.len == 0 {
			return error('quic: PEM certificate block is not valid base64')
		}
		entries << CertificateEntry{
			cert_data: der
		}
	}
	if entries.len == 0 {
		return error('quic: no PEM certificate block found')
	}
	return entries
}

// match_signing_key_to_leaf signs a fixed challenge with `signing_key` and
// verifies it against the leaf certificate's public key, which is the only
// available check without exporting that key's bytes.
fn match_signing_key_to_leaf(chain []CertificateEntry, signing_key ecdsa.PrivateKey) ! {
	mut der_certs := [][]u8{cap: chain.len}
	for entry in chain {
		der_certs << entry.cert_data
	}
	mut mbedtls_chain := mbedtls.build_certificate_chain(der_certs)!
	defer {
		mbedtls.free_certificate_chain(mbedtls_chain)
	}
	leaf_key := mbedtls.get_leaf_public_key(mbedtls_chain)
	challenge := 'vlang quic server credential check'.bytes()
	signature := signing_key.sign(challenge, hash_config: .with_recommended_hash)!
	mbedtls.verify_ecdsa_signature(leaf_key, .sha256, sha256.sum256(challenge), signature) or {
		return error('quic: the server private key does not match the leaf certificate: ${err.msg()}')
	}
}
