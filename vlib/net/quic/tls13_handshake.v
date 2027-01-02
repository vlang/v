module quic

import crypto.ecdsa
import crypto.sha256
import crypto.x25519

// TlsAlert is the subset of RFC 8446 §6's alert descriptions this
// handshake actually produces -- not the full registry, matching this
// module's established narrow-but-real-values convention (see
// tls13_client_hello.v's sig_scheme_* constants).
pub enum TlsAlert {
	unexpected_message = 10
	handshake_failure  = 40
	bad_certificate    = 42
	illegal_parameter  = 47
	decode_error       = 50
	decrypt_error      = 51
	// RFC 9846 §4.2.2: a server aborts with this alert when the ClientHello's
	// legacy_version is not 0x0303. Appendix E.2 names it for a ClientHello without
	// supported_versions when the server supports only versions above legacy_version,
	// as this TLS 1.3-only server does. Value 70, as listed in RFC 9846 §6.
	protocol_version = 70
	// RFC 7301 §3.2 (registered separately from RFC 8446's own alert
	// registry): the fatal alert a server sends when it supports none of
	// the client's offered ALPN protocols. This client's own ALPN check
	// in process_encrypted_extensions raises the same alert when the
	// SERVER'S selection isn't one this client actually offered, or ALPN
	// is missing entirely -- RFC 9001 §8.1 makes ALPN mandatory for QUIC,
	// so either case means no application protocol was agreed.
	no_application_protocol = 120
	// RFC 8446 §4.2: "Implementations MUST NOT send extension responses if
	// the remote endpoint did not send the corresponding extension
	// requests... Upon receiving such an extension, an endpoint MUST abort
	// the handshake with an 'unsupported_extension' alert." Used by
	// parse_encrypted_extensions for any extension outside the small set
	// this client can legitimately receive there (IANA TLS Alert registry
	// value 110, confirmed directly, not assumed).
	unsupported_extension = 110
	// RFC 9001 §8.2: "endpoints that receive ClientHello or
	// EncryptedExtensions messages without the quic_transport_parameters
	// extension MUST close the connection with an error of type 0x016d
	// (equivalent to a fatal TLS missing_extension alert)" -- 0x016d =
	// 0x100 + 0x6d (109), confirmed against the IANA TLS Alert registry
	// directly, not assumed.
	missing_extension = 109
}

// tls_alert_to_quic_error implements RFC 9001 §4.8: "If TLS produces an
// alert, QUIC MUST convert it into a QUIC CONNECTION_CLOSE error. The alert
// description ... is added to 0x100 to produce a QUIC error code." This
// pure-V implementation never runs an actual TLS alert-producing library,
// so this handshake's own failure paths pick the RFC 8446 §6 alert a
// compliant peer would have raised for the equivalent condition, and this
// function does the same 0x100 translation a real TLS-stack-to-QUIC
// bridge would.
pub fn tls_alert_to_quic_error(alert TlsAlert) u64 {
	return 0x100 + u64(alert)
}

// handshake_error builds an IError carrying the QUIC CONNECTION_CLOSE error
// code a caller building that frame needs (via `.code()`), rather than a
// plain error string a caller would have to re-classify. Every fatal
// failure path in this file goes through this, never a bare `error(...)`.
fn handshake_error(alert TlsAlert, msg string) IError {
	return error_with_code(msg, int(tls_alert_to_quic_error(alert)))
}

// quic_error_transport_parameter is RFC 9000 §20.1's TRANSPORT_PARAMETER_ERROR.
const quic_error_transport_parameter = u64(0x08)

// transport_parameter_error builds an IError carrying QUIC's own
// TRANSPORT_PARAMETER_ERROR (0x08) -- a QUIC-native transport error code,
// NOT a TLS alert, so it deliberately does not go through handshake_error/
// tls_alert_to_quic_error's 0x100+alert mapping. RFC 9000 §18.2/§7.3
// require this exact code whenever a peer's transport parameters are
// structurally invalid (out-of-range values, duplicates) or fail the
// connection-ID authentication checks in process_encrypted_extensions --
// routing these through a TLS decode_error alert instead (0x100+50=0x132)
// would report the wrong CONNECTION_CLOSE code to a conforming peer.
fn transport_parameter_error(msg string) IError {
	return error_with_code(msg, int(quic_error_transport_parameter))
}

// ClientHandshakeState tracks which handshake message this client is
// waiting to receive next (RFC 8446 §4.1.4's message flow, minus the
// PSK/0-RTT-only states v1 never reaches). `wait_certificate` covers BOTH
// a Certificate and a CertificateRequest arriving next -- RFC 8446 permits
// either, and process_certificate_or_request distinguishes them by message
// type rather than the state machine splitting into two states for a
// message type v1 always rejects anyway.
pub enum ClientHandshakeState {
	wait_server_hello
	wait_encrypted_extensions
	wait_certificate
	wait_certificate_verify
	wait_finished
	connected
}

// ClientHandshakeParams is everything Tls13ClientHandshake.start needs
// beyond what's fixed by v1's scope decisions (single cipher suite, single
// named group -- see tls13_client_hello.v).
pub struct ClientHandshakeParams {
pub:
	random []u8 // exactly 32 bytes; caller supplies so callers can use a real CSPRNG while tests stay deterministic
	// server_name is the name the caller dials. One pair of brackets and one trailing dot are
	// removed, and an IP literal is sent in no server_name extension but still checked against
	// the certificate (see normalise_client_server_name).
	server_name          string
	transport_parameters QuicTransportParameters // this client's own offered set
	ca_bundle_pem        string                  // trust anchor for the server's certificate chain
	alpn_protocols       []string                // offered application protocols, most preferred first (RFC 7301 §3.1) -- e.g. ['h3']
	// RFC 8446 §4.2.7 NamedGroup to offer in supported_groups and
	// key_share. Defaults to secp256r1; x25519 is also supported.
	group u16 = named_group_secp256r1
	// Groups to list in supported_groups, in preference order. Empty
	// means just `group`. Listing more than one is what makes a
	// HelloRetryRequest group correction possible.
	supported_groups []u16
}

// EphemeralKey owns the one ephemeral ECDHE key this handshake generated,
// whichever group was negotiated. Exactly one of the two key fields is live,
// selected by `group`; free() releases that one and is idempotent, so every
// error path can call it unconditionally.
struct EphemeralKey {
mut:
	group          u16
	ecdsa_private  ?ecdsa.PrivateKey
	x25519_private ?&x25519.PrivateKey
	freed          bool
}

fn (mut k EphemeralKey) free() {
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

// ClientHelloRetry is the client's reply to a HelloRetryRequest: the
// ClientHello2 to send before waiting for another ServerHello.
pub struct ClientHelloRetry {
pub:
	client_hello []u8
}

// ClientServerHelloReply is what process_server_hello_or_retry produces:
// either a ClientHello2 to send, or the derived Handshake secrets.
pub type ClientServerHelloReply = ClientHelloRetry | HandshakeSecrets

// Tls13ClientHandshake drives a single QUIC-scoped TLS 1.3 client
// handshake (RFC 8446, restricted to the subset RFC 9001 needs) from
// ClientHello construction through the client's own Finished message.
// Callers feed it each handshake message as QUIC's CRYPTO stream delivers
// it (Phase 4's job, not yet built) and get back either the next message
// to send or an error carrying the QUIC CONNECTION_CLOSE code to use (see
// handshake_error). The caller MUST call `free()` when done, successful or
// not -- the ephemeral key and verified_chain both own C/OpenSSL-heap
// resources with no GC visibility.
//
// ANY error from a process_* method is fatal to the whole handshake, not
// just to that one call: the caller must tear down the QUIC connection
// (using the returned error's `.code()`, a CONNECTION_CLOSE error per
// RFC 9001 §4.8) and must not call any further process_* method on this
// object -- only free() remains safe to call. This is not merely
// convention: some failure paths (e.g. a key-schedule derivation error in
// process_server_hello, practically unreachable given this handshake's
// fixed-size inputs, but not structurally excluded) already accumulate a
// message into the transcript before the call that can still fail, so the
// object's internal state is not guaranteed consistent enough to resume
// from after an error.
pub struct Tls13ClientHandshake {
mut:
	state ClientHandshakeState
	// Running concatenation of every handshake message's bytes (header
	// included, RFC 8446 §4.4.1 "Messages"), in RFC 8446 §4.4.1 order --
	// no QUIC/TLS record-layer framing, since QUIC has none. Re-hashed
	// (not incrementally hashed) at each checkpoint that needs a
	// Transcript-Hash: simpler than a streaming hash state, and a full
	// handshake's messages are a handful of KB, not a hot path.
	transcript []u8
	// Set once a HelloRetryRequest is seen, so a second one can be
	// rejected (RFC 8446 §4.1.4). Note: this handshake does not yet
	// generate a valid ClientHello2 in response to a first HRR (see
	// process_server_hello's own doc comment) -- ClientHello1's bytes are
	// therefore not separately retained yet either; RFC 8446 §4.4.1's
	// synthetic message_hash substitution is a follow-up's job once HRR
	// response generation exists.
	got_hello_retry_request bool
	// Retained from ClientHello1 so a HelloRetryRequest can be answered
	// with a ClientHello2 (RFC 8446 §4.1.4) and the synthetic
	// message_hash transcript substitution (RFC 8446 §4.4.1).
	client_hello1        []u8
	client_hello_random  []u8
	ecdhe_public_key     []u8
	supported_groups     []u16
	transport_parameters QuicTransportParameters
	ephemeral            EphemeralKey
	ca_bundle_pem        string
	// The dialled name after normalise_client_server_name -- the name this
	// client sent in its own ClientHello, unless `omit_server_name` (an IP
	// literal sends none). Retained so process_certificate_or_request can
	// pass it to verify_server_certificate_chain for SAN/CN matching
	// (RFC 6066 §3); without this, chain-of-trust verification alone says
	// nothing about which host the certificate is actually FOR.
	server_name string
	// omit_server_name is true when `server_name` is an IP literal: the ClientHello (and a
	// retry) carries no server_name extension, and verification still gets the address.
	omit_server_name bool
	// Mirrors ClientHandshakeParams.alpn_protocols -- retained so
	// process_encrypted_extensions can check the server's ALPN selection
	// (RFC 7301 §3.2) is actually one this client offered.
	alpn_protocols []string
	// The protocol process_encrypted_extensions actually selected -- empty
	// until then. ALPN protocol names are never empty per RFC 7301's
	// opaque ProtocolName<1..2^8-1>, so empty-string-as-"not yet known" is
	// safe. Phase 12 needs this to confirm which protocol (e.g. "h3") was
	// actually negotiated, not just that the server picked something from
	// the offered list.
	negotiated_alpn     string
	handshake_secrets   HandshakeSecrets
	application_secrets ApplicationSecrets
	verified_chain      &VerifiedCertificateChain = unsafe { nil }
	// Transcript-Hash(ClientHello...Certificate) -- RFC 8446 §4.4.3's
	// "Transcript-Hash(Handshake Context, Certificate)" input to
	// certificate_verify_signed_content. Computed when Certificate is
	// processed, consumed when CertificateVerify is processed next.
	certificate_transcript_hash []u8
	// Guards free() against a second call -- see free()'s own doc comment
	// for why this can't just be "check whether the ephemeral key was already
	// freed" the way VerifiedCertificateChain.free() checks its own
	// pointer: ecdsa.PrivateKey.free() has no such self-check, and calling
	// it twice on the same value is a real, empirically-confirmed crash
	// (OpenSSL's EVP_PKEY_free aborts on a double-free of the same
	// pointer -- unlike the mbedTLS heap elsewhere in this codebase, which
	// doesn't reliably crash on a double-free of a similar size).
	freed bool
pub mut:
	peer_transport_parameters QuicTransportParameters
}

// state returns which handshake message this client is currently waiting
// to receive.
pub fn (h &Tls13ClientHandshake) state() ClientHandshakeState {
	return h.state
}

// negotiated_alpn returns the ALPN protocol the server selected, or none
// if EncryptedExtensions hasn't been processed yet. Once set, it is one of
// the values this client offered in ClientHandshakeParams.alpn_protocols
// (process_encrypted_extensions already validated that before storing it).
pub fn (h &Tls13ClientHandshake) negotiated_alpn() ?string {
	if h.negotiated_alpn == '' {
		return none
	}
	return h.negotiated_alpn
}

// application_secrets returns the derived 1-RTT traffic secrets. Only
// meaningful once state() == .connected -- Phase 3's job to turn these
// into actual AEAD keys via hkdf_expand_label's "quic key"/"quic iv"
// labels.
pub fn (h &Tls13ClientHandshake) application_secrets() ApplicationSecrets {
	return ApplicationSecrets{
		master_secret: h.application_secrets.master_secret.clone()
		client_secret: h.application_secrets.client_secret.clone()
		server_secret: h.application_secrets.server_secret.clone()
	}
}

// handshake_secrets returns the derived Handshake-level traffic secrets.
// Meaningful once state() has advanced past .wait_server_hello -- unlike
// application_secrets, needed mid-handshake (Phase 3's job to install
// Handshake-level packet protection keys as soon as ServerHello arrives,
// before the rest of the handshake completes).
pub fn (h &Tls13ClientHandshake) handshake_secrets() HandshakeSecrets {
	return HandshakeSecrets{
		handshake_secret: h.handshake_secrets.handshake_secret.clone()
		client_secret:    h.handshake_secrets.client_secret.clone()
		server_secret:    h.handshake_secrets.server_secret.clone()
	}
}

// free releases the ephemeral key (a crypto.ecdsa EVP_PKEY or a
// crypto.x25519 key) and verified_chain (an mbedTLS certificate chain, Phase
// 2c's net.mbedtls), if either was ever allocated. Idempotent: safe to
// call more than once -- guarded by `freed` rather than checking each
// owned resource's own pointer (VerifiedCertificateChain.free() can do
// that, since it nulls its own pointer after freeing, but
// ecdsa.PrivateKey.free() has no equivalent self-guard, so a bare second
// h.ephemeral.free() call would still double-free even if
// verified_chain's own check were copied here).
pub fn (mut h Tls13ClientHandshake) free() {
	if h.freed {
		return
	}
	h.freed = true
	h.ephemeral.free()
	if h.verified_chain != nil {
		h.verified_chain.free()
	}
}

// accumulate appends one already-length-framed handshake message (as
// encode_handshake_message/build_client_hello produce, or the raw
// 4-byte-header-plus-body slice parse_handshake_message consumed) to the
// running transcript.
fn (mut h Tls13ClientHandshake) accumulate(framed_message []u8) {
	h.transcript << framed_message
}

fn (h &Tls13ClientHandshake) transcript_hash() []u8 {
	return sha256.sum256(h.transcript)
}

// generate_ephemeral_key generates a fresh ECDHE keypair for `group` and
// returns its owner plus the public key bytes to put in key_share.
fn generate_ephemeral_key(group u16) !(EphemeralKey, []u8) {
	mut ephemeral := EphemeralKey{ group: group }
	if group == named_group_x25519 {
		mut x25519_private := x25519.PrivateKey.new() or {
			return error('quic: failed to generate ephemeral X25519 keypair: ${err.msg()}')
		}
		x25519_public := x25519_private.public_key() or {
			unsafe {
				x25519_private.free()
			}
			return error('quic: failed to encode ephemeral X25519 public key: ${err.msg()}')
		}
		public_bytes := x25519_public.bytes() or {
			unsafe {
				x25519_private.free()
			}
			return error('quic: failed to encode ephemeral X25519 public key: ${err.msg()}')
		}
		ephemeral.x25519_private = x25519_private
		return ephemeral, public_bytes
	}
	ecdhe_public, ecdhe_private := ecdsa.generate_key(nid: .prime256v1) or {
		return error('quic: failed to generate ephemeral ECDHE keypair: ${err.msg()}')
	}
	ephemeral.ecdsa_private = ecdhe_private
	defer {
		ecdhe_public.free()
	}
	public_bytes := ecdhe_public.uncompressed_bytes() or {
		ephemeral.free()
		return error('quic: failed to encode ephemeral ECDHE public key: ${err.msg()}')
	}
	return ephemeral, public_bytes
}

// Tls13ClientHandshake.start generates this client's ephemeral ECDHE
// keypair, builds ClientHello (RFC 8446 §4.1.2), and returns both the new
// handshake object (state .wait_server_hello) and the ClientHello bytes to
// send. `p.server_name` is normalised first (see normalise_client_server_name).
// `p.transport_parameters` is validated by build_client_hello itself
// (rejects any server-only parameter) before anything is allocated.
pub fn Tls13ClientHandshake.start(p ClientHandshakeParams) !(&Tls13ClientHandshake, []u8) {
	server_name := normalise_client_server_name(p.server_name)
	mut ephemeral, ecdhe_public_bytes := generate_ephemeral_key(p.group) or {
		return handshake_error(.handshake_failure, err.msg())
	}

	client_hello := build_client_hello(ClientHelloParams{
		random:               p.random
		server_name:          server_name.name
		omit_server_name:     !server_name.send_extension
		group:                p.group
		supported_groups:     p.supported_groups
		ecdhe_public_key:     ecdhe_public_bytes
		transport_parameters: p.transport_parameters
		alpn_protocols:       p.alpn_protocols
	}) or {
		ephemeral.free()
		return handshake_error(.handshake_failure, 'quic: failed to build ClientHello: ${err.msg()}')
	}

	groups := if p.supported_groups.len > 0 { p.supported_groups.clone() } else { [p.group] }
	mut h := &Tls13ClientHandshake{
		state:                .wait_server_hello
		transcript:           client_hello.clone()
		ephemeral:            ephemeral
		client_hello1:        client_hello.clone()
		client_hello_random:  p.random.clone()
		ecdhe_public_key:     ecdhe_public_bytes
		supported_groups:     groups
		transport_parameters: p.transport_parameters
		ca_bundle_pem:        p.ca_bundle_pem
		server_name:          server_name.name
		omit_server_name:     !server_name.send_extension
		alpn_protocols:       p.alpn_protocols
	}
	return h, client_hello
}

// process_server_hello handles the message immediately following
// ClientHello, which per RFC 8446 §4.1.3/§4.1.4 is either a real
// ServerHello or a HelloRetryRequest (the same wire type, distinguished by
// a magic `random` value). Returns the derived Handshake-level secrets
// once a real ServerHello completes the ECDHE exchange; Phase 3's job to
// turn `.client_secret`/`.server_secret` into actual packet-protection
// keys, once it exists.
pub fn (mut h Tls13ClientHandshake) process_server_hello_or_retry(msg HandshakeMessage, framed_message []u8) !ClientServerHelloReply {
	if h.state != .wait_server_hello {
		return handshake_error(.unexpected_message, 'quic: received ServerHello/HelloRetryRequest while in state ${h.state}')
	}
	if msg.typ != .server_hello {
		return handshake_error(.unexpected_message, 'quic: expected ServerHello or HelloRetryRequest, got ${msg.typ}')
	}
	parsed := parse_server_hello(msg.body) or {
		// Same convention as process_encrypted_extensions's identical fix:
		// parse_server_hello carries its own specific QUIC error code (via
		// error_with_code) for the unsolicited-extension class of failure;
		// only a genuine structural parse failure (plain error(), code 0)
		// should be remapped to the generic decode_error alert here.
		if err.code() != 0 {
			return err
		}
		return handshake_error(.decode_error, err.msg())
	}

	match parsed {
		ParsedHelloRetryRequest {
			// RFC 8446 §4.1.4: "if a client receives a second
			// HelloRetryRequest in the same connection ... it MUST abort
			// the handshake with an "unexpected_message" alert."
			if h.got_hello_retry_request {
				return handshake_error(.unexpected_message, 'quic: received a second HelloRetryRequest')
			}
			if parsed.cipher_suite != cipher_suite_tls_aes_128_gcm_sha256 {
				return handshake_error(.illegal_parameter, 'quic: HelloRetryRequest cipher_suite 0x${parsed.cipher_suite:04x} was not offered')
			}
			if selected_group := parsed.selected_group {
				if selected_group != named_group_secp256r1 && selected_group != named_group_x25519 {
					// This client implements only secp256r1 and x25519; a
					// server asking for anything else cannot be satisfied.
					return handshake_error(.handshake_failure, 'quic: HelloRetryRequest selected an unsupported group 0x${selected_group:04x} (only secp256r1 and x25519 are supported)')
				}
			}
			h.got_hello_retry_request = true
			// Answer with ClientHello2 (RFC 8446 §4.1.4): the same random,
			// any cookie echoed, and a fresh key share only if the HRR
			// selected a different group. A cookie-only HRR keeps the
			// already-offered share.
			mut target_group := h.ephemeral.group
			if selected_group := parsed.selected_group {
				if selected_group !in h.supported_groups {
					return handshake_error(.illegal_parameter, 'quic: HelloRetryRequest selected group 0x${selected_group:04x}, which this client did not offer in supported_groups')
				}
				if selected_group == h.ephemeral.group {
					return handshake_error(.illegal_parameter, 'quic: HelloRetryRequest selected the group the client already shared')
				}
				target_group = selected_group
			} else if parsed.cookie == none {
				return handshake_error(.illegal_parameter, 'quic: HelloRetryRequest neither requested a new group nor a cookie')
			}

			mut public_bytes := h.ecdhe_public_key.clone()
			if target_group != h.ephemeral.group {
				// A new group was selected: the old key can no longer be
				// used, and ClientHello2 carries a fresh keypair.
				h.ephemeral.free()
				ephemeral, fresh_public_bytes := generate_ephemeral_key(target_group) or {
					return handshake_error(.handshake_failure, err.msg())
				}
				h.ephemeral = ephemeral
				public_bytes = fresh_public_bytes.clone()
				h.ecdhe_public_key = public_bytes.clone()
			}
			client_hello2 := build_client_hello(ClientHelloParams{
				random:               h.client_hello_random
				server_name:          h.server_name
				omit_server_name:     h.omit_server_name
				group:                target_group
				supported_groups:     h.supported_groups
				cookie:               parsed.cookie
				ecdhe_public_key:     public_bytes
				transport_parameters: h.transport_parameters
				alpn_protocols:       h.alpn_protocols
			}) or {
				return handshake_error(.handshake_failure, 'quic: failed to build ClientHello2: ${err.msg()}')
			}
			// RFC 8446 §4.4.1: the transcript replaces ClientHello1 with
			// message_hash(ClientHello1); the HRR and ClientHello2 then
			// follow it as ordinary messages.
			h.transcript = synthetic_client_hello1_hash(h.client_hello1)
			h.transcript << framed_message
			h.transcript << client_hello2
			return ClientHelloRetry{
				client_hello: client_hello2
			}
		}
		ParsedServerHello {
			if parsed.cipher_suite != cipher_suite_tls_aes_128_gcm_sha256 {
				return handshake_error(.illegal_parameter, 'quic: ServerHello cipher_suite 0x${parsed.cipher_suite:04x} was not offered')
			}
			if parsed.key_share_group != h.ephemeral.group {
				return handshake_error(.illegal_parameter, 'quic: ServerHello key_share selected an unoffered group 0x${parsed.key_share_group:04x}')
			}

			mut shared_secret := []u8{}
			if h.ephemeral.group == named_group_x25519 {
				mut key := h.ephemeral.x25519_private or {
					return handshake_error(.handshake_failure, 'quic: no X25519 key for the negotiated group')
				}
				shared_secret = key.x25519(parsed.key_share_key_exchange) or {
					return handshake_error(.decrypt_error, 'quic: X25519 shared secret derivation failed: ${err.msg()}')
				}
			} else {
				peer_public := ecdsa.PublicKey.from_uncompressed_bytes(parsed.key_share_key_exchange,
					nid: .prime256v1
				) or {
					return handshake_error(.decode_error, 'quic: malformed ServerHello key_share: ${err.msg()}')
				}
				defer {
					peer_public.free()
				}
				mut key := h.ephemeral.ecdsa_private or {
					return handshake_error(.handshake_failure, 'quic: no ECDSA key for the negotiated group')
				}
				shared_secret = key.derive_shared_secret(peer_public) or {
					return handshake_error(.decrypt_error, 'quic: ECDHE shared secret derivation failed: ${err.msg()}')
				}
			}

			h.accumulate(framed_message)
			early_secret := derive_early_secret() or {
				return handshake_error(.handshake_failure, err.msg())
			}
			h.handshake_secrets = derive_handshake_secrets(early_secret, shared_secret, h.transcript_hash()) or { return handshake_error(.handshake_failure, err.msg()) }
			h.state = .wait_encrypted_extensions
			return h.handshake_secrets
		}
	}
}

// process_server_hello keeps the pre-HelloRetryRequest contract: it returns
// the Handshake secrets directly and fails if the server sent an HRR.
// Callers that can send ClientHello2 use process_server_hello_or_retry.
pub fn (mut h Tls13ClientHandshake) process_server_hello(msg HandshakeMessage, framed_message []u8) !HandshakeSecrets {
	reply := h.process_server_hello_or_retry(msg, framed_message)!
	match reply {
		HandshakeSecrets {
			return reply
		}
		else {
			return handshake_error(.handshake_failure, 'quic: HelloRetryRequest received; use process_server_hello_or_retry')
		}
	}
}

// process_encrypted_extensions handles EncryptedExtensions (RFC 8446
// §4.3.1), the first message protected under the Handshake-level keys.
//
// `peer_initial_scid` is the Source Connection ID this client actually
// observed on the server's first Initial/Handshake packet -- RFC 9001
// §8.2 requires the `initial_source_connection_id` transport parameter to
// match it exactly, a check this function does since it is the first
// point that parameter's value is available.
//
// `original_dcid` is the Destination Connection ID THIS CLIENT chose for
// its own very first Initial packet, and `retry_scid` is the Retry
// packet's Source Connection ID if (and only if) a Retry occurred (RFC
// 9000 §7.3, the anti-tampering check: these two transport parameters
// let the client detect an off-path attacker that injected a spoofed
// Retry or otherwise interfered with connection establishment). All
// three values come from Phase 4/9 (packet headers, QuicConn), not yet
// built, so callers must supply them explicitly until then.
pub fn (mut h Tls13ClientHandshake) process_encrypted_extensions(msg HandshakeMessage, framed_message []u8, peer_initial_scid []u8, original_dcid []u8, retry_scid ?[]u8) ! {
	if h.state != .wait_encrypted_extensions {
		return handshake_error(.unexpected_message, 'quic: received EncryptedExtensions while in state ${h.state}')
	}
	if msg.typ != .encrypted_extensions {
		return handshake_error(.unexpected_message, 'quic: expected EncryptedExtensions, got ${msg.typ}')
	}
	extensions := parse_encrypted_extensions(msg.body) or {
		// parse_encrypted_extensions carries its own specific QUIC error
		// code (via error_with_code) for the "extension not permitted
		// here" class of failure (RFC 8446 §4.2's unsupported_extension
		// alert) -- only a genuine structural parse failure (a plain
		// error(), which defaults to code 0) should be remapped to the
		// generic decode_error alert here.
		if err.code() != 0 {
			return err
		}
		return handshake_error(.decode_error, err.msg())
	}

	// RFC 9001 §8.1: ALPN is mandatory for QUIC (no fallback protocol-
	// negotiation mechanism), so a missing extension is treated the same
	// as an explicit mismatch -- both mean no application protocol was
	// agreed.
	alpn_ext := find_extension(extensions, ext_alpn) or {
		return handshake_error(.no_application_protocol, 'quic: EncryptedExtensions missing mandatory alpn extension')
	}
	selected_protocol := decode_alpn_response(alpn_ext.data) or {
		return handshake_error(.decode_error, 'quic: malformed alpn extension: ${err.msg()}')
	}
	if selected_protocol !in h.alpn_protocols {
		return handshake_error(.no_application_protocol, 'quic: server selected ALPN protocol "${selected_protocol}" which this client did not offer')
	}
	h.negotiated_alpn = selected_protocol

	tp_ext := find_extension(extensions, ext_quic_transport_parameters) or {
		// RFC 9001 §8.2 mandates the specific missing_extension alert
		// (-> QUIC error 0x016d) for this exact case, not a generic
		// handshake_failure (Codex P2, pullrequestreview-4791164664).
		return handshake_error(.missing_extension, 'quic: EncryptedExtensions missing mandatory quic_transport_parameters extension')
	}
	// RFC 9000 §18.2/§7.3: an invalid or authentication-failing transport
	// parameter is a TRANSPORT_PARAMETER_ERROR (0x08), never a TLS decode
	// alert -- this applies uniformly to every failure below, not just
	// the new connection-ID checks, since decode_transport_parameters
	// itself already enforces several RFC 9000 §18.2 bounds internally.
	peer_params := decode_transport_parameters(tp_ext.data) or {
		return transport_parameter_error('quic: malformed quic_transport_parameters: ${err.msg()}')
	}
	scid := peer_params.initial_source_connection_id or {
		return transport_parameter_error('quic: peer transport parameters missing mandatory initial_source_connection_id')
	}

	if scid != peer_initial_scid {
		return transport_parameter_error('quic: initial_source_connection_id in transport parameters does not match the packet header SCID')
	}

	// A server using a zero-length connection ID has no connection ID for
	// stateless_reset_token or preferred_address's new connection ID to be
	// ANYTHING to do with -- both parameters presuppose the server issues
	// real, routable connection IDs (a stateless reset token authenticates
	// a specific future CID; preferred_address supplies a brand new one),
	// which is contradictory with having chosen not to have one at all.
	// decode_transport_parameters/decode_preferred_address parse each field
	// independently and can't see this cross-field inconsistency; only the
	// caller holding peer_initial_scid can (Codex P2, pullrequestreview-
	// 4791164664).
	if peer_initial_scid.len == 0 {
		if peer_params.stateless_reset_token != none {
			return transport_parameter_error('quic: peer transport parameters include stateless_reset_token but the server is using a zero-length connection ID')
		}
		if peer_params.preferred_address != none {
			return transport_parameter_error('quic: peer transport parameters include preferred_address but the server is using a zero-length connection ID')
		}
	}

	orig_dcid := peer_params.original_destination_connection_id or {
		return transport_parameter_error('quic: peer transport parameters missing mandatory original_destination_connection_id')
	}

	if orig_dcid != original_dcid {
		return transport_parameter_error("quic: original_destination_connection_id in transport parameters does not match this client's actual first Initial DCID")
	}

	if expected_retry_scid := retry_scid {
		peer_retry_scid := peer_params.retry_source_connection_id or {
			return transport_parameter_error('quic: a Retry occurred but peer transport parameters are missing mandatory retry_source_connection_id')
		}

		if peer_retry_scid != expected_retry_scid {
			return transport_parameter_error("quic: retry_source_connection_id in transport parameters does not match the Retry packet's SCID")
		}
	} else if peer_params.retry_source_connection_id != none {
		return transport_parameter_error('quic: peer transport parameters include retry_source_connection_id but no Retry occurred')
	}

	h.accumulate(framed_message)
	h.peer_transport_parameters = peer_params
	h.state = .wait_certificate
}

// process_certificate_or_request handles the message immediately following
// EncryptedExtensions, which per RFC 8446 §4.1.4 is either an optional
// CertificateRequest or the mandatory Certificate. v1 supports no
// client-cert auth (there is no client identity to offer), so a
// CertificateRequest is rejected outright here rather than answered with
// an empty Certificate -- PROGRESS.md's stated scope for this. The
// verified chain is stored internally (`h.verified_chain`); the caller has
// no other way to reach it, since that field is private -- the only
// observable effect of success is the state advancing to
// .wait_certificate_verify.
pub fn (mut h Tls13ClientHandshake) process_certificate_or_request(msg HandshakeMessage, framed_message []u8) ! {
	if h.state != .wait_certificate {
		return handshake_error(.unexpected_message, 'quic: received Certificate/CertificateRequest while in state ${h.state}')
	}
	if msg.typ == .certificate_request {
		return handshake_error(.handshake_failure, 'quic: server requested client certificate authentication, which v1 does not support')
	}
	if msg.typ != .certificate {
		return handshake_error(.unexpected_message, 'quic: expected Certificate, got ${msg.typ}')
	}
	parsed := parse_certificate(msg.body) or {
		// Same convention as process_server_hello/process_encrypted_extensions/
		// process_certificate_verify: parse_certificate carries its own
		// specific QUIC error code (via error_with_code) for the
		// illegal-CertificateEntry-extension class of failure; only a
		// genuine structural parse failure (plain error(), code 0) should
		// be remapped to the generic decode_error alert here.
		if err.code() != 0 {
			return err
		}
		return handshake_error(.decode_error, err.msg())
	}
	// RFC 8446 §4.4.2: "certificate_request_context: ... Otherwise (in the
	// case of server authentication), this field SHALL be zero length."
	// v1 never sends a CertificateRequest of its own (no post-handshake
	// auth, out of scope), so every Certificate this client ever receives
	// is exactly that "server authentication" case -- a non-empty context
	// here is always a MUST-violation, not something that depends on
	// caller-supplied state the way parse_certificate's own doc comment
	// defers cipher_suite/version-style checks to this layer.
	if parsed.certificate_request_context.len != 0 {
		return handshake_error(.illegal_parameter, 'quic: Certificate certificate_request_context must be empty for server authentication, got ${parsed.certificate_request_context.len} bytes')
	}
	verified := verify_server_certificate_chain(parsed, h.ca_bundle_pem, h.server_name) or {
		return handshake_error(.bad_certificate, err.msg())
	}

	h.accumulate(framed_message)
	h.verified_chain = verified
	h.certificate_transcript_hash = h.transcript_hash()
	h.state = .wait_certificate_verify
}

// process_certificate_verify handles CertificateVerify (RFC 8446 §4.4.3),
// checking the server's signature over
// Transcript-Hash(ClientHello...Certificate) (captured when Certificate
// was processed, per that message type's own §4.4.3 requirement) against
// the verified chain's leaf public key.
pub fn (mut h Tls13ClientHandshake) process_certificate_verify(msg HandshakeMessage, framed_message []u8) ! {
	if h.state != .wait_certificate_verify {
		return handshake_error(.unexpected_message, 'quic: received CertificateVerify while in state ${h.state}')
	}
	if msg.typ != .certificate_verify {
		return handshake_error(.unexpected_message, 'quic: expected CertificateVerify, got ${msg.typ}')
	}
	cv := parse_certificate_verify(msg.body) or {
		// Same convention as process_server_hello/process_encrypted_extensions:
		// parse_certificate_verify carries its own specific QUIC error code
		// (via error_with_code) for the unoffered-algorithm class of
		// failure; only a genuine structural parse failure (plain error(),
		// code 0) should be remapped to the generic decode_error alert here.
		if err.code() != 0 {
			return err
		}
		return handshake_error(.decode_error, err.msg())
	}
	h.verified_chain.verify_certificate_verify_signature(cv, .server, h.certificate_transcript_hash) or {
		return handshake_error(.decrypt_error, err.msg())
	}

	h.accumulate(framed_message)
	h.state = .wait_finished
}

// process_finished handles the server's Finished (RFC 8446 §4.4.4),
// verifying its verify_data against Transcript-Hash(ClientHello...
// CertificateVerify), then derives the application traffic secrets and
// computes+returns this client's own Finished message (framed, ready to
// send) -- both keyed off the transcript hash as it stood at the moment
// each computation needed it, not the final post-client-Finished
// transcript.
pub fn (mut h Tls13ClientHandshake) process_finished(msg HandshakeMessage, framed_message []u8) !([]u8, ApplicationSecrets) {
	if h.state != .wait_finished {
		return handshake_error(.unexpected_message, 'quic: received Finished while in state ${h.state}')
	}
	if msg.typ != .finished {
		return handshake_error(.unexpected_message, 'quic: expected Finished, got ${msg.typ}')
	}
	ok := verify_finished(h.handshake_secrets.server_secret, h.transcript_hash(), msg.body) or {
		return handshake_error(.decrypt_error, err.msg())
	}
	if !ok {
		return handshake_error(.decrypt_error, 'quic: server Finished verify_data does not match')
	}

	h.accumulate(framed_message)
	h.application_secrets = derive_application_secrets(h.handshake_secrets.handshake_secret, h.transcript_hash()) or { return handshake_error(.handshake_failure, err.msg()) }

	client_verify_data := compute_finished_verify_data(h.handshake_secrets.client_secret, h.transcript_hash()) or { return handshake_error(.handshake_failure, err.msg()) }
	client_finished := encode_handshake_message(.finished, client_verify_data) or {
		return handshake_error(.handshake_failure, err.msg())
	}
	h.accumulate(client_finished)

	h.state = .connected
	return client_finished, h.application_secrets
}
