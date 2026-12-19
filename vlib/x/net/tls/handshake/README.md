# tls.handshake

The TLS 1.3 handshake core ([RFC 8446](https://www.rfc-editor.org/rfc/rfc8446)) handles
ClientHello and ServerHello, the key schedule, the handshake transcript and the encrypted
handshake messages. The transport handles record or packet framing and encryption.

## Choosing a transport

Both constructors return a `HandshakeCore`. Choose the transport when creating it.

- `new_tls_handshake(server_name, options)` creates a core for TLS records over TCP.
  `tls.Conn` uses this mode. It supports KeyUpdate and returns record keys and IVs.
- `new_quic_handshake(server_name, options)` also supplies header protection keys.
  The caller handles QUIC packets and CRYPTO stream reassembly. V's `net.quic` module
  currently uses its own handshake implementation.

Use `traffic_keys()` in either mode. Record-specific methods such as
`next_application_key_material()` and `take_buffered_handshake_bytes()` return an error in
QUIC mode. The same applies to `peer_transport_parameters()` and
`is_hello_retry_request_received()` in record mode.

```v
import x.net.tls.handshake

fn main() {
	mut hs := handshake.new_tls_handshake('example.com')!
	client_hello := hs.create_client_hello()!
	println(client_hello.len)
}
```

`HandshakeOptions` (defined in `state_machine.v`) configures ALPN, the certificate validator, the
initial and preference-ordered supported groups, cipher suites, and signature algorithms.
Empty lists keep the built-in defaults. The selected signature algorithms also constrain
which server `CertificateVerify` schemes the client accepts. The constructors use system
roots by default. On platforms without a supported PEM bundle, including Windows,
[provide an explicit validator](../pki/README.md#system-roots-and-explicit-trust-stores).

## File map

```
state_machine.v       the unified core vocabulary + HandshakeCore: states,
                      HandshakeOptions, the struct + constructors, the state cursor,
                      create_client_hello, the receive lifecycle, and the ServerHello/HRR
                      and encrypted-flight phase transitions
state_machine_extra.v the core's intake plumbing + terminal-failure primitives: the
                      reassembly buffer, the receive/dispatch routing, and
                      classify_failure / fail_with / failure_alert
key_exchange.v        the core's ECDHE methods: key share, public share,
                      peer-share validation and secret derivation
core_guarded.v        One-sided surfaces of the core (is_quic-guarded): TLS-record side
                      — reassembly_len accessor and the KeyUpdate ratchet that
                      returns the next generation's key material; QUIC side — peer
                      transport params and the HRR flag (the key accessors are shared)
client_hello.v        validate options, build the §4.1.2 ClientHello
server_hello.v        decode ServerHello / HelloRetryRequest + agreement checks
server_flight.v       decode EncryptedExtensions/Certificate/CertificateVerify/Finished
certificate_verify.v  verify the §4.4.3 CertificateVerify (pure, no state change)
key_schedule.v        §7.1 HKDF ladder, HashAlgorithm, phase secret derivations,
                      the shared KeyMaterial/TrafficKeys handles, the public
                      traffic_keys() accessor, and the
                      retained secret holders with their §7.5 lifecycle
transcript.v          running transcript the schedule and CertificateVerify hash over
messages.v            HandshakeType/NamedGroup/SignatureScheme/CipherSuite + header
aead.v                cipher-suite → AEAD/hash helpers
alert.v               §6 alert vocabulary; quic_connection_error (§4.8) mapping
post_handshake.v      NewSessionTicket and KeyUpdate parsing
```

Each `*_test.v` sits beside its source.

## Lifecycle and safety invariants

- **Secret zeroization.** Every terminal path funnels through one teardown that pairs
  `fail_and_zeroize_secrets()` with a wipe of the adapter's own key holders, so no path wipes one
  layer and forgets the other. Clearing verbs form four tiers: `release_*` (drop a whole
  handle/slot/buffer not itself scrubbed), `wipe_*` (zero bytes/handles then drop), `zeroize_*`
  (secret material under §7.5 lifecycle rules), `destroy_*` (whole-adapter teardown); `take_*`
  is orthogonal (an ownership move, not a clear).
- **Atomic failure classification.** The private `classify_failure(alert, message)` pins the alert
  returned by `failure_alert()`, zeroizes secrets and returns the error. Parse sites use
  `fail_with()` to extract `err.msg()`.
- **Named phase material.** Handshake and application traffic secrets are stored as flat
  `[]u8` fields keyed by direction and phase (`c_hsk_tsec`, `s_hsk_tsec`, `c_app_tsec` and
  `s_app_tsec`). The caller owns the returned `TrafficKeys` generation. It contains one
  `KeyMaterial` per direction. QUIC also uses the header protection field. Both phases
  share one reassembly buffer for inbound bytes.
- **One state machine.** `HandshakeState` is the single public enum, mirroring the client
  states of RFC 8446 Appendix A.1 (`start`, `wait_sh`, `wait_ee`, `wait_cert_cr`, `wait_cert`,
  `wait_cv`, `wait_finished`, `connected`, plus an implementation `failed`). It is itself the
  ordering cursor. `is_handshake_message_accepted()` checks the order of EncryptedExtensions,
  optional CertificateRequest, Certificate, CertificateVerify and Finished. `state()` returns
  the cursor directly.
- A requested empty client Certificate is deferred until the server Finished is verified,
  preserving the RFC 8446 server-flight transcript; the client Finished then includes it.
- **Key-material readiness** is inferred from `state()`: handshake keys are installable once the
  core leaves `start`/`wait_sh`, and application keys at `connected`. A `.failed` handshake has
  already wiped its schedule, so it never presents stale readiness.
- **Phase-checked input.** `receive_initial_bytes()` accepts input only in
  `wait_sh` and `receive_handshake_bytes()` only while the flight is in progress (`wait_ee` through
  `wait_finished`); out-of-phase calls are rejected without consuming input or discarding usable
  keys. The entry points carry the phase in their names rather than as an argument, and the
  returned `HandshakeMessage` does not store it.
- **Transcript bound.** `transcript.v` caps the running transcript (`max_transcript_len`) so a peer
  cannot grow the buffer indefinitely with legal-size records that never complete the flight.

The core owns handshake ordering, transcript updates, certificate validation (via `tls.pki`), the
key schedule, and the reassembly buffer. It delegates certificate trust decisions entirely to
`tls.pki` and never touches records or packets.

## Testing

```
./v test vlib/x/net/tls/handshake/
```

Covers the RFC 8448 §3 key-schedule and transcript vectors, ServerHello/HRR codecs against
hand-built and malformed fixtures, the full HRR state-machine path (group change, cookie echo,
cipher-suite binding, replay rejection), alert classification, and CertificateVerify
scheme-vs-key-type and curve binding. The complete flight is exercised end to end against the
in-repo fake server (`vlib/x/net/tls/fakeserver/`).
