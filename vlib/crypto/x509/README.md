# crypto.x509

`parse_pem(text)!` skips other PEM blocks and reads the first `CERTIFICATE` block.
`parse_der(bytes)!` reads one
complete DER certificate and returns its version, serial, issuer and subject attribute
maps, validity times, DNS and IP subject alternative names, and original bytes. Attribute
map keys are dotted OIDs; `common_name()` and `organization()` retrieve common subject values.
Repeated attributes use the last value. Unknown extensions and unsupported directory
string types are skipped. Common UTF-8, ASCII, and BMP directory strings are decoded;
TeletexString is skipped.

The parser checks certificate structure, bounded DER lengths, duplicate extensions, and
calendar/time encodings. Both version 2 unique identifiers and version 3 extensions are
handled. Parsing does not validate a certificate's signature, trust chain, validity period,
key usage, or critical extensions.

`certificate.check_host(name)!` checks an ASCII DNS hostname, ignoring case and accepting
a final dot. A wildcard matches exactly one leftmost label. SAN identities take precedence;
if a SAN extension is present without DNS names, matching fails. When SAN is absent, the
subject common name is accepted for legacy compatibility. This CN fallback is not the
modern SAN-only TLS policy. IP reference identities are rejected; `check_host` does not
match IP SANs, and full certificate verification is not provided. Use IDNA ASCII names
for international domains.

## Building requests and certificates

`CsrOptions` describes a subject (`common_name`, `organization`,
`organizational_unit`, `country`, `state`, `locality`) and its alternative names
(`dns_names`, `ip_addresses`, IPv4 or IPv6).

`create_certificate_request(options, signer)!` builds and signs a PKCS#10 request,
returning a `CertificateRequest` with `subject`, `dns_names`, `ip_addresses`,
`public_key`, `signature_algorithm`, and `raw` fields. `to_der()` and `to_pem()` return
the encoded request. `parse_certificate_request(der)!` and
`parse_certificate_request_pem(text)!` parse requests without verifying the signature.

`create_self_signed_certificate(options, signer)!` builds and signs a version 3
self-signed certificate and returns the existing parsed `Certificate` type.
`CertificateOptions` embeds `CsrOptions` and adds `serial` (random when empty),
`not_before`/`not_after` (now and one year later when zero), and `is_ca`, which sets the
critical basicConstraints extension. `certificate.to_pem()` encodes a parsed certificate.

A `Signer` carries a `SignatureAlgorithm` (`ed25519`, `ecdsa_with_sha256`, or
`sha256_with_rsa`), the raw subject public key bits, and a signing callback.
`new_ed25519_signer(private_key)!` builds one from a `crypto.ed25519` private key;
other key types supply their own callback. Signing is pure V: Ed25519 is implemented in
`crypto.ed25519`, and no new C dependency is introduced.

```v
import crypto.ed25519
import crypto.x509

fn main() {
	seed := []u8{len: 32, init: 7}
	signer := x509.new_ed25519_signer(ed25519.new_key_from_seed(seed))!
	request := x509.create_certificate_request(x509.CsrOptions{
		common_name: 'device.example.com'
		dns_names:   ['device.example.com']
	}, signer)!
	println(request.to_pem())
}
```

A supplied certificate serial number must be positive and fit in 20 DER content octets,
including the leading zero required when the most significant bit is set.
