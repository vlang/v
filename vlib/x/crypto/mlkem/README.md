# mlkem

Pure-V implementation of ML-KEM (FIPS 203), the post-quantum key encapsulation
mechanism used by TLS hybrid key exchange.

## Variants

`Kind` selects a FIPS 203 parameter set: `.ml_kem_512`, `.ml_kem_768` or
`.ml_kem_1024`. A `Kind` also reports `name()`, `encapsulation_key_size()`,
`decapsulation_key_size()` and `ciphertext_size()`.

## API

- `keygen(kind) !(EncapsulationKey, DecapsulationKey)` generates a fresh keypair
  from `crypto.rand`.
- `encaps(ek) !([]u8, []u8)` returns `(ciphertext, shared_secret)`.
- `decaps(dk, ciphertext) ![]u8` returns the shared secret. A well-formed but
  tampered ciphertext is implicitly rejected (FIPS 203 fallback secret), not an
  error; only malformed lengths or a zeroized key error.
- `encapsulation_key_from_bytes(kind, raw) !EncapsulationKey` and
  `decapsulation_key_from_bytes(kind, raw) !DecapsulationKey` validate and wrap
  encoded keys.
- `EncapsulationKey` exposes `bytes()`, `kind()` and `equal(other)`.
- `DecapsulationKey` exposes `bytes()`, `kind()`, `encapsulation_key()`,
  `zeroize()` and `is_zeroized()`.
- `keygen_derand(kind, d, z)` and `encaps_derand(ek, m)` are deterministic
  test-only helpers for known-answer vectors. Production code must use `keygen`
  and `encaps`.

## Tests

`mlkem_test.v` holds FIPS 203 KAT hashes and structural tests,
`mlkem_variants_test.v` round-trips every variant plus tamper and wrong-key
rejection, `mlkem_determinism_test.v` pins deterministic-API regression vectors,
and `acvp_test.v` checks the NIST ACVP corpus embedded from `testdata/`.

Used by `net.tls` for hybrid `X25519MLKEM768` and for the raw ML-KEM 512/768/1024
named groups.
