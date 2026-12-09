# age testkit vectors

These files are the official age test vectors from
[C2SP/CCTV](https://github.com/C2SP/CCTV), directory `age/testdata`, fetched
from `https://raw.githubusercontent.com/C2SP/CCTV/main/age/testdata/` (the
testkit originally lived in `FiloSottile/age/testdata/testkit`). Each file has
a textual header with metadata, an empty line, and then an age file, possibly
zlib-compressed and/or ASCII-armored. See the
[testkit README](https://github.com/C2SP/CCTV/tree/main/age) for the format.

The vectors are licensed under Zero-Clause BSD, CC0 1.0 or the Unlicense, at
your choice. Copyright (c) 2022 The age Authors.

## Coverage

128 vectors are committed and all are checked by `testkit_test.v`:

- X25519 recipient, scrypt passphrase, header parsing, HMAC, STREAM payload
  and ASCII armor vectors.
- Failure vectors are checked for the expected error class: `no match`,
  `HMAC failure`, `header failure`, `payload failure` or `armor failure`.

Not included, because the corresponding recipient types are not implemented:

- `hybrid*` and `mlkem*` vectors (MLKEM768-X25519 / X-Wing).
- `plugin*` vectors (plugin recipients).
- `ssh*` vectors (SSH recipients).
- `p256*` vectors (tagged P-256 hardware-key recipients).
- `armor_hybrid` (armor over a hybrid recipient).

For payload-failure vectors the testkit hashes the plaintext released before
the error. This API releases no plaintext when decryption fails, so there is
nothing to compare beyond the error class.
