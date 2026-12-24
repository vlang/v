# x.securemap

`x.securemap` is an opt-in map for untrusted keys that resists hash-flooding
(HashDoS) attacks. It does not change V's builtin map hashing.

V's builtin maps use fixed hash constants (`map_hash_k0..k2`). When keys come
from an untrusted source, an attacker who knows those constants can construct
many keys in the same bucket and turn an O(1) expected lookup into O(n).
`SecureMap[V]` hashes each key with keyed BLAKE2b (PMAC-256) using a per-instance
random 16-byte secret before storing the digest in an ordinary V map. Without
the secret, a caller cannot choose keys that collide, and digests are uniformly
distributed over 256 bits. Exact key equality is still checked inside the
digest bucket, so no hash collision can alias two distinct keys.

```v
import x.securemap

fn main() {
	mut sessions := securemap.new[string]()!
	sessions.set('untrusted-token', 'alice')
	assert sessions.contains('untrusted-token')
	assert sessions.get('untrusted-token') or { '' } == 'alice'
	println('sessions: ${sessions.len()}')
	assert sessions.delete('untrusted-token')
	assert sessions.len() == 0
}
```

## API

- `securemap.new[V]() !SecureMap[V]` — creates a map with a fresh random secret.
- `securemap.with_secret[V](secret []u8) !SecureMap[V]` — explicit secret
  (at least 16 bytes) for reproducible tests; prefer `new()` in production.
- `set(key, value)`, `get(key) ?V`, `contains(key)`, `delete(key) bool`,
  `len()`, `keys()`, `clear()`.

## Security notes

- The secret is held in the `SecureMap` value. Do not serialize it or copy it
  into untrusted output; copying a `SecureMap` copies its secret.
- Lookup time depends on key length (hashing) and on the number of entries in
  one digest bucket, which is 1 except for a 256-bit collision. This is not a
  constant-time map and does not hide key lengths or access patterns.
- `SecureMap` protects only code that opts into it. It complements, rather
  than replaces, V's builtin maps for trusted keys.
