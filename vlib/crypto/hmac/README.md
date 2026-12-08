## Description

`crypto.hmac` implements HMAC (Keyed-Hashing for Message Authentication) as
defined in [RFC 2104](https://tools.ietf.org/html/rfc2104): a message
authentication code built from a hash function and a secret key. The
implementation is based on Go's `crypto/hmac`.

Two APIs are available:

- `hmac.new(key, data, hash_func, blocksize)` computes a one-shot HMAC for any
  hash function.
- `hmac.new_hmac(h, key)` returns a keyed `Hmac` for many messages with one key.
  It supports `crypto.sha1`, `crypto.sha256` and `crypto.sha512` digests, and its
  `write`, `sum_into` and `reset` methods do not allocate.
- `hmac.equal(mac1, mac2)` compares two MACs in constant time.

```v
import crypto.hmac
import crypto.sha256

fn main() {
	key := 'key'.bytes()
	data := 'message'.bytes()
	mac := hmac.new(key, data, sha256.sum256, sha256.block_size)

	mut h := hmac.new_hmac(sha256.new, key)
	mut out := []u8{len: h.size()}
	h.write(data) or { panic(err) }
	h.sum_into(mut out)

	assert hmac.equal(out, mac)
}
```
