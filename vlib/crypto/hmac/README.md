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

Both APIs wipe their temporary copies of the key. An `Hmac` keeps states that are equivalent to
the key: call its `wipe` method to wipe them when you are done. Every copy of an `Hmac` value
shares them, so after `wipe` through any copy, using any copy panics, and a second `wipe` does
nothing. The method is not called `free`, so that `-autofree` never calls it by itself. Your own
key array is never changed, so wipe it yourself with `crypto.subtle.secure_zero`.

What the hash functions leave in memory is not wiped:

- Values that they keep on the stack.
- With `hmac.new`, the hash of a key that is longer than `blocksize`, and the copies of the padded
  key that some hash functions make. `crypto.ripemd160` and `crypto.blake3` make them, and so do the
  SHA functions when `blocksize` is not their own block size. `crypto.md5` makes them in programs
  built with `-autofree` or `-ownership`. `hmac.new_hmac` leaves neither in heap memory.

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
	// wipe the keyed states
	unsafe { h.wipe() }
}
```
