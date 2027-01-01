## Description

`crypto.secret` provides secure erasure primitives for cryptographic secrets,
inspired by Go's experimental `runtime/secret` package (`GOEXPERIMENT=runtimesecret`,
added in Go 1.26 for forward secrecy). The erasure loop lives in an opaque C
helper that writes through a `volatile` pointer, so an optimizing C compiler
cannot drop the stores as dead writes.

## API

- `zeroize(mut buf)` overwrites the `len` bytes of a `[]u8` with zero.
- `zero_value(mut value)` overwrites all bytes of a plain value (including struct
  padding). `T` must not contain references; strings, slices, maps, pointers,
  and structs holding references are rejected.
- `wipe_memory(ptr, size)` is the `@[unsafe]` primitive underneath both helpers;
  the caller must guarantee `size` writable bytes. It is defined in a `.c.v`
  file, so it is available on C backends only.
- `with_secret(mut key, f) !T` calls `f` and wipes `key` in a `defer` before
  returning, on normal returns, error returns, and unwound panics.
- `with_two_secrets(mut key_a, mut key_b, f) !T` does the same for two buffers.
- `with_secret_value(mut value, f) !R` wipes a plain value (for example a
  fixed-size key array) on every exit path of `f`.

## What is guaranteed

The bytes of the buffers and values explicitly passed through these functions
are overwritten with zeros through volatile stores before the call returns.
`zeroize` only wipes `buf.len` bytes; capacity beyond `len` (as left by `trim`)
is not touched. Nothing here changes a slice's length or reaches copies of the
same bytes made elsewhere.

`defer`-based helpers run when a panic unwinds through `defer` frames, which
requires `recover()` to be reachable in the program (see `builtin.recover`).
For a panic that terminates the process without unwinding, no wipe is promised.

## What is not guaranteed

Unlike Go's `runtime/secret.Do`, V has no compiler or runtime secret mode:

- CPU registers, stack slots, and compiler-generated temporaries inside `f`
  are **not** erased.
- Heap allocations made inside `f` (for example by `append` or string
  formatting) are not tracked or zeroed by the GC before reuse.
- Global variables and panicked values holding secret data are not erased.
- Do not encode confidential information in pointer addresses; runtime GC data
  structures can retain pointer values.

Keep secret handling inside `with_secret`, avoid allocating while holding a
secret, and do not retain copies of the buffer or its backing array.

## Example

```v
import crypto.secret

fn derive(mut key []u8) !int {
	return secret.with_secret(mut key, fn (mut k []u8) !int {
		// use k ...
		return k.len
	})!
}

fn main() {
	mut key := []u8{len: 32, init: 0x5a}
	assert derive(mut key)! == 32
	assert key.all(it == 0)
}
```
