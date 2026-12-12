# sha256d

SHA-256d (double SHA-256) for V, with a low-level state API for workloads that
hash many messages sharing a whole-block prefix.

For a plain single SHA-256, use `crypto.sha256`. This module is for double
hashing and for midstate reuse.

## Usage

```v
import encoding.hex
import x.crypto.sha256d

fn main() {
	println(hex.encode(sha256d.sum256d('hello'.bytes())))

	// Compress a whole-block prefix once, then finish many messages.
	prefix := []u8{len: 64}
	mid := sha256d.midstate(prefix)
	rest := []u8{len: 16}
	state := sha256d.sum_from_midstate(mid, u64(64), rest)
	println(hex.encode(sha256d.state_to_bytes(state)))
}
```

## API

| Function | Description |
|---|---|
| `sum256(data)` | SHA-256 digest |
| `sum256d(data)` | double SHA-256 digest |
| `sum256_state(data)` / `sum256d_state(data)` | digest as 8 state words |
| `initial_state()` | SHA-256 initial value |
| `compress(mut state, block)` | one 64-byte block |
| `midstate(prefix)` | state after a whole-block prefix |
| `sum_from_midstate(mid, prefix_len, rest)` | finish a message from a midstate |
| `sumd_from_midstate(mid, prefix_len, rest)` | double-hash variant |
| `state_to_bytes(state)` / `state_from_bytes(digest)` | conversion helpers |

`block_size` (64) and `digest_size` (32) are exported constants.

## Tests

```sh
v test vlib/x/crypto/sha256d/
```
