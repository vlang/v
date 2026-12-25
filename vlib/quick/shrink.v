// Shrinking and replay for property tests.
//
// A failing run is reduced by replaying prefixes and smaller draws of its
// recorded tape. Every candidate is verified by regenerating the value and
// re-running the property, so a report never accepts a passing case. The
// final tape is encoded into a token that reproduces the shrunken value.
module quick

import encoding.base64

// Failure describes a failing property case.
pub struct Failure[T] {
pub:
	// value is the smallest counterexample the shrinker found.
	value T
	// rendered is value as the generator renders it.
	rendered string
	// cases is the 1-based index of the generated case that failed.
	cases int
}

// Report is a shrunken failure together with a token that reproduces it.
pub struct Report[T] {
pub:
	failure Failure[T]
	// token replays the shrunken counterexample with replay().
	token string
}

// check_report runs prop against up to cfg.max_count generated values.
//
// It returns none when every case passes. On the first failure it shrinks the
// counterexample within cfg.shrink_budget property evaluations and returns a
// Report whose token reproduces the shrunken value with replay().
//
// Shrinking assumes generators are deterministic given the draws they consume
// from the Rng. A generator with hidden mutable state may shrink poorly, but
// candidates are always re-checked, so it cannot turn a passing case into a
// reported failure.
pub fn check_report[T](mut gen Generator[T], prop fn (v T) bool, cfg Config) ?Report[T] {
	max := if cfg.max_count > 0 { cfg.max_count } else { 100 }
	budget := if cfg.shrink_budget > 0 { cfg.shrink_budget } else { 0 }
	mut rng := new_rng(cfg.seed)
	for i in 0 .. max {
		case_start := rng.tape.len
		v := gen.generate(mut rng)
		if !prop(v) {
			case_tape := rng.tape[case_start..].clone()
			shrunk_tape := shrink_tape[T](mut gen, prop, case_tape, budget)
			// Regenerate the shrunken value and drop draws it does not use.
			mut replay_rng := new_replay_rng(shrunk_tape)
			shrunk := gen.generate(mut replay_rng)
			token_tape := if replay_rng.exhausted() {
				shrunk_tape
			} else {
				shrunk_tape[..replay_rng.replay_pos].clone()
			}
			return Report[T]{
				failure: Failure[T]{
					value:    shrunk
					rendered: gen.render(shrunk)
					cases:    i + 1
				}
				token:   encode_token(token_tape)
			}
		}
	}
	return none
}

// replay reproduces a recorded counterexample from a Report token.
//
// It returns an error when the token is malformed or when the property no
// longer fails on the regenerated value, which signals drift in the generator
// or in the property since the token was recorded.
pub fn replay[T](mut gen Generator[T], prop fn (v T) bool, token string) !Failure[T] {
	tape := decode_token(token)!
	mut rng := new_replay_rng(tape)
	value := gen.generate(mut rng)
	if rng.exhausted() {
		return error('quick: replay token exhausted before generating a value')
	}
	if prop(value) {
		return error('quick: replay token no longer fails')
	}
	return Failure[T]{
		value:    value
		rendered: gen.render(value)
		cases:    1
	}
}

// replay_value regenerates a value from tape, or returns none when the tape is
// too short for the generator.
fn replay_value[T](mut gen Generator[T], tape []u64) ?T {
	mut rng := new_replay_rng(tape)
	value := gen.generate(mut rng)
	if rng.exhausted() {
		return none
	}
	return value
}

// is_failing reports whether tape regenerates a value that breaks prop.
fn is_failing[T](mut gen Generator[T], prop fn (v T) bool, tape []u64) bool {
	value := replay_value[T](mut gen, tape) or { return false }
	return !prop(value)
}

// shrink_tape minimizes the draw tape of one failing case.
//
// It first shortens the tape to the shortest failing prefix, then lowers
// individual draws with a binary search. Every accepted candidate was checked
// with the property, so the result always fails. It is minimal for the tried
// candidates, not provably minimal, and it stops when budget evaluations are
// spent.
fn shrink_tape[T](mut gen Generator[T], prop fn (v T) bool, tape []u64, budget int) []u64 {
	mut remaining := budget
	mut best := tape.clone()
	mut shortened := true
	for shortened {
		shortened = false
		for len in 0 .. best.len {
			if remaining <= 0 {
				return best
			}
			remaining--
			if is_failing[T](mut gen, prop, best[..len]) {
				best = best[..len].clone()
				shortened = true
				break
			}
		}
	}
	mut improved := true
	for improved {
		improved = false
		for i in 0 .. best.len {
			if best[i] == 0 {
				continue
			}
			mut lo := u64(0)
			mut hi := best[i]
			mut found := best[i]
			for lo < hi {
				if remaining <= 0 {
					return best
				}
				mid := lo + (hi - lo) / 2
				mut candidate := best.clone()
				candidate[i] = mid
				remaining--
				if is_failing[T](mut gen, prop, candidate) {
					hi = mid
					found = mid
				} else {
					lo = mid + 1
				}
			}
			if found < best[i] {
				best[i] = found
				improved = true
			}
		}
	}
	return best
}

// Token format: `q1.<base64 payload>.<8 hex checksum>`. The payload is a
// version byte, a big-endian u32 draw count, then that many big-endian u64
// draws. The checksum is FNV-1a over the payload, so a corrupted or truncated
// token is rejected instead of replaying garbage.
const token_prefix = 'q1'

const token_version = u8(1)

const hex_digits = '0123456789abcdef'

fn append_u32(mut out []u8, value u32) {
	for shift in [24, 16, 8, 0] {
		out << u8((value >> u32(shift)) & 0xff)
	}
}

fn append_u64(mut out []u8, value u64) {
	for shift in [56, 48, 40, 32, 24, 16, 8, 0] {
		out << u8((value >> u64(shift)) & 0xff)
	}
}

fn read_u32(data []u8, pos int) u32 {
	mut value := u32(0)
	for i in 0 .. 4 {
		value = (value << 8) | u32(data[pos + i])
	}
	return value
}

fn read_u64(data []u8, pos int) u64 {
	mut value := u64(0)
	for i in 0 .. 8 {
		value = (value << 8) | u64(data[pos + i])
	}
	return value
}

fn token_checksum(data []u8) u32 {
	mut hash := u64(0x811c9dc5)
	for b in data {
		hash = ((hash ^ u64(b)) * u64(0x01000193)) & 0xffffffff
	}
	return u32(hash)
}

fn hex_u32(value u32) string {
	mut out := []u8{len: 8}
	for i in 0 .. 8 {
		shift := u32((7 - i) * 4)
		out[i] = hex_digits[int((value >> shift) & 0xf)]
	}
	return out.bytestr()
}

fn encode_token(draws []u64) string {
	mut payload := []u8{cap: 5 + draws.len * 8}
	payload << token_version
	append_u32(mut payload, u32(draws.len))
	for draw in draws {
		append_u64(mut payload, draw)
	}
	return '${token_prefix}.${base64.encode(payload)}.${hex_u32(token_checksum(payload))}'
}

fn decode_token(token string) ![]u64 {
	parts := token.split('.')
	if parts.len != 3 || parts[0] != token_prefix {
		return error('quick: invalid replay token')
	}
	payload := base64.decode_strict(parts[1]) or {
		return error('quick: invalid replay token payload')
	}
	if payload.len < 5 {
		return error('quick: invalid replay token payload')
	}
	if payload[0] != token_version {
		return error('quick: unsupported replay token version')
	}
	count := read_u32(payload, 1)
	if u64(payload.len) != 5 + u64(count) * 8 {
		return error('quick: invalid replay token length')
	}
	if hex_u32(token_checksum(payload)) != parts[2] {
		return error('quick: replay token checksum mismatch')
	}
	mut draws := []u64{cap: int(count)}
	for i in 0 .. int(count) {
		draws << read_u64(payload, 5 + i * 8)
	}
	return draws
}
