module quick

import strings
import strconv

// ReplayToken is a decoded replay token: the Rng state at the start of the
// failing case and the exact raw draws that case consumed.
struct ReplayToken {
	state u64
	tape  []u64
}

// fnv1a64 is the 64 bit FNV-1a hash used to checksum replay tokens.
@[ignore_overflow]
fn fnv1a64(s string) u64 {
	mut h := u64(0xcbf29ce484222325)
	for b in s.bytes() {
		h ^= b
		h *= 0x100000001b3
	}
	return h
}

// token returns a self-contained replay token for this failure. The token
// is versioned, textual and checksummed: qk1.<state>.<count>.<draws>.<sum>.
pub fn (f &Failure[T]) token() string {
	mut sb := strings.new_builder(64 + f.tape.len * 17)
	sb.write_string('qk1.')
	sb.write_string(f.state.hex())
	sb.write_string('.${f.tape.len}.')
	for i, v in f.tape {
		if i > 0 {
			sb.write_string('-')
		}
		sb.write_string(v.hex())
	}
	prefix := sb.str()
	return '${prefix}.${fnv1a64(prefix).hex()}'
}

// parse_hex_u64 parses one hexadecimal token field, naming it in errors.
fn parse_hex_u64(s string, what string) !u64 {
	if s == '' {
		return error('quick: malformed replay token: empty ${what}')
	}
	return strconv.parse_uint(s, 16, 64) or {
		return error('quick: malformed replay token: bad ${what} `${s}`')
	}
}

// decode_token parses and validates a replay token. Wrong versions, wrong
// counts, bad fields and checksum mismatches are all errors.
fn decode_token(token string) !ReplayToken {
	parts := token.split('.')
	if parts.len != 5 {
		return error('quick: malformed replay token: expected 5 dot-separated fields')
	}
	if parts[0] != 'qk1' {
		return error('quick: unsupported replay token version: `${parts[0]}`')
	}
	state := parse_hex_u64(parts[1], 'state')!
	count := strconv.parse_int(parts[2], 10, 64) or {
		return error('quick: malformed replay token: bad draw count `${parts[2]}`')
	}
	if count < 0 {
		return error('quick: malformed replay token: negative draw count')
	}
	mut values := []u64{}
	if parts[3] != '' {
		for part in parts[3].split('-') {
			values << parse_hex_u64(part, 'draw')!
		}
	}
	if i64(values.len) != count {
		return error('quick: malformed replay token: draw count ${count} does not match ${values.len} draws')
	}
	checksum := parse_hex_u64(parts[4], 'checksum')!
	prefix := token[..token.len - parts[4].len - 1]
	if checksum != fnv1a64(prefix) {
		return error('quick: replay token checksum mismatch')
	}
	return ReplayToken{
		state: state
		tape:  values
	}
}

// replay regenerates the value recorded in `token` and asserts that it still
// fails `prop`, returning it. A malformed token, a generator that consumes a
// different number of draws, or a property that now passes are errors.
pub fn replay[T](mut gen Generator[T], prop fn (v T) bool, token string) !T {
	t := decode_token(token)!
	mut rng := new_rng_replay(t.state, t.tape)
	v := gen.generate(mut rng)
	if rng.exhausted {
		return error('quick: replay drifted: the generator consumed more draws than the token holds')
	}
	if rng.pos < t.tape.len {
		return error('quick: replay drifted: ${t.tape.len - rng.pos} recorded draws were not consumed')
	}
	if prop(v) {
		return error('quick: replay no longer fails; the property or generator changed')
	}
	return v
}
