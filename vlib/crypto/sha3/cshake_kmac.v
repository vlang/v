// cSHAKE and KMAC as defined in NIST SP 800-185:
// https://nvlpubs.nist.gov/nistpubs/SpecialPublications/NIST.SP.800-185.pdf

module sha3

// cshake128 returns output_len bytes of cSHAKE128 applied to data with the given
// customization string. With an empty customization string it is exactly SHAKE128.
pub fn cshake128(data []u8, customization []u8, output_len int) ![]u8 {
	return cshake(xof_rate_128, data, customization, output_len)
}

// cshake256 returns output_len bytes of cSHAKE256 applied to data with the given
// customization string. With an empty customization string it is exactly SHAKE256.
pub fn cshake256(data []u8, customization []u8, output_len int) ![]u8 {
	return cshake(xof_rate_256, data, customization, output_len)
}

// kmac128 returns output_len bytes of the KMAC128 message authentication code of
// data, keyed with key and customized with customization. The key may have any
// length and output_len may be 0.
pub fn kmac128(key []u8, data []u8, customization []u8, output_len int) ![]u8 {
	return kmac(xof_rate_128, key, data, customization, output_len)
}

// kmac256 returns output_len bytes of the KMAC256 message authentication code of
// data, keyed with key and customized with customization. A 256 bit key is
// recommended but any length is accepted, and output_len may be 0.
pub fn kmac256(key []u8, data []u8, customization []u8, output_len int) ![]u8 {
	return kmac(xof_rate_256, key, data, customization, output_len)
}

struct OutputSizeError {
	Error
	size int
}

fn (err OutputSizeError) msg() string {
	return 'Output size ' + err.size.str() + ' must be >= 0'
}

fn cshake(rate int, data []u8, customization []u8, output_len int) ![]u8 {
	return cshake_with_name(rate, []u8{}, customization, data, output_len)
}

fn kmac(rate int, key []u8, data []u8, customization []u8, output_len int) ![]u8 {
	if output_len < 0 {
		return OutputSizeError{
			size: output_len
		}
	}
	mut input := bytepad(encode_string(key), rate)
	input << data
	input << right_encode(u64(output_len) * 8)
	return cshake_with_name(rate, 'KMAC'.bytes(), customization, input, output_len)
}

fn cshake_with_name(rate int, name []u8, customization []u8, data []u8, output_len int) ![]u8 {
	if output_len < 0 {
		return OutputSizeError{
			size: output_len
		}
	}
	if name.len == 0 && customization.len == 0 {
		// SP 800-185 section 3.3: cSHAKE with empty N and S is exactly SHAKE.
		mut d := new_digest_unchecked(rate, output_len, .xof)
		d.write_bytes(data)
		return d.checksum_internal()
	}
	mut d := new_digest_unchecked(rate, output_len, .cshake)
	d.write_bytes(cshake_prefix(rate, name, customization))
	d.write_bytes(data)
	return d.checksum_internal()
}

// cshake_prefix builds bytepad(encode_string(N) || encode_string(S), rate).
fn cshake_prefix(rate int, name []u8, customization []u8) []u8 {
	mut data := encode_string(name)
	data << encode_string(customization)
	return bytepad(data, rate)
}

// left_encode encodes value as its length in bytes followed by the big-endian
// value, per SP 800-185 section 2.3.1.
fn left_encode(value u64) []u8 {
	mut n := 1
	mut v := value
	for v > 0xff {
		v >>= 8
		n++
	}
	mut out := []u8{len: n + 1}
	out[0] = u8(n)
	for i in 0 .. n {
		out[n - i] = u8(value >> (8 * i))
	}
	return out
}

// right_encode encodes value as the big-endian value followed by its length in
// bytes, per SP 800-185 section 2.3.1.
fn right_encode(value u64) []u8 {
	mut n := 1
	mut v := value
	for v > 0xff {
		v >>= 8
		n++
	}
	mut out := []u8{len: n + 1}
	for i in 0 .. n {
		out[n - 1 - i] = u8(value >> (8 * i))
	}
	out[n] = u8(n)
	return out
}

// encode_string encodes s as left_encode(length of s in bits) || s, per
// SP 800-185 section 2.3.2.
fn encode_string(s []u8) []u8 {
	mut out := left_encode(u64(s.len) * 8)
	out << s
	return out
}

// bytepad left-pads data with its width so that the result is a multiple of
// width bytes long, per SP 800-185 section 2.3.3.
fn bytepad(data []u8, width int) []u8 {
	mut out := left_encode(u64(width))
	out << data
	for out.len % width != 0 {
		out << u8(0)
	}
	return out
}
