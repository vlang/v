module lzma

// min_dict_size is the smallest dictionary the LZMA SDK accepts; smaller
// values in the properties field are rounded up to it.
const min_dict_size = 1 << 12

// Properties holds the LZMA1 stream parameters from the 5-byte properties
// field: literal context bits (lc), literal position bits (lp), position bits
// (pb) and the dictionary size.
pub struct Properties {
pub mut:
	lc        int = 3
	lp        int
	pb        int = 2
	dict_size int = 8 * 1024 * 1024
}

// decode_properties parses the 5-byte LZMA properties field.
pub fn decode_properties(data []u8) !Properties {
	if data.len < 5 {
		return error('invalid lzma properties: need 5 bytes, got ${data.len}')
	}
	d := int(data[0])
	if d >= 9 * 5 * 5 {
		return error('invalid lzma properties byte: ${d}')
	}
	lc := d % 9
	rest := d / 9
	lp := rest % 5
	pb := rest / 5
	dict_raw := u32(data[1]) | u32(data[2]) << 8 | u32(data[3]) << 16 | u32(data[4]) << 24
	if u64(dict_raw) > u64(max_int) {
		return error('invalid lzma properties: dictionary size ${dict_raw} is too large for this platform')
	}
	dict_size := if dict_raw < min_dict_size { min_dict_size } else { int(dict_raw) }
	return Properties{
		lc:        lc
		lp:        lp
		pb:        pb
		dict_size: dict_size
	}
}

// encode serializes the properties into the 5-byte properties field.
pub fn (p Properties) encode() []u8 {
	d := u8((p.pb * 5 + p.lp) * 9 + p.lc)
	return [d, u8(p.dict_size), u8(p.dict_size >> 8), u8(p.dict_size >> 16), u8(p.dict_size >> 24)]
}

// validate checks that the properties can be encoded and decoded.
fn (p Properties) validate() ! {
	if p.lc < 0 || p.lc > 8 {
		return error('invalid lzma properties: lc must be 0..8, got ${p.lc}')
	}
	if p.lp < 0 || p.lp > 4 {
		return error('invalid lzma properties: lp must be 0..4, got ${p.lp}')
	}
	if p.pb < 0 || p.pb > 4 {
		return error('invalid lzma properties: pb must be 0..4, got ${p.pb}')
	}
	if p.dict_size < 0 || u64(p.dict_size) > u64(0xFFFFFFFF) {
		return error('invalid lzma properties: dictionary size must fit in 32 bits, got ${p.dict_size}')
	}
}
