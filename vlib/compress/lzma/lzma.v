// compress.lzma implements the LZMA compression formats: raw LZMA1 streams,
// the .lzma "alone" container and the .xz container (LZMA2).
module lzma

const xz_magic = [u8(0xfd), 0x37, 0x7a, 0x58, 0x5a, 0x00]
const seven_zip_magic = [u8(0x37), 0x7a, 0xbc, 0xaf, 0x27, 0x1c]
const unknown_size = u64(0xFFFFFFFFFFFFFFFF)

// default_memlimit caps the memory a decode may use (dictionary plus output).
pub const default_memlimit = u64(64) << 20

// Format selects the LZMA container or raw stream layout.
pub enum Format {
	auto  // decompress only: detects .xz, falls back to .lzma alone
	alone // .lzma alone: 13-byte header followed by a raw LZMA1 stream
	xz    // .xz container with LZMA2-compressed blocks
	raw   // raw LZMA1 stream, properties supplied separately
}

// OpenParams configures decompression.
@[params]
pub struct OpenParams {
pub:
	format        Format = .auto
	memlimit      u64    = default_memlimit
	properties    Properties // used with .raw
	expected_size i64 = -1 // used with .raw; -1 means until an end marker
}

// CreateParams configures compression.
@[params]
pub struct CreateParams {
pub:
	format    Format = .alone
	level     int    = 6
	lc        int    = 3
	lp        int
	pb        int = 2
	dict_size int = 8 * 1024 * 1024
}

// Reader decodes an LZMA stream from an in-memory buffer.
pub struct Reader {
mut:
	input  []u8
	params OpenParams
	out    []u8
	done   bool
}

// open returns a Reader that decodes the in-memory LZMA buffer.
pub fn open(buffer []u8, params OpenParams) &Reader {
	return &Reader{
		input:  buffer
		params: params
	}
}

// read_all decodes the whole stream and returns the decompressed bytes.
pub fn (mut r Reader) read_all() ![]u8 {
	if r.done {
		return r.out
	}
	r.out = match r.params.format {
		.auto { decompress_auto(r.input, r.params.memlimit)! }
		.alone { decompress_alone(r.input, r.params.memlimit)! }
		.xz { decode_xz(r.input, r.params.memlimit)! }
		.raw {
			decode_lzma1(r.input, r.params.properties, r.params.expected_size, r.params.memlimit)!
		}
	}
	r.done = true
	return r.out
}

// Writer encodes an LZMA stream into an in-memory buffer.
pub struct Writer {
mut:
	buf    []u8
	params CreateParams
	closed bool
}

// create returns a Writer that accumulates data and encodes it in finish().
pub fn create(params CreateParams) &Writer {
	return &Writer{
		params: params
	}
}

// write appends data to the buffer that finish() will compress.
pub fn (mut w Writer) write(data []u8) ! {
	if w.closed {
		return error('lzma: writer is already finished')
	}
	w.buf << data
}

// finish compresses everything written so far and returns the encoded bytes.
pub fn (mut w Writer) finish() ![]u8 {
	if w.closed {
		return error('lzma: writer is already finished')
	}
	w.closed = true
	opts := EncodeOptions{
		lc:        w.params.lc
		lp:        w.params.lp
		pb:        w.params.pb
		dict_size: w.params.dict_size
		level:     w.params.level
	}
	return match w.params.format {
		.alone { encode_lzma1_alone(w.buf, opts)! }
		.raw { encode_lzma1_raw(w.buf, opts)! }
		else { return error('lzma: unsupported compression format: ${w.params.format}') }
	}
}

// decompress decodes an in-memory LZMA stream.
pub fn decompress(data []u8, params OpenParams) ![]u8 {
	mut r := open(data, params)
	return r.read_all()
}

// compress encodes an in-memory buffer as an LZMA stream.
pub fn compress(data []u8, params CreateParams) ![]u8 {
	mut w := create(params)
	w.write(data)!
	return w.finish()!
}

fn has_prefix(data []u8, prefix []u8) bool {
	if data.len < prefix.len {
		return false
	}
	for i in 0 .. prefix.len {
		if data[i] != prefix[i] {
			return false
		}
	}
	return true
}

fn decompress_auto(data []u8, memlimit u64) ![]u8 {
	if has_prefix(data, xz_magic) {
		return decode_xz(data, memlimit)
	}
	if has_prefix(data, seven_zip_magic) {
		return error('lzma: 7z containers are not supported; use the 7z tool to extract them')
	}
	return decompress_alone(data, memlimit)
}

fn decompress_alone(data []u8, memlimit u64) ![]u8 {
	if data.len < 13 {
		return error('invalid .lzma stream: too short')
	}
	props := decode_properties(data[..5])!
	size := u64(data[5]) | u64(data[6]) << 8 | u64(data[7]) << 16 | u64(data[8]) << 24 | u64(data[9]) << 32 | u64(data[10]) << 40 | u64(data[11]) << 48 | u64(data[12]) << 56
	if size != unknown_size && size > u64(max_i64) {
		return error('invalid .lzma stream: decoded size is too large')
	}
	expected := if size == unknown_size { i64(-1) } else { i64(size) }
	if expected >= 0 && u64(expected) > memlimit {
		return error('lzma: decoded size ${expected} exceeds memlimit ${memlimit}')
	}
	return decode_lzma1(data[13..], props, expected, memlimit)
}
