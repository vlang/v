// The decoders are registered from the runtime module itself, so that a
// compressed payload can always be expanded. Keeping them in this module
// (rather than a separate one that imports embed_file) avoids an import cycle.
module embed_file

import compress.gzip
import compress.zlib

struct ZLibDecoder {}

fn (_ ZLibDecoder) decompress(data []u8) ![]u8 {
	return zlib.decompress(data)
}

struct GzipDecoder {}

fn (_ GzipDecoder) decompress(data []u8) ![]u8 {
	return gzip.decompress(data)
}

fn init() {
	register_decoder('zlib', Decoder(ZLibDecoder{}))
	register_decoder('gzip', Decoder(GzipDecoder{}))
}
