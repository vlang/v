// The zlib decoder is registered from the runtime module itself, so that a
// compressed payload can always be expanded. Keeping it in this module (rather
// than a separate one that imports embed_file) avoids an import cycle.
module embed_file

import compress.zlib

struct ZLibDecoder {}

fn (_ ZLibDecoder) decompress(data []u8) ![]u8 {
	return zlib.decompress(data)
}

fn init() {
	register_decoder('zlib', Decoder(ZLibDecoder{}))
}
