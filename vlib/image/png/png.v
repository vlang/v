module png

import image
import image.internal
import io

const signature = '\x89PNG\r\n\x1a\n'

fn init() {
	image.register_format('png', signature, decode_registered, decode_config_registered)
}

fn decode_registered(mut reader image.PeekReader) !image.Image {
	return decode(reader)
}

fn decode_config_registered(mut reader image.PeekReader) !image.Config {
	return decode_config(reader)
}

// decode reads a PNG into an eight-bit, non-premultiplied NRGBA image.
pub fn decode(reader io.Reader) !image.Image {
	return decode_with_metadata(reader)
}

// decode_config reads the color model and dimensions without decompressing pixels.
pub fn decode_config(reader io.Reader) !image.Config {
	cfg, _ := decode_config_with_metadata(reader)!
	return cfg
}

// decode_bytes reads a PNG from an encoded byte slice into an eight-bit,
// non-premultiplied NRGBA image.
pub fn decode_bytes(data []u8) !image.Image {
	return decode_bytes_with_metadata(data)
}

// decode_config_bytes reads the color model and dimensions of an encoded PNG
// byte slice without decompressing pixels.
pub fn decode_config_bytes(data []u8) !image.Config {
	cfg, _ := decode_config_bytes_with_metadata(data)!
	return cfg
}

// encode_to_bytes encodes img as a lossless, eight-bit RGBA PNG.
pub fn encode_to_bytes(img image.Image) ![]u8 {
	return encode_to_bytes_with_options(img, SaveOptions{})
}

// encode writes img as a lossless, eight-bit RGBA PNG to writer.
pub fn encode(mut writer io.Writer, img image.Image) ! {
	internal.write_encoded(mut writer, encode_to_bytes(img)!)!
}
