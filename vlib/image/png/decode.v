// PNG decoding with PNG-3 metadata exposure and hardened bounds checks.
module png

import image
import image.color
import image.decoders.png as pngdec
import io
import os

// Image is a decoded eight-bit, non-premultiplied NRGBA PNG together with its
// validated PNG-3 chunk metadata. It implements image.Image.
pub struct Image {
	img image.Image
pub mut:
	metadata Metadata
}

// color_model returns the NRGBA color model.
pub fn (i Image) color_model() color.Model {
	return i.img.color_model()
}

// bounds returns the image bounds.
pub fn (i Image) bounds() image.Rectangle {
	return i.img.bounds()
}

// at returns the color at x, y.
pub fn (i Image) at(x int, y int) color.Color {
	return i.img.at(x, y)
}

// decode_with_metadata reads a PNG and returns its pixels and PNG-3 metadata.
pub fn decode_with_metadata(reader io.Reader) !Image {
	return decode_bytes_with_metadata(read_all(reader)!)
}

// decode_bytes_with_metadata decodes a PNG byte slice and returns its pixels and
// PNG-3 metadata.
pub fn decode_bytes_with_metadata(data []u8) !Image {
	parsed := parse_chunks(data)!
	return decode_parsed(parsed)
}

// decode_config_with_metadata reads PNG dimensions and metadata without
// decompressing pixels.
pub fn decode_config_with_metadata(reader io.Reader) !(image.Config, Metadata) {
	return decode_config_bytes_with_metadata(read_all(reader)!)
}

// decode_config_bytes_with_metadata reads dimensions and metadata from an
// encoded PNG byte slice without decompressing pixels.
pub fn decode_config_bytes_with_metadata(data []u8) !(image.Config, Metadata) {
	parsed := parse_chunks(data)!
	return image.Config{
		color_model: color.nrgba_model
		width:       parsed.header.width
		height:      parsed.header.height
	}, parsed.metadata
}

fn decode_parsed(parsed ParseResult) !Image {
	w := parsed.header.width
	h := parsed.header.height
	// Guard the output allocation before handing the stream to the pixel decoder.
	if u64(w) * u64(h) * 4 > u64(max_int) {
		return error('image: invalid or oversized image dimensions')
	}
	// Reassemble only the pixel-bearing chunks with fresh CRCs so a corrupt or
	// unknown ancillary chunk cannot break pixel decoding.
	decoded := pngdec.decode(sanitized_png(parsed))!
	if decoded.width != w || decoded.height != h {
		return error('png: decoded dimensions do not match IHDR')
	}
	if decoded.rgba.len != w * h * 4 {
		return error('png: scanline data out of bounds')
	}
	return Image{
		img:      image.NRGBA{
			pix:    decoded.rgba
			stride: w * 4
			rect:   image.rect(0, 0, w, h)
		}
		metadata: parsed.metadata
	}
}

fn sanitized_png(parsed ParseResult) []u8 {
	mut out := []u8{}
	out << signature.bytes()
	out << make_chunk('IHDR', parsed.ihdr)
	for c in parsed.chunks {
		if c.kind == 'PLTE' || c.kind == 'tRNS' {
			out << make_chunk(c.kind, c.data)
		}
	}
	if parsed.idat.len > 0 {
		out << make_chunk('IDAT', parsed.idat)
	}
	out << make_chunk('IEND', []u8{})
	return out
}

fn read_all(reader io.Reader) ![]u8 {
	mut r := reader
	mut bytes := []u8{}
	mut buf := []u8{len: 16 * 1024}
	for {
		n := r.read(mut buf) or {
			if err is io.Eof || err is os.Eof {
				break
			}
			return err
		}
		if n == 0 {
			break
		}
		if n < 0 || n > buf.len {
			return error('image: invalid reader byte count')
		}
		if bytes.len > max_int - n {
			return error('image: encoded image is too large')
		}
		bytes << buf[..n]
	}
	return bytes
}
