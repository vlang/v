// Compile-time and runtime checks for wave 2 adoption of the unified io
// interfaces and canonical in-memory readers.
module iotest

import crypto.md5
import crypto.sha1
import crypto.sha256
import crypto.sha512
import encoding.xml
import hash
import image
import io
import net.http
import veb

fn is_io_reader[T]() bool {
	$if T is io.Reader {
		return true
	} $else {
		return false
	}
}

fn is_io_peeker[T]() bool {
	$if T is io.Peeker {
		return true
	} $else {
		return false
	}
}

fn is_io_writer[T]() bool {
	$if T is io.Writer {
		return true
	} $else {
		return false
	}
}

fn is_io_resetter[T]() bool {
	$if T is io.Resetter {
		return true
	} $else {
		return false
	}
}

fn is_image_peek_reader[T]() bool {
	$if T is image.PeekReader {
		return true
	} $else {
		return false
	}
}

fn is_hash_hash[T]() bool {
	$if T is hash.Hash {
		return true
	} $else {
		return false
	}
}

// LocalPeekReader mirrors image.BufferedPeekReader's read/peek method set on
// top of the canonical io.BytesReader.
struct LocalPeekReader {
mut:
	inner io.BytesReader
}

fn (mut r LocalPeekReader) read(mut buf []u8) !int {
	return r.inner.read(mut buf)
}

fn (mut r LocalPeekReader) peek(n int) ![]u8 {
	return r.inner.peek(n)
}

fn test_wave2_image_peek_reader_conformance() {
	// image.PeekReader now embeds io.Reader and io.Peeker, so any type
	// satisfying both satisfies image.PeekReader.
	assert is_io_reader[image.PeekReader]()
	assert is_io_peeker[image.PeekReader]()
	assert is_image_peek_reader[LocalPeekReader]()
	assert is_io_reader[LocalPeekReader]()
	assert is_io_peeker[LocalPeekReader]()
}

fn check_hash_conformance[T]() {
	assert is_io_writer[T]()
	assert is_io_resetter[T]()
	assert is_hash_hash[T]()
}

fn test_wave2_hash_digest_conformance() {
	check_hash_conformance[sha1.Digest]()
	check_hash_conformance[sha256.Digest]()
	check_hash_conformance[sha512.Digest]()
	check_hash_conformance[md5.Digest]()
}

struct Wave2App {
	veb.Context
}

struct Wave2Context {
	veb.Context
}

@['/']
fn (mut app Wave2App) index(mut ctx Wave2Context) veb.Result {
	return ctx.text('wave2')
}

fn test_wave2_veb_handle_raw_with_canonical_bytes_reader() {
	mut app := Wave2App{}
	raw := 'GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes()
	out := veb.handle_raw[Wave2App, Wave2Context](mut app, raw)
	resp := http.parse_response(out.bytestr()) or { panic(err) }
	assert resp.status_code == int(http.Status.ok)
	assert resp.body == 'wave2'
}

fn test_wave2_xml_with_canonical_bytes_reader() {
	// XMLDocument.from_reader takes any io.Reader; io.new_bytes_reader supplies
	// the same EOF semantics as the former private full-buffer reader.
	mut reader := io.new_bytes_reader('<root><item>ok</item></root>'.bytes())
	doc := xml.XMLDocument.from_reader(mut reader)!
	assert doc.root.name == 'root'
	assert doc.root.children.len == 1
	assert doc.root.children[0] is xml.XMLNode
	node := doc.root.children[0] as xml.XMLNode
	assert node.name == 'item'

	mut empty := io.new_bytes_reader([]u8{})
	if _ := xml.XMLDocument.from_reader(mut empty) {
		assert false, 'empty input should fail'
	} else {
		assert err.msg() == 'XML document is empty.'
	}
}

fn test_iotest_adapters_conform_to_unified_io() {
	assert is_io_reader[OneByteReader]()
	assert is_io_reader[HalfReader]()
	assert is_io_reader[DataErrReader]()
	assert is_io_reader[ErrReader]()
	assert is_io_writer[OneByteWriter]()
	assert is_io_writer[HalfWriter]()
	assert is_io_writer[ErrWriter]()
	assert is_io_writer[TruncateWriter]()
}
