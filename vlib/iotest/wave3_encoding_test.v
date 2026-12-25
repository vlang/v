// Compile-time and runtime checks for wave 3 adoption of the unified io
// interfaces by in-memory binary unpackers and parsers.
module iotest

import encoding.cbor
import encoding.protobuf
import io
import x.encoding.asn1

fn is_wave3_reader[T]() bool {
	$if T is io.Reader {
		return true
	} $else {
		return false
	}
}

fn is_wave3_random_reader[T]() bool {
	$if T is io.RandomReader {
		return true
	} $else {
		return false
	}
}

fn is_wave3_peeker[T]() bool {
	$if T is io.Peeker {
		return true
	} $else {
		return false
	}
}

fn is_wave3_byte_reader[T]() bool {
	$if T is io.ByteReader {
		return true
	} $else {
		return false
	}
}

fn is_wave3_sized[T]() bool {
	$if T is io.Sized {
		return true
	} $else {
		return false
	}
}

fn is_wave3_bytes[T]() bool {
	$if T is io.Bytes {
		return true
	} $else {
		return false
	}
}

fn is_wave3_closer[T]() bool {
	$if T is io.Closer {
		return true
	} $else {
		return false
	}
}

fn wave3_check_conformance[T]() {
	assert is_wave3_reader[T]()
	assert is_wave3_random_reader[T]()
	assert is_wave3_peeker[T]()
	assert is_wave3_byte_reader[T]()
	assert is_wave3_sized[T]()
	assert is_wave3_bytes[T]()
	assert is_wave3_closer[T]()
}

fn test_wave3_encoding_conformance() {
	wave3_check_conformance[protobuf.Unpacker]()
	wave3_check_conformance[&protobuf.Unpacker]()
	wave3_check_conformance[cbor.Unpacker]()
	wave3_check_conformance[&cbor.Unpacker]()
	wave3_check_conformance[asn1.Parser]()
	wave3_check_conformance[&asn1.Parser]()
}

struct Wave3Stream {
mut:
	reader      io.Reader
	random      io.RandomReader
	peeker      io.Peeker
	byte_reader io.ByteReader
	sized       io.Sized
	bytes       io.Bytes
	closer      io.Closer
}

// wave3_check_stream checks the unified io contract through interface values:
// positioned reads leave the cursor alone, sequential reads and read_byte
// advance it, peek/len/bytes never advance it, and close is idempotent.
fn wave3_check_stream(mut s Wave3Stream, input []u8) ! {
	assert s.sized.len() == input.len
	assert s.bytes.bytes() == input
	assert s.peeker.peek(2)! == input[..2]
	assert s.peeker.peek(100)! == input
	assert s.sized.len() == input.len
	if _ := s.peeker.peek(-1) {
		assert false, 'negative peek should fail'
	} else {
		assert err.msg().len > 0
	}
	assert s.sized.len() == input.len

	mut at := []u8{len: 3}
	assert s.random.read_from(1, mut at)! == 3
	assert at == input[1..4]
	assert s.sized.len() == input.len
	assert s.random.read_from(u64(input.len), mut at)! == 0
	assert s.random.read_from(u64(input.len + 10), mut at)! == 0
	assert s.sized.len() == input.len

	mut buf := []u8{len: 2}
	assert s.reader.read(mut buf)! == 2
	assert buf == input[..2]
	assert s.sized.len() == input.len - 2
	assert s.peeker.peek(1)! == [input[2]]
	assert s.bytes.bytes() == input[2..]
	assert s.byte_reader.read_byte()! == input[2]
	assert s.sized.len() == input.len - 3
	assert s.peeker.peek(1)! == [input[3]]

	mut rest := []u8{len: input.len}
	read := s.reader.read(mut rest)!
	assert read == input.len - 3
	assert rest[..read] == input[3..]
	assert s.sized.len() == 0
	assert s.bytes.bytes().len == 0
	assert s.peeker.peek(3)! == []u8{}
	assert s.random.read_from(u64(input.len + 1), mut buf)! == 0
	if _ := s.reader.read(mut buf) {
		assert false, 'read at EOF should fail'
	} else {
		assert err is io.Eof
	}
	if _ := s.byte_reader.read_byte() {
		assert false, 'read_byte at EOF should fail'
	} else {
		// cbor.Unpacker's pre-existing private read_byte returns its own
		// UnexpectedEofError; the io.Eof contract is checked below for the
		// unpackers whose read_byte is public.
		assert true
	}

	mut empty := []u8{}
	assert s.reader.read(mut empty)! == 0
	s.closer.close()
	s.closer.close()
	assert s.sized.len() == 0
}

fn wave3_check_empty_stream(mut s Wave3Stream) ! {
	assert s.sized.len() == 0
	assert s.bytes.bytes().len == 0
	assert s.peeker.peek(3)! == []u8{}
	mut buf := []u8{len: 2}
	assert s.random.read_from(0, mut buf)! == 0
	if _ := s.reader.read(mut buf) {
		assert false, 'read on empty input should fail'
	} else {
		assert err is io.Eof
	}
	if _ := s.byte_reader.read_byte() {
		assert false, 'read_byte on empty input should fail'
	} else {
		assert true
	}
	s.closer.close()
}

fn test_wave3_public_read_byte_eof_semantics() {
	mut p := protobuf.new_unpacker([]u8{}, protobuf.DecodeOpts{})
	if _ := p.read_byte() {
		assert false, 'protobuf.read_byte on empty input should fail'
	} else {
		assert err is io.Eof
	}
	mut a := asn1.Parser.new([]u8{})
	if _ := a.read_byte() {
		assert false, 'asn1.read_byte on empty input should fail'
	} else {
		assert err is io.Eof
	}
}

fn wave3_protobuf_stream(input []u8) Wave3Stream {
	mut u := protobuf.new_unpacker(input, protobuf.DecodeOpts{})
	return Wave3Stream{
		reader:      u
		random:      u
		peeker:      u
		byte_reader: u
		sized:       u
		bytes:       u
		closer:      u
	}
}

fn wave3_cbor_stream(input []u8) Wave3Stream {
	mut u := cbor.new_unpacker(input, cbor.DecodeOpts{})
	return Wave3Stream{
		reader:      &u
		random:      &u
		peeker:      &u
		byte_reader: &u
		sized:       &u
		bytes:       &u
		closer:      &u
	}
}

fn wave3_asn1_stream(input []u8) Wave3Stream {
	mut p := asn1.Parser.new(input)
	return Wave3Stream{
		reader:      p
		random:      p
		peeker:      p
		byte_reader: p
		sized:       p
		bytes:       p
		closer:      p
	}
}

fn test_wave3_protobuf_unpacker_io_methods() {
	input := 'hello protobuf'.bytes()
	mut s := wave3_protobuf_stream(input)
	wave3_check_stream(mut s, input)!
	mut empty := wave3_protobuf_stream([]u8{})
	wave3_check_empty_stream(mut empty)!
}

fn test_wave3_cbor_unpacker_io_methods() {
	input := 'hello cbor'.bytes()
	mut s := wave3_cbor_stream(input)
	wave3_check_stream(mut s, input)!
	mut empty := wave3_cbor_stream([]u8{})
	wave3_check_empty_stream(mut empty)!
}

fn test_wave3_asn1_parser_io_methods() {
	input := 'hello asn1'.bytes()
	mut s := wave3_asn1_stream(input)
	wave3_check_stream(mut s, input)!
	mut empty := wave3_asn1_stream([]u8{})
	wave3_check_empty_stream(mut empty)!
}
