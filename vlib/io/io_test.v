module io

struct CopySource {
pub:
	bytes []u8
mut:
	i int
}

struct Writ {
pub mut:
	bytes []u8
}

fn (mut b CopySource) read(mut buf []u8) !int {
	if !(b.i < b.bytes.len) {
		return Eof{}
	}
	n := copy_bytes(mut buf, b.bytes[b.i..])
	b.i += n
	return n
}

fn (mut w Writ) write(buf []u8) !int {
	if buf.len <= 0 {
		return error('none')
	}
	w.bytes << buf
	return buf.len
}

fn test_cp_copies_all_bytes() {
	mut src := CopySource{
		bytes: 'abcdefghij'.repeat(10).bytes()
	}
	mut dst := Writ{
		bytes: []u8{}
	}
	cp(mut src, mut dst) or { assert false }
	assert dst.bytes == src.bytes
}
