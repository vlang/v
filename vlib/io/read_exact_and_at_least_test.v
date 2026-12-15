module io

// ShortReader returns at most 2 bytes per read call, exercising the
// short-read looping of read_exact.
struct ShortReader {
	data string
mut:
	pos int
}

fn (mut r ShortReader) read(mut buf []u8) !int {
	if r.pos == r.data.len {
		return Eof{}
	}
	want := if buf.len < 2 { buf.len } else { 2 }
	remaining := r.data.len - r.pos
	n := if remaining < want { remaining } else { want }
	for i in 0 .. n {
		buf[i] = r.data[r.pos + i]
	}
	r.pos += n
	return n
}

fn test_read_exact_fills_across_short_reads() {
	mut r := ShortReader{
		data: 'hello world'
	}
	mut buf := []u8{len: 11}
	read_exact(mut r, mut buf)!
	assert buf.bytestr() == 'hello world'
}

fn test_read_exact_errors_on_short_stream() {
	mut r := ShortReader{
		data: 'hi'
	}
	mut buf := []u8{len: 5}
	read_exact(mut r, mut buf) or {
		assert err is Eof, 'short stream must surface Eof'
		return
	}
	assert false, 'read_exact must error on a short stream'
}

fn test_read_exact_empty_buffer_succeeds() {
	mut r := ShortReader{
		data: 'hi'
	}
	mut buf := []u8{len: 0}
	read_exact(mut r, mut buf)!
	assert r.pos == 0, 'empty read must not consume input'
}

struct ExactCountReader {
	counts []int
mut:
	pos int
}

fn (mut r ExactCountReader) read(mut _ []u8) !int {
	n := r.counts[r.pos]
	r.pos++
	return n
}

fn test_read_exact_rejects_oversized_later_read() {
	mut r := ExactCountReader{
		counts: [1, 3]
	}
	mut buf := []u8{len: 3}
	read_exact(mut r, mut buf) or {
		assert err.msg() == 'io.read_exact: reader returned a read count larger than the buffer (3)'
		return
	}
	assert false, 'oversized read must not be accepted as a filled buffer'
}

fn test_read_exact_rejects_negative_read() {
	mut r := ExactCountReader{
		counts: [-1]
	}
	mut buf := []u8{len: 3}
	read_exact(mut r, mut buf) or {
		assert err.msg() == 'io.read_exact: reader returned a negative read count (-1)'
		return
	}
	assert false, 'negative read must be rejected'
}

fn test_read_exact_zero_read_is_eof() {
	mut r := ExactCountReader{
		counts: [0]
	}
	mut buf := []u8{len: 3}
	read_exact(mut r, mut buf) or {
		assert err is Eof
		return
	}
	assert false, 'zero read must return Eof'
}

struct TestBytesReader {
	data string
mut:
	pos int
}

fn (mut r TestBytesReader) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return 0
	}
	n := if buf.len < r.data.len - r.pos { buf.len } else { r.data.len - r.pos }
	for i in 0 .. n {
		buf[i] = r.data[r.pos + i]
	}
	r.pos += n
	return n
}

fn test_read_at_least_ok() {
	mut r := TestBytesReader{ data: 'hello world' }
	mut buf := []u8{len: 5}
	n := read_at_least(mut r, mut buf, 3)!
	assert n >= 3
	assert buf.bytestr() == 'hello'
}

fn test_read_at_least_eof() {
	mut r := TestBytesReader{ data: 'hi' }
	mut buf := []u8{len: 5}
	if _ := read_at_least(mut r, mut buf, 3) {
		assert false
	} else {
		assert err.msg().contains('EOF') || err.msg().contains('unexpected')
	}
}
