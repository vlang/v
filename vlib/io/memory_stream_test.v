module io

fn reader_fixture_bytes(text string) []u8 {
	return text.bytes()
}

fn test_memory_reader_interfaces() {
	mut sr := new_string_reader('hello')
	mut reader := ReadCloser(&sr)
	mut out := []u8{len: 2}
	assert reader.read(mut out)! == 2
	assert out == 'he'.bytes()
	reader.close()
}

fn test_string_reader_unified_operations() {
	mut r := new_string_reader('abcdefgh')
	r.seek(2, .start)!
	assert r.peek(3)! == reader_fixture_bytes('cde')
	assert r.bytes() == reader_fixture_bytes('cdefgh')
	assert r.len() == 6
	assert r.read_byte()! == `c`
	assert r.len() == 5

	mut out := []u8{len: 3}
	// Positions are absolute within the reader's string.
	assert r.read_from(1, mut out)! == 3
	assert out == reader_fixture_bytes('bcd')
	assert r.read_from(6, mut out)! == 2
	assert out[0] == `g` && out[1] == `h`
	for offset in [u64(8), u64(100), ~u64(0)] {
		mut eof := false
		r.read_from(offset, mut out) or {
			assert err is Eof
			eof = true
		}
		assert eof
	}
	mut empty := []u8{}
	assert r.read_from(0, mut empty)! == 0
	assert r.read_from(100, mut empty)! == 0
	assert r.bytes() == reader_fixture_bytes('defgh')

	r.seek(-1, .current)!
	assert r.read_byte()! == `c`
	r.seek(-2, .end)!
	assert r.read_byte()! == `g`
	mut got_err := false
	for pos in [i64(-1), i64(9), i64(100), max_i64, min_i64] {
		got_err = false
		r.seek(pos, .start) or {
			got_err = true
		}
		assert got_err, 'expected seek error for ${pos}'
	}
	got_err = false
	r.seek(-10, .current) or {
		got_err = true
	}
	assert got_err, 'expected seek error before start'
	got_err = false
	r.seek(1, .end) or {
		got_err = true
	}
	assert got_err, 'expected seek error past end'
	assert r.bytes() == reader_fixture_bytes('h')

	mut small := []u8{len: 1}
	assert r.read(mut small)! == 1
	assert small[0] == `h`
	got_err = false
	r.read(mut small) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	r.read_byte() or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	assert r.peek(1)!.len == 0
	got_err = false
	r.peek(-1) or {
		got_err = true
	}
	assert got_err, 'expected peek error for negative n'
	r.close()
	r.close()
	r.seek(0, .start)!
	assert r.bytes() == reader_fixture_bytes('abcdefgh')
	r.reset('xyz')
	assert r.bytes() == reader_fixture_bytes('xyz')
}

fn test_bytes_reader_unified_operations() {
	mut r := new_bytes_reader(reader_fixture_bytes('abcdefgh'))
	r.seek(2, .start)!
	assert r.peek(3)! == reader_fixture_bytes('cde')
	assert r.bytes() == reader_fixture_bytes('cdefgh')
	assert r.read_byte()! == `c`

	mut out := []u8{len: 3}
	assert r.read_from(4, mut out)! == 3
	assert out == reader_fixture_bytes('efg')
	for offset in [u64(8), u64(100), ~u64(0)] {
		mut eof := false
		r.read_from(offset, mut out) or {
			assert err is Eof
			eof = true
		}
		assert eof
	}
	mut empty := []u8{}
	assert r.read_from(0, mut empty)! == 0
	assert r.read_from(100, mut empty)! == 0
	assert r.bytes() == reader_fixture_bytes('defgh')

	r.seek(-1, .end)!
	assert r.read_byte()! == `h`
	mut got_err := false
	r.read(mut out) or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	got_err = false
	r.read_byte() or {
		assert err is Eof
		got_err = true
	}
	assert got_err
	assert r.peek(1)!.len == 0
	r.close()
	r.reset(reader_fixture_bytes('ab'))
	assert r.bytes() == reader_fixture_bytes('ab')
}
