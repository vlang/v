module lzma

import os

const testdata_dir = os.join_path(os.dir(@FILE), 'testdata')

fn read_fixture(name string) []u8 {
	return os.read_bytes(os.join_path(testdata_dir, name)) or { panic(err) }
}

// plain_of maps a fixture stem (<plain>.<variant>) to its shared plaintext.
fn plain_of(stem string) string {
	return stem.split('.')[0] + '.bin'
}

fn fixture_stems(ext string) []string {
	mut stems := []string{}
	for name in os.ls(testdata_dir) or { panic(err) } {
		if name.ends_with(ext) {
			stems << name[..name.len - ext.len]
		}
	}
	stems.sort()
	return stems
}

fn randomish(n int) []u8 {
	mut data := []u8{len: n}
	mut state := u32(0x9e3779b9)
	for i in 0 .. n {
		state = state * 1664525 + 1013904223
		data[i] = u8(state >> 24)
	}
	return data
}

fn test_alone_fixtures() {
	stems := fixture_stems('.lzma')
	assert stems.len >= 9
	for stem in stems {
		got := decompress_alone(read_fixture('${stem}.lzma'), default_memlimit)!
		assert got == read_fixture(plain_of(stem)), stem
	}
}

fn test_raw_fixtures() {
	stems := fixture_stems('.raw')
	assert stems.len >= 8
	for stem in stems {
		props := decode_properties(read_fixture('${stem}.props'))!
		got := decode_lzma1(read_fixture('${stem}.raw'), props, -1, default_memlimit)!
		assert got == read_fixture(plain_of(stem)), stem
	}
}

fn test_xz_fixtures() {
	for stem in fixture_stems('.xz') {
		if stem == 'text.bcj' {
			continue
		}
		got := decode_xz(read_fixture('${stem}.xz'), default_memlimit)!
		assert got == read_fixture(plain_of(stem)), stem
	}
}

fn test_xz_rejects_malformed() {
	for name in ['text.bcj.xz', 'invalid/bad_magic.xz', 'invalid/truncated.xz', 'invalid/bad_footer.xz'] {
		decode_xz(read_fixture(name), default_memlimit) or { continue }
		assert false, name
	}
}

fn test_public_auto_detect() {
	assert decompress(read_fixture('text.default.lzma'))! == read_fixture('text.bin')
	assert decompress(read_fixture('text.default.xz'))! == read_fixture('text.bin')
	assert decompress(read_fixture('text.unknown_size.lzma'))! == read_fixture('text.bin')
}

fn test_public_raw_api() {
	props := decode_properties(read_fixture('text.default.props'))!
	got := decompress(read_fixture('text.default.raw'),
		format:        .raw
		properties:    props
		expected_size: -1
	)!
	assert got == read_fixture('text.bin')
}

fn test_open_reader() {
	mut r := open(read_fixture('short_text.sha256.xz'))
	assert r.read_all()! == read_fixture('short_text.bin')
	// A finished reader returns the same result again.
	assert r.read_all()! == read_fixture('short_text.bin')
}

fn test_create_writer() {
	data := 'hello lzma, hello lzma, hello lzma'.bytes()
	mut w := create()
	w.write(data[..10])!
	w.write(data[10..])!
	encoded := w.finish()!
	assert decompress(encoded)! == data
	w.write('x'.bytes()) or {
		assert err.msg().contains('finished')
		return
	}
	assert false
}

fn test_create_writer_raw() {
	data := 'raw writer roundtrip raw writer roundtrip'.bytes()
	mut w := create(format: .raw)
	w.write(data)!
	encoded := w.finish()!
	got := decode_lzma1(encoded, Properties{}, -1, default_memlimit)!
	assert got == data
}

fn test_encoder_alone_roundtrip() {
	datasets := [[]u8{}, [u8(42)], 'abc'.repeat(1000).bytes(), randomish(50000)]
	for i, data in datasets {
		encoded := encode_lzma1_alone(data, EncodeOptions{})!
		assert encoded.len >= 13
		props := decode_properties(encoded[..5])!
		got := decode_lzma1(encoded[13..], props, i64(data.len), default_memlimit)!
		assert got == data, 'case ${i}'
		// The public API decodes the header too.
		assert decompress(encoded)! == data, 'case ${i}'
	}
}

fn test_encoder_raw_roundtrip() {
	for i, data in [[]u8{}, [u8(7)], 'banana'.repeat(500).bytes(), randomish(30000)] {
		encoded := encode_lzma1_raw(data, EncodeOptions{})!
		got := decode_lzma1(encoded, Properties{}, -1, default_memlimit)!
		assert got == data, 'case ${i}'
	}
}

fn test_memlimit_rejects() {
	decompress(read_fixture('text.default.xz'), memlimit: 1024) or {
		assert err.msg().contains('memlimit')
		return
	}
	assert false
}
