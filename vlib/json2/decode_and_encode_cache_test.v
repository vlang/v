module json2

struct ColdDecodeCacheMessage {
	id     int
	text   string @[json: 'body']
	active bool
	values []int
}

fn decode_cache_worker(ready chan bool, start chan bool, done chan bool) {
	ready <- true
	_ := <-start
	for _ in 0 .. 100 {
		value := decode[ColdDecodeCacheMessage]('{"id":42,"body":"ready","active":true,"values":[1,2,3]}') or { panic(err) }
		assert value.id == 42
		assert value.text == 'ready'
		assert value.active
		assert value.values == [1, 2, 3]
	}
	done <- true
}

fn test_decode_cache_publishes_complete_metadata_on_concurrent_first_use() {
	ready := chan bool{cap: 32}
	start := chan bool{cap: 32}
	done := chan bool{cap: 32}
	for _ in 0 .. 32 { spawn decode_cache_worker(ready, start, done) }
	for _ in 0 .. 32 { _ := <-ready }
	for _ in 0 .. 32 { start <- true }
	for _ in 0 .. 32 { _ := <-done }
}

struct CachedKeyMessage {
	missing string @[omitempty]
	id      int
	text    string @[json: 'body']
	hidden  string @[skip]
	opt     ?int
}

fn test_cached_keys_preserve_omission_and_append_buffer_ownership() {
	mut output := []u8{cap: 1}
	output << `!`
	encode_append(CachedKeyMessage{ id: 7, text: 'hello' }, mut output)
	assert output.bytestr() == '!{"id":7,"body":"hello"}'
	retained := output.clone()
	output.clear()
	encode_append(CachedKeyMessage{ missing: 'first', id: 8, text: '\n', opt: 9 }, mut output)
	assert output.bytestr() == '{"missing":"first","id":8,"body":"\\n","opt":9}'
	assert retained.bytestr() == '!{"id":7,"body":"hello"}'
}

struct KeyEncoderPair {
mut:
	cached    Encoder
	reference Encoder
}

fn reset_key_encoder(mut encoder Encoder) {
	encoder.output.clear()
	encoder.level = 0
	encoder.prefix = ''
}

fn test_cached_keys_match_uncached_encoding_for_every_byte_and_layout() {
	mut pairs := []KeyEncoderPair{cap: 6}
	for escape_unicode in [false, true]! {
		for layout in 0 .. 3 {
			options := EncoderOptions{
				escape_unicode: escape_unicode
				prettify:       layout > 0
				legacy_layout:  layout == 2
				indent_string:  '--'
				newline_string: '\r\n'
			}
			pairs << KeyEncoderPair{
				cached:    Encoder{ EncoderOptions: options, output: []u8{cap: 32} }
				reference: Encoder{ EncoderOptions: options, output: []u8{cap: 32} }
			}
		}
	}
	attrs := []VAttribute{}
	for offset in [0, 1, 7, 8, 15, 16, 31]! {
		mut bytes := ('a'.repeat(offset) + 'xtail').bytes()
		for b in 0 .. 256 {
			bytes[offset] = u8(b)
			key := bytes.bytestr()
			info := encoder_field_info(key, attrs)
			for mut pair in pairs {
				for first in [false, true]! {
					reset_key_encoder(mut pair.cached)
					reset_key_encoder(mut pair.reference)
					assert pair.cached.encode_cached_struct_key(first, info) == pair.reference.encode_object_key(first,
						key)
					assert pair.cached.output == pair.reference.output, 'offset ${offset}, byte ${b}'
					assert pair.cached.level == pair.reference.level
					assert pair.cached.prefix == pair.reference.prefix
				}
			}
		}
	}
}

struct ColdCachedKeyMessage {
	id   int
	text string @[json: 'body']
}

struct OtherColdCachedKeyMessage {
	active bool
	nested ColdCachedKeyMessage
}

fn cached_key_worker(ready chan bool, start chan bool, done chan bool) {
	ready <- true
	_ := <-start
	for _ in 0 .. 50 {
		assert encode(OtherColdCachedKeyMessage{ active: true, nested: ColdCachedKeyMessage{ id: 2, text: 'y' } }) == '{"active":true,"nested":{"id":2,"body":"y"}}'
		assert encode(ColdCachedKeyMessage{ id: 1, text: 'x' }) == '{"id":1,"body":"x"}'
		assert encode(ColdCachedKeyMessage{ id: 1, text: 'x' }, prettify: true) == '{\n    "id": 1,\n    "body": "x"\n}'
	}
	done <- true
}

fn test_cached_keys_publish_immutable_metadata_on_concurrent_first_use() {
	ready := chan bool{cap: 8}
	start := chan bool{cap: 8}
	done := chan bool{cap: 8}
	for _ in 0 .. 8 {
		spawn cached_key_worker(ready, start, done)
	}
	for _ in 0 .. 8 {
		_ := <-ready
	}
	for _ in 0 .. 8 {
		start <- true
	}
	for _ in 0 .. 8 {
		_ := <-done
	}
}
