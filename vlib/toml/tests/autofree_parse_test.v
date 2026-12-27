// vtest vflags: -autofree -gc none
// The parser's table views share the root map's storage. Ownership cleanup
// must not drop them, or the returned document points into freed memory
// (see issue #34577: values corrupted and `map.hash_fn is nil` panics).
import toml
import os

fn test_parse_text_top_level_key() {
	doc := toml.parse_text('a = 1')!
	assert doc.value('a').int() == 1
}

fn test_parse_text_table() {
	doc := toml.parse_text('[web]\nport = 9009\n')!
	assert doc.value('web.port').int() == 9009
}

fn test_parse_nested_inline_tables() {
	doc := toml.parse_text('a = { b = { c = 1 }, d = { e = 2 } }')!
	assert doc.value('a.b.c').int() == 1
	assert doc.value('a.d.e').int() == 2
}

fn test_parse_file() {
	path := os.join_path(os.vtmp_dir(), 'toml_autofree_parse_${os.getpid()}.toml')
	os.write_file(path, '[web]\nport = 9009\n')!
	defer {
		os.rm(path) or {}
	}
	doc := toml.parse_file(path)!
	assert doc.value('web.port').int() == 9009
}

// see https://github.com/vlang/v/issues/36467
fn test_parse_array_of_tables() {
	doc := toml.parse_text('name = "x"\n\n[[server]]\nhost = "a"\nport = 1\n\n[[server]]\nhost = "b"\nport = 2\n')!
	assert doc.value('name').string() == 'x'
	assert doc.value('server[0].host').string() == 'a'
	assert doc.value('server[1].host').string() == 'b'
	assert doc.value('server[1].port').int() == 2
}
