## Description

`encoding.iconv` converts text between character encodings using the system
`iconv`:

- `encoding_to_vstring(bytes, fromcode) !string` decodes bytes of any
  supported encoding into a V string.
- `vstring_to_encoding(str, tocode) ![]u8` encodes a V string into another
  encoding.
- `read_file_encoding(path, encoding) !string` and
  `write_file_encoding(path, text, encoding, bom) !` read and write files.
- `create_utf_string_with_bom` and `remove_utf_string_with_bom` add or strip
  UTF byte order marks.

Encoding names are the ones `iconv` understands, such as `UTF-8`, `UTF-16` or
`ISO-8859-1`.

```v
import encoding.iconv

fn main() {
	text := 'hello'
	bytes := iconv.vstring_to_encoding(text, 'UTF-16') or { panic(err) }
	back := iconv.encoding_to_vstring(bytes, 'UTF-16') or { panic(err) }
	assert back == text
}
```
