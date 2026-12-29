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
  UTF byte order marks. Stripping a mark from a BOM-only input returns an empty array.

`read_file_encoding` returns a read error when the file cannot be opened.

Use an encoding name supported by the system, such as `UTF-8` or
`ISO-8859-1`. For UTF-16 and UTF-32, specify the byte order explicitly,
for example `UTF-16LE` or `UTF-32BE`. A name made only of digits, such as
`1252`, names that code page on every platform (`CP1252`).

```v
import encoding.iconv

fn main() {
	text := 'hello'
	bytes := iconv.vstring_to_encoding(text, 'UTF-16LE') or { panic(err) }
	back := iconv.encoding_to_vstring(bytes, 'UTF-16LE') or { panic(err) }
	assert back == text
}
```
