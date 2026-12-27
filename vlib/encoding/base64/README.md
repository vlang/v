## Description

`encoding.base64` encodes and decodes base64 data as defined in
[RFC 4648](https://tools.ietf.org/html/rfc4648). It is ported from Go's
`encoding/base64`.

- `encode(data)` and `encode_str(text)` return standard base64 strings.
- `decode(data)` and `decode_str(text)` return the decoded bytes; invalid
  input produces an empty result.
- `decode_strict(data) ![]u8` accepts only canonical standard base64 and
  returns a `CorruptInputError` for anything else. Use it for input you did
  not encode yourself.
- `url_encode`, `url_encode_str`, `url_decode` and `url_decode_str` use the
  URL-safe alphabet without padding.
- `encode_in_buffer` and `decode_in_buffer` (plus `decode_in_buffer_bytes`)
  write into a buffer supplied by the caller and do not allocate, which is
  suitable for very large data.
- `encode_into`, `decode_into` and `decode_bytes_into` are safe slice-based
  wrappers for those functions: they take a `[]u8` output buffer and return an
  error instead of writing past its end.

```v
import encoding.base64

fn main() {
	encoded := base64.encode('V in base 64'.bytes())
	assert encoded == 'ViBpbiBiYXNlIDY0'
	assert base64.decode(encoded) == 'V in base 64'.bytes()
	assert base64.decode_strict('Zm9v') or { panic(err) } == 'foo'.bytes()
	url := base64.url_encode_str('a+b/c?')
	assert base64.url_decode_str(url) == 'a+b/c?'
}
```
