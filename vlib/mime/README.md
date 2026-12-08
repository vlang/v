## Description

`mime` is a namespace for MIME parsing helpers. The top-level module has no
public API of its own; the parsers live in its submodules.

## Submodules

### multipart

`multipart.parse(body, boundary)` splits a multipart body (for example a
`multipart/form-data` request) into `Part` values, in wire order. Each part
exposes the metadata from its headers plus the raw bytes of its body:

- `field_name` - the `name` parameter of `Content-Disposition`
- `file_name` - the `filename` parameter of `Content-Disposition`
- `content_type` - the raw `Content-Type` header value, or an empty string
- `data` - the raw body bytes of the part

```v
import mime.multipart

fn main() {
	body := '--b\r\nContent-Disposition: form-data; name="field1"\r\n\r\nvalue1\r\n--b--\r\n'
	parts := multipart.parse(body, 'b')
	assert parts.len == 1
	assert parts[0].field_name == 'field1'
	assert parts[0].data == 'value1'
}
```

Parsing preserves duplicate field names and the order in which parts appear.
Preamble and epilogue are ignored, transfer encodings are not decoded, and
nested multipart bodies are returned as raw data. An invalid boundary yields no
parts, and parsing stops at the first malformed or incomplete part, returning
the parts that were complete before it.
