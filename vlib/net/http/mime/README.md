## Description

`net.http.mime` maps file extensions to MIME types and back:

- `get_mime_type(ext)` and `lookup(ext)` return the MIME type for an
  extension.
- `get_content_type(mt)`, `get_default_ext(mt)`, `get_complete_mime_type(mt)`
  and `exists(mt)` work from a MIME type.
- `MimeType{source, extensions, compressible, charset}` describes an entry.

```v
import net.http.mime

fn main() {
	println(mime.get_mime_type('.html'))
	println(mime.get_default_ext('text/html'))
}
```
