## Description

`pico_http_parser` is a backwards-compatible alias for `picohttpparser`. It
re-exports the `Header`, `Request` and `Response` types and the `u64toa`
helper, so code that imports the old module name keeps working. New code can
import `picohttpparser` directly.

## Examples

```v
import pico_http_parser

fn main() {
	mut request := pico_http_parser.Request{}
	consumed := request.parse_request('GET / HTTP/1.1\r\nHost: example.com\r\n\r\n') or {
		panic(err)
	}
	assert consumed > 0
	assert request.method == 'GET'
	assert request.path == '/'
	assert request.headers[0].name == 'Host'
}
```
