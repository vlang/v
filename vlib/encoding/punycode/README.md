## Description

`encoding.punycode` implements Punycode ([RFC 3492](https://tools.ietf.org/html/rfc3492)),
the ASCII-compatible encoding of Unicode strings used in internationalized
domain names. `encode(input)` converts a Unicode string to its Punycode form
and `decode(input)` converts it back; both return an error for invalid input.

```v
import encoding.punycode

fn main() {
	text := 'm├╝nchen'
	encoded := punycode.encode(text) or { panic(err) }
	decoded := punycode.decode(encoded) or { panic(err) }
	assert decoded == text
}
```
