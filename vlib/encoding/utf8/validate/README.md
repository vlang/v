## Description

`encoding.utf8.validate` checks UTF-8 well-formedness: `utf8_string(s)` tests
a V string, and `utf8_data(ptr, len)` tests a raw byte buffer.

```v
import encoding.utf8.validate

fn main() {
	assert validate.utf8_string('hello Γ£ô')
	assert !validate.utf8_string([u8(0xff)].bytestr())
}
```
