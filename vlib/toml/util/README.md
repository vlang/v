## Description

`toml.util` holds small helpers shared by the TOML implementation:
`is_ascii_control_character(c)` and `is_illegal_ascii_control_character(c)`
classify bytes, and `is_key_char(c)` reports whether a byte can appear in a
bare key. `printdbg(id, message)` prints debug output when the parser is built
with `-d trace_toml`.

```v
import toml.util

fn main() {
	assert util.is_key_char(`a`)
	assert !util.is_key_char(` `)
}
```
