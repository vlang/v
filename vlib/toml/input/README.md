## Description

`toml.input` holds the input configuration used when creating a TOML scanner
or parser. `Config{text, file_path}` should have exactly one of the two fields
set, and `Config.read_input() !string` returns the text or reads the file,
returning a descriptive error when the file cannot be read.

```v
import toml.input

fn main() {
	cfg := input.Config{
		text: 'a = 1'
	}
	text := cfg.read_input() or { panic(err) }
	assert text == 'a = 1'
}
```
