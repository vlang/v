## Description

`os.font` locates system fonts. `default()` returns the path of the default
font, and `get_path_variant(font_path, variant)` derives the path of another
style of the same family, where `Variant` is `normal`, `bold`, `mono` or
`italic`. The paths are plain strings, suitable for passing to graphics and
text libraries.

```v
import os.font

fn main() {
	path := font.default()
	println('default font: ${path}')
	if path != '' {
		println('bold: ${font.get_path_variant(path, .bold)}')
	}
}
```
