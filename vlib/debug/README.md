## Description

`debug` is a namespace for binary format and debug info parsers. The
top-level module has no public API of its own; the parsers live in its
submodules.

## Submodules

### macho

`macho.new_file(data)` parses a 64-bit Mach-O file in either byte order and
returns a `macho.File` with its `header` and `sections`. Invalid or truncated
load commands return an error. Section contents are not decoded or validated,
and fat binaries and 32-bit Mach-O files are not supported.

```v
import debug.macho
import os

fn main() {
	data := os.read_bytes('a.out') or { return }
	file := macho.new_file(data) or { panic(err) }
	println('cpu type: ${file.header.cpu_type}')
	for section in file.sections {
		println('${section.segname} ${section.name}')
	}
}
```

### pe

`pe.new_file(data)` parses the machine and section headers of a PE image and
returns a `pe.File`. Invalid signatures and truncated headers return an
error; the optional header and section contents are not decoded.
`File.section_by_name(name)` looks up a section, returning an option.

```v
import debug.pe
import os

fn main() {
	data := os.read_bytes('program.exe') or { return }
	image := pe.new_file(data) or { panic(err) }
	println('machine: ${image.machine}')
	if text := image.section_by_name('.text') {
		println('.text virtual size: ${text.virtual_size}')
	}
}
```
