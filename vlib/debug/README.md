## Description

`debug` is a namespace for binary format and debug info parsers. The
top-level module has no public API of its own; the parsers live in its
submodules.

## Submodules

### dwarf

`dwarf.parse_info(info, abbrev)` decodes the `.debug_info` compilation units
(DWARF 2-5, DWARF32 only) into DIE trees, using the `.debug_abbrev` bytes.
`dwarf.parse_line_tables(line, addr_size, str, line_str)` decodes every
`.debug_line` unit (versions 2-5) into its directories, files and line rows.
`parse_ranges` and `parse_loc_expr` decode `.debug_ranges` lists and location
expressions. The functions take raw section bytes, for example the sections
found with `debug.macho`. Unsupported forms, such as the DWARF 5 indexed
`strx`/`addrx` forms, return an error.

```v
import debug.dwarf
import os

fn main() {
	line := os.read_bytes('debug_line.bin') or { return }
	tables := dwarf.parse_line_tables(line, 8, []u8{}, []u8{}) or { panic(err) }
	for table in tables {
		for row in table.rows {
			println('0x${row.address:x} ${row.file}:${row.line}')
		}
	}
}
```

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
