# encoding.macho

`encoding.macho` parses Mach-O images (executables, dylibs, bundles, object
files and fat binaries): the header, load commands, segments, sections and
symbol table. It never loads or executes an image, so it is safe to point at
untrusted files for triage and forensics.

## Usage

```v
import encoding.macho

fn main() {
	file := macho.parse_file('MyApp')!
	println(file.cpu)
	println(file.file_type)
	for segment in file.segments {
		println('${segment.name} 0x${segment.vmaddr:x}+0x${segment.vmsize:x}')
	}
	if file.has_code_signature() {
		println('code signature at 0x${file.code_signature.offset:x}')
	}
	for symbol in file.symbols()! {
		println('${symbol.name} 0x${symbol.value:x}')
	}
}
```

Fat (universal) binaries are parsed separately; each slice is an ordinary thin
image:

```v
import encoding.macho

fn main() {
	fat := macho.parse_fat_file('UniversalApp')!
	for i in 0 .. fat.arches.len {
		slice := fat.file(i)!
		println('${slice.cpu}: ${slice.sections.len} sections')
	}
}
```

## What is exposed

- `File`: CPU type and subtype, file type, flags, UUID, entry offset, code
  signature range, encryption flag, the image's own install name (`id_dylib`)
  and the list of linked dylibs.
- `segments` and `sections`: names, virtual addresses and sizes, file offsets,
  protections and section flags.
- `symbols()`: `nlist` entries with names resolved through the string table.
- `FatFile`/`FatArch`: the architecture table of a universal binary and
  `file(index)` to parse one slice.

Only little-endian thin images and 32-bit fat headers are supported; the parser
returns a clear error for the others.
