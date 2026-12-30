# encoding.pe

`encoding.pe` parses PE/COFF image headers: the DOS stub, the COFF file
header, the PE32/PE32+ optional header, the data directories and the section
table. It never loads or executes an image.

## Usage

```v
import encoding.pe

fn main() {
	file := pe.parse_file('app.exe')!
	println(file.machine)
	println(file.is_64bit)
	println(file.subsystem)
	for section in file.sections {
		println('${section.name} @ 0x${section.virtual_address:x}')
	}
	if directory := file.directory(.import_table) {
		println('imports at RVA 0x${directory.address:x}')
	}
	// Convert an RVA to a file offset before reading bytes from the file.
	offset := file.rva_to_offset(file.entry_point)!
	println('entry point file offset: 0x${offset:x}')
}
```

`parse_bytes(data) !&File` parses an image that is already in memory.

## What is exposed

- `File`: machine, subsystem, timestamp, image base, entry point, alignments,
  size of image and headers, checksum, DLL characteristics and the
  `supports_aslr()` / `supports_nx()` / `is_dll()` helpers.
  `is_executable()` checks for the executable image flag and excludes DLLs.
- `directories`: up to 16 optional-header data directory entries. Addresses are
  RVAs, except `.certificate_table`, which is a file offset into the
  Authenticode attribute certificate table.
- `sections`: name, virtual size and address, raw size and offset, and
  characteristics.
- `section_for_rva(rva)` finds the section containing an RVA. When the section's
  virtual size is zero, this lookup and `rva_to_offset` use its raw size instead.
- `rva_to_offset(rva)`: maps an RVA in the headers or a section to a file offset.
  It returns an error if the byte lies outside the input or in the zero-filled
  part of a section.
