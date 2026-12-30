# encoding.magic

`encoding.magic` identifies common file formats from their leading bytes
("magic numbers"). It is meant for triage of untrusted input: every check is
bounds safe, and short or unrecognized input simply returns `.unknown`.

## Usage

```v
import encoding.magic

fn main() {
	data := '%PDF-1.7'.bytes()
	kind := magic.detect(data)
	println(kind) // PDF
	println(kind.mime_type()) // application/pdf
}
```

`detect_file(path) !Kind` reads up to 32,774 leading bytes. For MZ files it can also read
four bytes at the PE header offset.

## Detected formats

Executables and bytecode: PE, ELF, Mach-O (thin and universal), Java class,
WebAssembly, DEX. Containers and data: SQLite, ZIP, gzip, bzip2, xz, zstd, 7z,
RAR, tar, OLE/CFB, ISO 9660, PEM. Documents and images: PDF, PNG, JPEG, GIF,
WebP.

The 64-bit universal Mach-O signature (0xCAFEBABF) identifies a universal binary directly.
The shared `\xca\xfe\xba\xbe` magic of universal Mach-O binaries and Java class
files is disambiguated through the big-endian architecture count: a plausible
count (1-16) means Mach-O, anything else is treated as a Java class.
