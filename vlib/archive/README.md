## Description

`archive` is a namespace for archive formats: `tar` and `zip`. This module also
provides a unified in-memory facade over both (including `.tar.gz`), with
content-based format detection and safe extraction.

### Unified API

`detect_format` inspects magic bytes and returns `.zip`, `.tar`, `.gzip_tar`,
`.seven_zip` or `.unknown`. The 7z signature is detected, but decompression is
not implemented and `open` returns an error for it.

`open` / `open_with_options` return an `Archive` with `list`, `find`, `info`,
`extract` and `extract_all`:

```v
import archive
import archive.zip

fn main() {
	data := zip.write([
		zip.WriteEntry{'src/main.v', 'module main'.bytes()},
	])!
	a := archive.open(data)!
	println(a.format)
	println(a.list())
	println(a.extract('src/main.v')!)
	a.extract_all('out')!
}
```

For `.tar` and `.gzip_tar`, member contents are buffered in memory under the
configured limits. For `.zip`, parsing uses `archive.zip` and payloads are
decompressed on demand by `extract` and `extract_all`.

### Safety

`Options` bounds `max_entry_size` (256 MiB), `max_total_size` (1 GiB),
`max_ratio` (200, applied to total uncompressed bytes over compressed input
bytes when the input is at least `min_ratio_input` = 4096 bytes), `max_entries`
(100000) and `max_name_len` (4096). These limits are enforced when opening an
archive; zip also enforces a per-Deflate-entry ratio.

All entry names are validated against traversal (`..`, absolute paths, Windows
drive letters and alternate data streams, reserved device names, NUL bytes).
`extract_all` builds every destination path component by component, refuses to
write through existing symbolic links, creates parent directories as needed,
never overwrites existing files, and enforces the total size limit on bytes
written. Use a destination directory writable only by your process to avoid
time-of-check/time-of-use races with a concurrent attacker.
