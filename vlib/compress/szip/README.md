## Description

`szip` reads and writes ZIP archives in V, using stored or DEFLATE-compressed entries,
including ZIP64 archives. Multi-disk and encrypted archives are unsupported and return an
error. Reading validates entry bounds, uncompressed sizes and CRC-32 checksums.
New entry names are written as UTF-8 with the ZIP language encoding flag. Names stored
without the flag are decoded as UTF-8 when they are valid UTF-8, and as code page 437
otherwise. Appending preserves the encoding flag and raw name bytes of existing entries.

ZIP64 records are written when an archive holds 65535 entries or more, or when a size or
offset does not fit in 32 bits, and read whenever an archive has them. An entry being
written is held in memory until it is closed; once closed it is in the archive being
written and can no longer be read back through the same `Zip`. In append mode, the
existing entries stay readable through `open_entry_by_index`, since `open_entry` adds an
entry.

In read mode, `open_entry` prefers an exact match for the requested name. If none exists,
it uses the first case-insensitive match in archive order.

When `zip_folder` encounters a symbolic link to a directory inside the source tree,
it returns an error before writing the archive. This also applies with `omit_empty_folders`.

Entries keep a modification time and Unix permissions. `create_entry`, `zip_files` and
`zip_folder` take them from the source files, other written entries get the current time
and mode 0644 (0755 for directories). They are stored in the MS-DOS fields and in an
extended timestamp, read back by `modified()` and `unix_mode()`, and applied to the files
that `extract_zip_to_dir` creates. Only permission bits are restored: set-user-ID,
set-group-ID and sticky bits are dropped.

An archive opened for writing or appending is written to a file in a private temporary
directory created next to it, and replaces the archive, keeping its permissions, when it is
closed. Until then the previous archive is left untouched; an archive that is never closed
leaves that directory behind.

An archive that is not needed as a file is built in memory instead: `create_bytes(level)`
creates one, entries are added as usual, and `to_bytes()` finishes it and returns the
archive bytes (reporting write errors, unlike `close`). A finished archive accepts no more
entries: `open_entry` and `write_entry` return an error. The whole archive is held in memory,
so use the file API for large archives. An archive already in memory is extended the same way
with `append_bytes(data, level)` (or `append_bytes_with_limits`) followed by `to_bytes()`.

Opening an archive for reading only reads its central directory. Each entry is read,
decompressed and checked when it is asked for, so damage to an entry's local header or
data is reported by that read rather than by `open`. `open_lazy(name)` is the same as
`open(name, .no_compression, .read_only)`. `read_entry_bytes` returns the checked bytes
of the current entry, without sizing a buffer from the central directory first. An archive
already in memory is opened with `open_bytes(data)` (or `open_bytes_with_limits`) under the
same rules, without writing it to a file first; the bytes are not copied, so they must not be
mutated while the archive is open.

Any random-access source works the same way: `open_random_reader(r, size)` takes an
`io.RandomReader`, such as an `os.File`, a memory-mapped file (`os.mmap_open`) or a network
range reader, and still reads only the central directory up front, so one small entry of a
huge archive costs only the bytes it touches.

Trailing bytes after the end record, as left by an interrupted download, are tolerated when
a plausible end record is found near the end of the file. This fallback ignores an empty end
record stored inside the archive.

Written entries are compressed once, when they are closed, at the level given to `open`:
`.best_speed` is DEFLATE level 1, `.default_compression` level 6 and `.best_compression`
level 9. An entry that deflate does not make smaller is stored.

## Reading untrusted archives

An archive states how many entries it holds and how much each one expands to. Reading
applies the bounds of `Limits`: the entry count and header sizes when the archive is opened,
the compressed and uncompressed entry sizes, expansion ratio and total size read when an
entry is read. Decompression
stops as soon as an entry passes its declared size. A bound that is hit returns a
`LimitExceeded` error, and the other entries remain readable. `open_with_limits` (and
`open_bytes_with_limits`) raises or lowers the bounds:

```v
import compress.szip

fn main() {
	mut zp := szip.open_with_limits('archive.zip', .no_compression, .read_only,
		max_total_size: 64 * 1024 * 1024
		max_ratio:      100.0
	) or { return }
	zp.close()
}
```

`extract_entry_streaming`, which `extract_zip_to_dir` uses, decodes an entry into a private
temporary directory next to the destination, without holding the decoded entry in memory. The
destination is replaced only after the size and checksum are verified, so a damaged entry
leaves an existing file untouched.

Opening an entry by name in read-only mode returns an error when that entry is missing.
`extract_zip_to_dir` rejects paths outside the destination and paths containing symbolic links.
On POSIX, names such as `12:30.txt` can contain colons. Drive-letter prefixes such
as `C:` are rejected on every platform. Windows rejects all colons in entry names.
Extraction and the `zip_files` and `zip_folder` helpers propagate filesystem errors.
The entry API retains its non-failing `close()` signature; use the helpers (or `to_bytes()`
for an archive built in memory) when write errors must be reported.
