## Description

`tar` is a module to access tar archives.

Tape archives (tar) are a file format for storing a sequence of files that can be read and written 
as streams. This module covers the reading of the basic sections of archives produced by GNU tools
like Linux command `tar -xvf` but in memory instead modifying the filesystem. Parses directories, 
files, and file's content and manage paths longer than 100 chars.

Directory and file paths join a ustar prefix and name with `/`.
The reader accepts NUL regular-file flags, GNU long names, base-256 file sizes,
and per-entry PAX path and size records. It skips payloads of unknown entry types.
Header checksums are verified for files, directories, links, devices, and FIFOs.

### Read Efficiency

An entire tar file can be read in memory or by chunks. The chunked path keeps in memory a single
decompressed [chunk](https://modules.vlang.io/compress.gzip.html#decompress_with_callback) of 32 KB at a time
and also keeps in memory a single tar block of 512 bytes at a time. Convert paths to strings until
needed and the user reader implementation can stop early the reading process.

To protect against decompression bombs, `read_tar_gz_file`, `read_tar_gz_bytes` and
`Decompressor.read_all` bound decompressed output to `default_max_decompressed_size` (1 GiB);
the `*_bounded` and `read_chunks_bounded` variants accept an explicit limit. GNU long-name
headers are capped at `max_long_name_size` (4096 bytes) and entry sizes at `max_entry_size`
(2 GiB), before any allocation is made.

`Reader.data_block()` receives a borrowed view of the reusable parser buffer.
Consume it during the callback, or clone it to retain the bytes after the callback returns.

### Read Example

The tar blocks are parsed and some fields are passed to `Reader` implemented methods.

```v
import os
import archive.tar

fn main() {
	os.chdir(@VMODROOT) or {}
	path := 'archive/tar/testdata/life.tar.gz'
	reader := tar.new_debug_reader()
	tar.read_tar_gz_file(path, reader)!
}
```
For plain archives, use `tar.read_tar_file(path, reader)!`. A plain archive from a
non-seekable stream is read with `tar.read_tar_reader(r, reader)!`, one 512-byte block at a
time, and extracted with `tar.extract_tar_reader(r, dest, options)!`; the archive is never
held in memory as a whole. An archive already held in memory
is read the same way with `tar.read_tar_bytes(data, reader)!` or
`tar.read_tar_gz_bytes(data, reader)!`, without reading a file first.

Look also in `examples` folder the `tar_gz_reader.v` program.

### Write Example

`tar.Writer` writes ustar archives holding whole regular-file and directory entries to any
`io.Writer`. Names longer than the 100-byte name field are split across the ustar prefix
(at most 155 bytes, as this module's reader accepts) and name fields, or rejected when no
such split exists. Empty names and file names ending in `/` are rejected too. `close()` writes
the terminating blank blocks and does not close the underlying writer.

```v
import archive.tar
import bytes
import os

fn main() {
	mut buf := bytes.new_buffer()
	mut w := tar.new_writer(&buf, tar.WriterOptions{})
	w.add_dir('pkg')!
	w.add_file('pkg/hello.txt', 'hello'.bytes())!
	w.close()!
	os.write_file_array('archive.tar', buf.bytes())!
}
```

For a `.tar.gz` archive, compress the finished bytes with `compress.gzip`.

### Safe Extraction

`extract_tar_file`, `extract_tar_gz_file`, `extract_tar_bytes` and `extract_tar_gz_bytes` write
an archive below a destination directory
with tar-slip protections: absolute paths, `..` components, paths that go through an existing
symbolic link, Windows reserved device names and alternate data streams are rejected, and
links, devices and FIFOs are skipped. Extraction creates files exclusively using `file_mode`
and fails if a file already exists. Use a private destination directory so another process
cannot replace paths during extraction. The limits cover bytes written and entry counts,
including skipped files. For `.tar.gz` extraction the decompression is streamed in chunks
and bounded by a limit derived from `max_total_size` and `max_entries`, so a compressed bomb
is never fully expanded in memory.

```v
import archive.tar

fn main() {
	files := tar.extract_tar_file('archive.tar', 'out', tar.ExtractOptions{
		max_total_size: 64 * 1024 * 1024
		max_entries:    1000
	})!
	println(files)
}
```

Use `tar.new_extractor` with `tar.read_tar_file` when you need the list of skipped
entries or the extractor state afterwards.
