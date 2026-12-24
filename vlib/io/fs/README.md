# io.fs

`io.fs` defines small filesystem interfaces that can be shared by different
backends and virtual filesystems.

The module is modeled after Go's `io/fs` package, but follows V naming and type
conventions.

Optional extension interfaces:

- `ReadFileFS` (`read_file(name string) ![]u8`)
- `ReadDirFS` (`read_dir(name string) ![]DirEntry`)
- `StatFS` (`stat(name string) !FileInfo`)
- `GlobFS` (`glob(pattern string) ![]string`)
- `SubFS` (`sub(dir string) !FS`)
- `WriteFileFS` (`write_file(name string, data []u8) !`)
- `CreateFS` (`create(name string) !File`)

Current helpers:

- `valid_path(name string) bool`
- `read_file(filesystem FS, name string) ![]u8`
- `read_dir(filesystem FS, name string) ![]DirEntry`
- `stat(filesystem FS, name string) !FileInfo`
- `glob(filesystem FS, pattern string) ![]string`
- `sub(filesystem FS, dir string) !FS`
- `walk_dir(filesystem FS, root string, cb os.WalkDirFn) !`
- `file_info_to_dir_entry(info FileInfo) DirEntry`
- `write_file(filesystem FS, name string, data []u8) !`
- `create(filesystem FS, name string) !File`

`write_file` validates the name and dispatches to `WriteFileFS` when available;
otherwise it calls `create` and writes through the returned handle. `create`
validates the name and dispatches to `CreateFS`, or errors when unsupported.

## Backends

`new_mem_fs()` returns a writable `MemFS` implementing all of the interfaces
above. Paths are slash-separated and validated by `valid_path`, with `.` as the
root directory. Files live in a `map[string][]u8` and directories in a set of
path strings; missing parent directories are created automatically by
`create`, `write_file` and `mkdir`, and a parent that is already a file is an
error. `write_file` replaces the whole slice atomically and stores a copy, so
previously returned slices are unaffected.

Open `MemFile` handles use a backing-reference strategy: they refer to their
`MemFS` and path, fetch the current stored slice on each operation, and commit
writes immediately (zero-filling any gap past the end). `flush` is therefore a
no-op, and other handles see writes right away. `close` marks a handle closed;
subsequent reads and writes return errors. Regular handles also implement
`io.ReaderWriter`, `io.Seeker`, `io.RandomReader`, `io.RandomWriter`,
`io.Peeker`, `io.Sized`, `io.Flusher`, `io.ByteReader`, `io.Closer` and
`fs.ReadDirFile`. Directory handles list direct children in sorted name order
via `read_dir`. Modification times are fixed at `0`.

`os_file_from_path(path string) !OsFile` adapts a read-only `os.File` to
`fs.File`, using `os.Stat` for `stat()` and `os.ls`/`os.lstat` for `read_dir`.
Directory paths skip opening `os.File` (Windows cannot open directories), so
`stat` and `read_dir` work while `read` reports a not-opened error.
`os_file(f os.File) OsFile` wraps an existing `os.File` without a path (so
`stat` and `read_dir` return an error), and `os_file_at(f os.File, path string)`
supplies the path when it is known.

```v
import io
import io.fs

fn main() {
	mut filesystem := fs.new_mem_fs()
	fs.write_file(filesystem, 'notes/hello.txt', 'hello'.bytes()) or { panic(err) }
	assert fs.read_file(filesystem, 'notes/hello.txt') or { panic(err) }.bytestr() == 'hello'
	mut file := fs.create(filesystem, 'notes/out.txt') or { panic(err) }
	mut writer := file as io.Writer
	writer.write('world'.bytes()) or { panic(err) }
	file.close()
	assert fs.read_file(filesystem, 'notes/out.txt') or { panic(err) }.bytestr() == 'world'
}
```

## OsFS

`new_os_fs(root string) !&OsFS` returns a disk-backed `FS` rooted at an existing
directory (relative roots are resolved to absolute paths). It implements all of
the interfaces above with slash-separated paths validated by `valid_path`;
backslashes are treated as separators on Windows so names cannot escape root.
`open` returns an `OsFile` (`fs.File`, `fs.ReadDirFile`, `io.ReaderWriter`,
`io.Seeker`, `io.RandomReader`, `io.RandomWriter`, `io.Peeker`, `io.ByteReader`,
`io.StringWriter`, `io.Flusher`, `io.Closer`), `stat` and `read_dir` use
`os.stat`/`os.ls`/`os.lstat`, and `glob` matches wildcards within one path
element like `MemFS.glob`. `create` creates or truncates via
`os.open_file(full, 'w+', 0o666)` and returns a writable handle;
`write_file` replaces a file's contents, creating missing parent directories.

```v
import io.fs
import os

fn main() {
	filesystem := fs.new_os_fs(os.temp_dir()) or { panic(err) }
	fs.write_file(filesystem, 'v_io_fs_example/hello.txt', 'hello'.bytes()) or {
		panic(err)
	}
	contents := fs.read_file(filesystem, 'v_io_fs_example/hello.txt') or {
		panic(err)
	}
	assert contents.bytestr() == 'hello'
}
```
