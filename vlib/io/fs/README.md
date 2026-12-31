# io.fs

`io.fs` defines small filesystem interfaces that can be shared by different
backends and virtual filesystems.

The module is modeled after Go's `io/fs` package, but follows V naming and type
conventions.

Current helpers:

- `valid_path(name string) bool`
- `read_file(filesystem FS, name string) ![]u8`
- `read_dir(filesystem FS, name string) ![]DirEntry`
- `stat(filesystem FS, name string) !FileInfo`
- `glob(filesystem FS, pattern string) ![]string`
- `sub(filesystem FS, dir string) !FS`
- `walk_dir(filesystem FS, root string, cb os.WalkDirFn) !`
- `read_file_range(filesystem FS, name string, offset i64, len int) ![]u8`
  Returns the available bytes when a range extends past the end of a file.
- `dir(root string) FS`
- `file_info_to_dir_entry(info FileInfo) DirEntry`

`SeekFile` and `ReadAtFile` extend `File` for backends that can move the read
position or read at an offset without moving it.

## Filesystem implementations

- `dir(path)` - a view of a host directory, like Go's `os.DirFS`.
- `memfs()` - a writable in-memory filesystem (`MemFS`).
- `union_fs(layers)` - the first layer that has a file wins; directory listings
  merge all layers.
- `mount(root, at, child)` - expose `child` under the `at` prefix of `root`.
- `overlay(base, upper)` - copy-on-write: reads fall through from `upper` to
  `base`, writes go to `upper`, and removals are whiteouts.

Directory listings from `dir(path)` report symbolic links as links, including dangling
links. `walk_dir` visits these entries without descending into linked directories.
On Windows, listed links have a name and type only. Opening a path still follows links.

The `io.fs.archive` submodule serves ZIP, tar and tar.gz archives as read-only
filesystems.
