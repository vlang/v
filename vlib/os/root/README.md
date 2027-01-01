# os.root

`os.root` provides directory-limited filesystem access, ported from Go 1.24's
`os.Root` (`os.OpenRoot`). A `Root` confines every operation to one directory
tree: paths that climb above the root, absolute paths, and symlinks that lead
outside the root are rejected with an `escapes root` error.

## Usage

```v
import os
import os.root

r := root.open_root('/srv/app')!
defer {
	os.rmdir_all(r.root_path()) or {}
}
r.write_file('config/settings.txt', 'ok')!
data := r.read_file('config/settings.txt')!
```

`open_root(path)` resolves symlinks in `path` with `os.real_path` and stores the
canonical directory path, returned by `root_path()`. The path must name an
existing directory.

## Confined operations

`Root` offers `open`, `create`, `open_file`, `read_file`, `write_file`, `mkdir`,
`mkdir_all`, `stat`, `lstat`, `remove`, `remove_all`, `rename`, `link`,
`symlink`, `readlink`, `chmod`, `chown`, `lchown`, and `chtimes`. Paths are
relative to the root and follow `os` conventions (`os.MkdirParams`,
`os.open_file` modes, and `os.utime` seconds for `chtimes`).

- `.` components are ignored and `..` is allowed only while it stays inside
  the root.
- Existing path prefixes are resolved with `os.real_path`; a resolved prefix
  that lies outside the canonical root fails the operation, including when an
  intermediate directory is a symlink pointing outside and the final component
  does not exist yet.
- On Unix, symlink target text is also checked so that a relative target cannot
  climb out of the root and back in, and absolute targets are rejected.
- `symlink` does not validate its target text, matching Go: a link may point
  outside the root, but operations that follow it through `Root` fail.
- `lstat`, `lchown`, `readlink`, `remove`, `remove_all`, `rename`, `link`, and
  `symlink` operate on the final component without following it, so a symbolic
  link to an outside path can still be inspected or removed.

## Platform notes

On Windows, both `/` and `\` separate path elements; drive-rooted, UNC, and
drive-relative paths such as `C:file` are rejected. Root containment compares
paths case-insensitively there. `readlink` is not implemented by V's `os`
module on Windows, so symlink targets are checked through `os.real_path` only,
and `lchown` returns an error. On Unix, `\` is a normal filename character.

Like Go's `os.Root`, this is a path-based port: it does not hold a directory
descriptor, so a concurrent rename of a directory can cause a
time-of-check-to-time-of-use race between validation and the operation.