## Description

`io.util` creates temporary files and directories.

- `temp_dir(options)` creates a temporary directory and returns its path.
- `temp_file(options)` creates a temporary file and returns it together with
  its path.

Both take `@[params]` option structs (`TempDirOptions`, `TempFileOptions`) with
a `path` (the parent directory, `os.temp_dir()` by default) and a `pattern`
for the generated name. The caller is responsible for removing what it
created.

```v
import io.util
import os

fn main() {
	dir := util.temp_dir() or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	println(dir)
	mut file, path := util.temp_file(path: dir) or { panic(err) }
	println(path)
	file.close()
}
```
