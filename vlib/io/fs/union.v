module fs

// UnionFS searches its layers in order: the first layer with a path wins for
// files, while directory listings merge the entries of every layer.
struct UnionFS {
	layers []FS
}

// union_fs returns a filesystem that reads from `layers` in order. The first
// layer that has a path wins for open, read_file and stat. read_dir merges the
// entries of every layer, keeping the first entry for a duplicate name, and
// sorts them. An empty list is an empty filesystem.
//
// It is named union_fs because `union` is a V keyword and cannot be called.
pub fn union_fs(layers []FS) FS {
	return FS(UnionFS{
		layers: layers.clone()
	})
}

// merged_dir_entries sorts the entries collected by name in `merged`.
fn merged_dir_entries(merged map[string]DirEntry) []DirEntry {
	mut names := merged.keys()
	names.sort()
	mut entries := []DirEntry{cap: names.len}
	for name in names {
		entries << merged[name]
	}
	return entries
}

fn (u UnionFS) open(name string) !File {
	if !valid_path(name) {
		return error('fs: open: invalid path `${name}`')
	}
	for layer in u.layers {
		if file := layer.open(name) {
			return file
		}
	}
	return error('fs: open `${name}`: no such file or directory')
}

fn (u UnionFS) read_file(name string) ![]u8 {
	if !valid_path(name) {
		return error('fs: read_file: invalid path `${name}`')
	}
	for layer in u.layers {
		if _ := stat(layer, name) {
			return read_file(layer, name)
		}
	}
	return error('fs: read_file `${name}`: no such file or directory')
}

fn (u UnionFS) read_dir(name string) ![]DirEntry {
	if !valid_path(name) {
		return error('fs: read_dir: invalid path `${name}`')
	}
	mut merged := map[string]DirEntry{}
	mut found := false
	for layer in u.layers {
		if entries := read_dir(layer, name) {
			found = true
			for entry in entries {
				if entry.name() in merged {
					continue
				}
				merged[entry.name()] = entry
			}
		}
	}
	if !found {
		return error('fs: read_dir `${name}`: no such directory')
	}
	return merged_dir_entries(merged)
}

fn (u UnionFS) stat(name string) !FileInfo {
	if !valid_path(name) {
		return error('fs: stat: invalid path `${name}`')
	}
	for layer in u.layers {
		if info := stat(layer, name) {
			return info
		}
	}
	return error('fs: stat `${name}`: no such file or directory')
}

fn (u UnionFS) sub(dir string) !FS {
	if !valid_path(dir) {
		return error('fs: sub: invalid path `${dir}`')
	}
	if dir == '.' {
		return FS(u)
	}
	return FS(SubFSImpl{
		fs:  FS(u)
		dir: dir
	})
}

// MountFS shows a child filesystem under one directory of a root filesystem.
struct MountFS {
	root  FS
	child FS
	at    string
}

// mount returns `child` mounted at `at` in `root`. Paths outside the mount are
// answered by `root`; inside it the child is asked first and `root` is the
// fallback. A listing of the mount point merges both, with the child winning on
// duplicate names. An invalid `at` (see `valid_path`) returns `root` unchanged.
pub fn mount(root FS, at string, child FS) FS {
	if !valid_path(at) {
		return root
	}
	return FS(MountFS{
		root:  root
		child: child
		at:    at
	})
}

// relative returns the child path for `name`, or none when `name` is outside
// the mount.
fn (m MountFS) relative(name string) ?string {
	if m.at == '.' {
		return name
	}
	if name == m.at {
		return '.'
	}
	if name.starts_with(m.at + '/') {
		return name[m.at.len + 1..]
	}
	return none
}

fn (m MountFS) open(name string) !File {
	if !valid_path(name) {
		return error('fs: open: invalid path `${name}`')
	}
	if rel := m.relative(name) {
		if file := m.child.open(rel) {
			return file
		}
	}
	return m.root.open(name)
}

fn (m MountFS) read_file(name string) ![]u8 {
	if !valid_path(name) {
		return error('fs: read_file: invalid path `${name}`')
	}
	if rel := m.relative(name) {
		if data := read_file(m.child, rel) {
			return data
		}
	}
	return read_file(m.root, name)
}

fn (m MountFS) read_dir(name string) ![]DirEntry {
	if !valid_path(name) {
		return error('fs: read_dir: invalid path `${name}`')
	}
	if name == m.at {
		mut merged := map[string]DirEntry{}
		mut found := false
		if entries := read_dir(m.child, '.') {
			found = true
			for entry in entries {
				merged[entry.name()] = entry
			}
		}
		if entries := read_dir(m.root, name) {
			found = true
			for entry in entries {
				if entry.name() in merged {
					continue
				}
				merged[entry.name()] = entry
			}
		}
		if !found {
			return error('fs: read_dir `${name}`: no such directory')
		}
		return merged_dir_entries(merged)
	}
	if rel := m.relative(name) {
		if entries := read_dir(m.child, rel) {
			return entries
		}
	}
	return read_dir(m.root, name)
}

fn (m MountFS) stat(name string) !FileInfo {
	if !valid_path(name) {
		return error('fs: stat: invalid path `${name}`')
	}
	if rel := m.relative(name) {
		if info := stat(m.child, rel) {
			return info
		}
	}
	return stat(m.root, name)
}

fn (m MountFS) sub(dir string) !FS {
	if !valid_path(dir) {
		return error('fs: sub: invalid path `${dir}`')
	}
	if dir == '.' {
		return FS(m)
	}
	return FS(SubFSImpl{
		fs:  FS(m)
		dir: dir
	})
}
