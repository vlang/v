module fs

// MemoryFileSystem is a small in-memory filesystem used for tests, build
// pipelines, and browser fallbacks.
pub struct MemoryFileSystem {
mut:
	files map[string][]u8
}

// new_memory creates an empty in-memory filesystem.
pub fn new_memory() &MemoryFileSystem {
	return &MemoryFileSystem{}
}

// FileEntry is one file stored in a MemoryFileSystem.
pub struct FileEntry {
pub:
	path string
	data []u8
}

// entries returns every file, sorted by path. The data slices are views into
// the filesystem and must not be mutated.
pub fn (m &MemoryFileSystem) entries() []FileEntry {
	mut paths := m.files.keys()
	paths.sort()
	mut result := []FileEntry{cap: paths.len}
	for path in paths {
		result << FileEntry{
			path: path
			data: m.files[path]
		}
	}
	return result
}

// read returns the contents of a file.
pub fn (m &MemoryFileSystem) read(path string) ![]u8 {
	key := clean_path(path.clone())
	data := m.files[key] or { return error('fs: ${path} not found') }
	return data
}

// write stores a file, creating parent directories implicitly.
pub fn (mut m MemoryFileSystem) write(path string, data []u8) ! {
	m.files[clean_path(path)] = data.clone()
}

// write_text stores UTF-8 text.
pub fn (mut m MemoryFileSystem) write_text(path string, text string) ! {
	m.write(path, text.bytes())!
}

// exists reports whether a file exists.
pub fn (m &MemoryFileSystem) exists(path string) bool {
	return clean_path(path) in m.files
}

// remove deletes a file.
pub fn (mut m MemoryFileSystem) remove(path string) ! {
	key := clean_path(path.clone())
	if key !in m.files {
		return error('fs: ${path} not found')
	}
	m.files.delete(key)
}

// remove_dir_all deletes a file or every file below a directory.
pub fn (mut m MemoryFileSystem) remove_dir_all(path string) ! {
	key := clean_path(path.clone())
	prefix := if key.len > 0 { key + '/' } else { '' }
	mut doomed := []string{}
	for file in m.files.keys() {
		if file == key || file.starts_with(prefix) {
			doomed << file
		}
	}
	if doomed.len == 0 && key.len > 0 {
		return error('fs: ${path} not found')
	}
	for file in doomed {
		m.files.delete(file)
	}
}

// list returns the immediate children of a directory, sorted by name.
pub fn (m &MemoryFileSystem) list(path string) []string {
	mut prefix := clean_path(path)
	if prefix.len > 0 {
		prefix += '/'
	}
	mut names := []string{}
	for file in m.files.keys() {
		if !file.starts_with(prefix) {
			continue
		}
		rest := file[prefix.len..]
		name := rest.all_before('/')
		if name !in names {
			names << name
		}
	}
	names.sort()
	return names
}

// mkdir_all is a no-op for the memory backend because directories are implied
// by file paths. It exists so callers can use one API across backends.
pub fn (mut m MemoryFileSystem) mkdir_all(path string) ! {
	_ = clean_path(path)
}
