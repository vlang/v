module embed_file

// EmbeddedFile is one file of an EmbeddedFS.
// `name` is the slash-separated path relative to the filesystem root,
// and `file` holds the embedded bytes.
pub struct EmbeddedFile {
pub:
	name string
	file EmbedFileData
	// hash is the FNV-1a hash of the file contents, computed at compile time
	// when the payload is embedded. It is 0 when it is not known, as in a
	// development build that reads the file from disk.
	hash u64
}

// EmbeddedFS is a read-only filesystem over files embedded at compile time,
// by `$embed_dir` or `$embed_files`. `files` is sorted by `name`, and every
// name uses `/` as its separator, on every platform.
//
// `aroot` is the absolute directory the files were read from. The compiler
// records it as a build input, and it is what lets a later build notice files
// added to the directory. It is empty in EmbeddedFS values built by hand, and
// in builds that carry the payloads instead of reloading them.
//
// The files are borrowed from the compiled-in constants: an EmbeddedFS does not
// own them, so its entries must not be freed individually.
pub struct EmbeddedFS {
pub:
	root  string
	aroot string
	files []EmbeddedFile
mut:
	// include_all keeps names starting with `.` or `_` in a live view.
	include_all bool
	// rules are the patterns a live view matches source files against. They
	// are only present in a development build.
	rules []EmbedRule
}

// EmbedRule limits a live EmbeddedFS to the files one embed pattern selects.
// `prefix` is the directory the pattern is relative to, with `.` for the root,
// and `pattern` is the wildcard remainder.
pub struct EmbedRule {
pub:
	prefix  string
	pattern string
}

// EmbeddedChild is one immediate child of a directory in an EmbeddedFS.
pub struct EmbeddedChild {
pub:
	name   string
	is_dir bool
}

// file_index returns the position of `name` in the sorted file list, or -1.
fn (ef EmbeddedFS) file_index(name string) int {
	mut lo := 0
	mut hi := ef.files.len
	for lo < hi {
		mid := (lo + hi) / 2
		if ef.files[mid].name < name {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	if lo < ef.files.len && ef.files[lo].name == name {
		return lo
	}
	return -1
}

// relative_rest returns the part of the file `name` below the directory `dir`,
// or none when the file is not inside it.
fn relative_rest(name string, dir string) ?string {
	if dir == '.' {
		return name
	}
	if name.starts_with(dir + '/') {
		return name[dir.len + 1..]
	}
	return none
}

// dir_exists reports whether `name` is the root or a directory of the tree,
// that is, whether any embedded file lives below it.
fn (ef EmbeddedFS) dir_exists(name string) bool {
	if name == '.' {
		return true
	}
	for file in ef.files {
		if file.name.starts_with(name + '/') {
			return true
		}
	}
	return false
}

// child_names returns the immediate children of the directory `dir`, sorted,
// with directories derived from the paths of the files below them.
fn (ef EmbeddedFS) child_names(dir string) []EmbeddedChild {
	mut seen := map[string]bool{}
	mut children := []EmbeddedChild{}
	for file in ef.files {
		rest := relative_rest(file.name, dir) or { continue }
		slash := rest.index_u8(`/`)
		name := if slash >= 0 { rest[..slash] } else { rest }
		is_dir := slash >= 0
		if name in seen {
			if is_dir {
				for i in 0 .. children.len {
					if children[i].name == name {
						children[i] = EmbeddedChild{
							name:   name
							is_dir: true
						}
						break
					}
				}
			}
			continue
		}
		seen[name] = true
		children << EmbeddedChild{
			name:   name
			is_dir: is_dir
		}
	}
	children.sort(a.name < b.name)
	return children
}

// file_size returns the embedded size of the file `name`, or 0 when it is not
// an embedded file.
fn (ef EmbeddedFS) file_size(name string) int {
	index := ef.file_index(name)
	if index < 0 {
		return 0
	}
	return ef.files[index].file.len
}

// content_hash returns the compile time content hash of the embedded file
// `name`, or none when this build did not embed its bytes.
pub fn (ef EmbeddedFS) content_hash(name string) ?u64 {
	index := ef.file_index(name)
	if index < 0 || ef.files[index].hash == 0 {
		return none
	}
	return ef.files[index].hash
}
