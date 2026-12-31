// Module fstest checks that an io.fs filesystem follows the contracts the
// helpers in io.fs rely on: reading a whole file, listing a directory, stating
// an entry and walking a tree.
module fstest

import io.fs
import os

// File is one entry an FS is expected to contain. `data` is empty for a
// directory.
pub struct File {
pub:
	name   string
	data   []u8
	is_dir bool
}

// file describes a regular file with `name` and `content`.
pub fn file(name string, content string) File {
	return File{
		name: name
		data: content.bytes()
	}
}

// dir describes a directory named `name`.
pub fn dir(name string) File {
	return File{
		name:   name
		is_dir: true
	}
}

// check_fs verifies `filesystem` against `expected`. Every file must read back
// its bytes, every entry must stat with the right kind and size, every parent
// directory must list its immediate children, sub must keep the tree readable,
// and walk_dir must visit each directory before its children in lexical sibling order.
// The root directory `.` is implicit and may also be listed in `expected`.
pub fn check_fs(filesystem fs.FS, expected []File) ! {
	mut by_name := map[string]File{}
	for entry in expected {
		by_name[entry.name] = entry
	}
	for entry in expected {
		info := fs.stat(filesystem, entry.name)!
		if entry.is_dir {
			if !info.is_dir() {
				return error('fstest: `${entry.name}` should be a directory')
			}
			continue
		}
		if info.is_dir() {
			return error('fstest: `${entry.name}` should be a file')
		}
		if info.size() != u64(entry.data.len) {
			return error('fstest: `${entry.name}` has size ${info.size()}, expected ${entry.data.len}')
		}
		got := fs.read_file(filesystem, entry.name)!
		if got != entry.data {
			return error('fstest: `${entry.name}` read back ${got.bytestr()}, expected ${entry.data.bytestr()}')
		}
	}
	// Every parent must list its immediate children exactly once.
	mut children := map[string][]string{}
	for entry in expected {
		if entry.name == '.' {
			continue
		}
		parent := entry.name.all_before_last('/')
		key := if parent == '' || parent == entry.name { '.' } else { parent }
		children[key] << entry.name.all_after_last('/')
	}
	for parent, mut names in children {
		entries := fs.read_dir(filesystem, parent)!
		listed := entries.map(it.name())
		names.sort()
		if listed != names {
			return error('fstest: read_dir(`${parent}`) is ${listed}, expected ${names}')
		}
	}
	// A sub filesystem must keep the same files readable.
	for entry in expected {
		if entry.is_dir || !entry.name.contains('/') {
			continue
		}
		top := entry.name.all_before('/')
		if by_name[top].is_dir {
			subbed := fs.sub(filesystem, top)!
			rest := entry.name[top.len + 1..]
			got := fs.read_file(subbed, rest)!
			if got != entry.data {
				return error('fstest: sub(`${top}`) read `${rest}` back as ${got.bytestr()}')
			}
		}
	}
	// The walk must report the root and every entry.
	mut walked := &Walked{}
	fs.walk_dir(filesystem, '.', fn [mut walked] (cpath string, _ os.WalkDirEntry) os.WalkDirAction {
		walked.paths << cpath
		return .proceed
	})!
	// Sorting whole paths would put a-b before a/b. Walk the sorted siblings
	// depth first, pushing them in reverse order for the stack.
	mut expected_names := []string{}
	mut pending := ['.']
	for pending.len > 0 {
		parent := pending.pop()
		expected_names << parent
		names := children[parent] or { continue }
		for i := names.len - 1; i >= 0; i-- {
			pending << if parent == '.' { names[i] } else { '${parent}/${names[i]}' }
		}
	}
	if walked.paths != expected_names {
		return error('fstest: walk visited ${walked.paths}, expected ${expected_names}')
	}
}

// Walked collects the paths a walk visits.
struct Walked {
mut:
	paths []string
}
