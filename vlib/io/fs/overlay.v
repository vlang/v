module fs

import io
import os
import path

// WritableFS is an FS whose files and directories can be changed.
// mkdir_all is idempotent for an existing directory, and create should return a
// file that also implements io.Writer so that overlay can copy file contents up.
pub interface WritableFS {
	FS
mut:
	create(name string) !File
	mkdir_all(name string, mode os.FileMode) !
	remove(name string) !
	remove_all(name string) !
	rename(old string, new string) !
}

// OverlayState is the shared bookkeeping of an overlay: the paths removed from
// the base layer that must stay hidden.
@[heap]
struct OverlayState {
mut:
	deleted map[string]bool
}

// OverlayFS is a copy-on-write view of a base filesystem with a writable upper
// layer. It is created with `overlay`.
struct OverlayFS {
mut:
	base  FS
	upper WritableFS
	state &OverlayState
}

// overlay returns a copy-on-write filesystem: reads come from `upper` when it
// has a path and from `base` otherwise, and writes go to `upper`. Writing or
// renaming a path that only `base` has copies it into `upper` first; removing
// one only records a whiteout.
//
// Removals are remembered in a small whiteout set, so a removed base path stays
// hidden until something is created again at that path. The 'upper' layer must
// be able to write file contents: `create` should return a file that also
// implements io.Writer, or copying a file up reports an error.
pub fn overlay(base FS, upper WritableFS) WritableFS {
	return WritableFS(OverlayFS{
		base:  base
		upper: upper
		state: &OverlayState{
			deleted: map[string]bool{}
		}
	})
}

// hidden reports whether `name`, or one of its parents, was removed from the
// overlay.
fn (o OverlayFS) hidden(name string) bool {
	mut current := name
	for current != '.' && current != '' {
		if current in o.state.deleted {
			return true
		}
		current = path.dir(current)
	}
	return false
}

// upper_has reports whether the upper layer has `name`.
fn (o OverlayFS) upper_has(name string) bool {
	if _ := stat(o.upper, name) {
		return true
	}
	return false
}

// base_has reports whether the base layer has `name`.
fn (o OverlayFS) base_has(name string) bool {
	if _ := stat(o.base, name) {
		return true
	}
	return false
}

// clear_hidden forgets whiteouts for `name` and its parents, so creating a path
// makes it visible again.
fn (mut o OverlayFS) clear_hidden(name string) {
	mut current := name
	for current != '.' && current != '' {
		if current in o.state.deleted {
			o.state.deleted.delete(current)
		}
		current = path.dir(current)
	}
}

fn (o OverlayFS) open(name string) !File {
	if !valid_path(name) {
		return error('fs: open: invalid path `${name}`')
	}
	if o.upper_has(name) {
		return o.upper.open(name)
	}
	if o.hidden(name) {
		return error('fs: open `${name}`: no such file or directory')
	}
	return o.base.open(name)
}

fn (o OverlayFS) read_file(name string) ![]u8 {
	if !valid_path(name) {
		return error('fs: read_file: invalid path `${name}`')
	}
	if o.upper_has(name) {
		return read_file(o.upper, name)
	}
	if o.hidden(name) {
		return error('fs: read_file `${name}`: no such file or directory')
	}
	return read_file(o.base, name)
}

fn (o OverlayFS) read_dir(name string) ![]DirEntry {
	if !valid_path(name) {
		return error('fs: read_dir: invalid path `${name}`')
	}
	mut merged := map[string]DirEntry{}
	mut found := false
	if !o.hidden(name) {
		if entries := read_dir(o.base, name) {
			found = true
			for entry in entries {
				if o.hidden(path.join(name, entry.name())) {
					continue
				}
				merged[entry.name()] = entry
			}
		}
	}
	if entries := read_dir(o.upper, name) {
		found = true
		for entry in entries {
			merged[entry.name()] = entry
		}
	}
	if !found {
		return error('fs: read_dir `${name}`: no such directory')
	}
	return merged_dir_entries(merged)
}

fn (o OverlayFS) stat(name string) !FileInfo {
	if !valid_path(name) {
		return error('fs: stat: invalid path `${name}`')
	}
	if info := stat(o.upper, name) {
		return info
	}
	if o.hidden(name) {
		return error('fs: stat `${name}`: no such file or directory')
	}
	return stat(o.base, name)
}

fn (o OverlayFS) sub(dir string) !FS {
	if !valid_path(dir) {
		return error('fs: sub: invalid path `${dir}`')
	}
	if dir == '.' {
		return FS(o)
	}
	return FS(SubFSImpl{
		fs:  FS(o)
		dir: dir
	})
}

// copy_up copies `name`, and everything below a directory, from the base layer
// into the upper layer when the upper layer does not have it yet.
fn (mut o OverlayFS) copy_up(name string) ! {
	if o.upper_has(name) {
		return
	}
	info := stat(o.base, name)!
	if info.is_dir() {
		o.upper.mkdir_all(name, info.mode())!
		for entry in read_dir(o.base, name)! {
			o.copy_up(path.join(name, entry.name()))!
		}
		return
	}
	data := read_file(o.base, name)!
	parent := path.dir(name)
	if parent != '.' {
		o.upper.mkdir_all(parent, os.FileMode{
			typ: .directory
		})!
	}
	mut file := o.upper.create(name)!
	mut written := false
	if mut file is io.Writer {
		file.write(data)!
		written = true
	}
	file.close()
	if !written {
		return error('fs: the upper filesystem cannot write the contents of `${name}`')
	}
}

// ensure_upper_parent makes the parent directory of `name` exist in the upper
// layer when the base layer has it, so an upper write can reach `name`.
fn (mut o OverlayFS) ensure_upper_parent(name string) ! {
	parent := path.dir(name)
	if parent == '.' || o.upper_has(parent) {
		return
	}
	if info := stat(o.base, parent) {
		if info.is_dir() {
			o.upper.mkdir_all(parent, info.mode())!
		}
	}
}

fn (mut o OverlayFS) create(name string) !File {
	if !valid_path(name) {
		return error('fs: create: invalid path `${name}`')
	}
	o.clear_hidden(name)
	o.ensure_upper_parent(name)!
	return o.upper.create(name)
}

fn (mut o OverlayFS) mkdir_all(name string, mode os.FileMode) ! {
	if !valid_path(name) {
		return error('fs: mkdir_all: invalid path `${name}`')
	}
	if name == '.' {
		return
	}
	o.clear_hidden(name)
	o.upper.mkdir_all(name, mode)!
}

fn (mut o OverlayFS) remove(name string) ! {
	if !valid_path(name) {
		return error('fs: remove: invalid path `${name}`')
	}
	if name == '.' {
		return error('fs: remove `.`: operation not permitted')
	}
	if o.upper_has(name) {
		o.upper.remove(name)!
	} else if o.hidden(name) || !o.base_has(name) {
		return error('fs: remove `${name}`: no such file or directory')
	}
	o.state.deleted[name] = true
	for key in o.state.deleted.keys() {
		if key.starts_with(name + '/') {
			o.state.deleted.delete(key)
		}
	}
}

fn (mut o OverlayFS) remove_all(name string) ! {
	if !valid_path(name) {
		return error('fs: remove_all: invalid path `${name}`')
	}
	if name == '.' {
		return error('fs: remove_all `.`: operation not permitted')
	}
	if o.upper_has(name) {
		o.upper.remove_all(name)!
	}
	o.state.deleted[name] = true
	for key in o.state.deleted.keys() {
		if key.starts_with(name + '/') {
			o.state.deleted.delete(key)
		}
	}
}

fn (mut o OverlayFS) rename(old string, new string) ! {
	if !valid_path(old) {
		return error('fs: rename: invalid path `${old}`')
	}
	if !valid_path(new) {
		return error('fs: rename: invalid path `${new}`')
	}
	if old == '.' || new == '.' {
		return error('fs: rename: cannot rename the root directory')
	}
	if old == new {
		return
	}
	if o.hidden(old) && !o.upper_has(old) {
		return error('fs: rename `${old}`: no such file or directory')
	}
	if !o.upper_has(old) {
		if o.base_has(old) {
			o.copy_up(old)!
		} else {
			return error('fs: rename `${old}`: no such file or directory')
		}
	}
	o.ensure_upper_parent(new)!
	o.upper.rename(old, new)!
	o.state.deleted[old] = true
	o.clear_hidden(new)
}
