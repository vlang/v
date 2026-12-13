// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

import crypto.rand.internal

// create_temp_file creates a new uniquely named file in `dir` (or in
// `temp_dir()` when `dir` is empty), opens it for reading and writing, and
// returns its path and handle.
//
// The name is drawn from the operating system's cryptographically secure
// random source and the file is created exclusively with mode 0600, so a
// pre-existing file or symbolic link at that path is never followed or
// truncated. The file is not removed automatically: close the handle and
// remove the path when it is no longer needed.
pub fn create_temp_file(dir string) !(string, File) {
	directory := if dir == '' { temp_dir() } else { dir }
	if !is_dir(directory) {
		return error('os.create_temp_file: `${directory}` is not a directory')
	}
	// Node passes the mode directly to fs.openSync. Only Windows CRT needs binary mode.
	mode := $if windows && !js { 'wx+b' } $else { 'wx+' }
	for _ in 0 .. 100 {
		suffix := internal.bytes(16)!.hex()
		path := join_path(directory, 'v_tmp_${suffix}')
		file := open_file(path, mode, 0o600) or {
			if exists(path) {
				// A name collision: draw another name.
				continue
			}
			return error('os.create_temp_file: cannot create a file in `${directory}`: ${err}')
		}
		return path, file
	}
	return error('os.create_temp_file: cannot create a unique file in `${directory}`')
}
