// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license that can be found in the LICENSE file.
module main

import os
import os.cmdline
import v.fix
import v.help

const exclude_dirs = ['.git', 'node_modules', 'testdata']

fn main() {
	// The launcher passes `fix` as the first argument, like it does for `v vet`.
	args := if 'fix' in os.args {
		cmdline.options_after(os.args, ['fix'])
	} else {
		os.args[1..]
	}
	if '-help' in args || '--help' in args || '-h' in args {
		help.print_and_exit('fix', exit_code: 0)
	}
	mut paths := cmdline.only_non_options(args)
	vtmp := os.getenv('VTMP')
	if vtmp != '' {
		paths = paths.filter(!it.starts_with(vtmp))
	}
	if paths.len == 0 {
		help.print_and_exit('fix')
	}
	write := '-w' in args
	mut exit_code := 0
	for path in paths {
		if !os.exists(path) {
			eprintln('File/folder ${path} does not exist')
			exit_code = 1
			continue
		}
		if os.is_dir(path) {
			for file in os.walk_ext(path, '.v') {
				if is_excluded(file, path) {
					continue
				}
				if report_file(file, write) != 0 {
					exit_code = 1
				}
			}
		} else if report_file(path, write) != 0 {
			exit_code = 1
		}
	}
	exit(exit_code)
}

fn report_file(path string, write bool) int {
	found := fix.apply_file(path, write) or {
		eprintln('could not fix ${path}: ${err.msg()}')
		return 1
	}
	for item in found {
		println('${item.path}:${item.line}: ${item.message}')
	}
	return 0
}

// is_excluded skips generated and dependency directories below the walk root.
fn is_excluded(path string, root string) bool {
	prefix := root.trim_right(os.path_separator) + os.path_separator
	rel := if path.starts_with(prefix) { path[prefix.len..] } else { path }
	for part in rel.split(os.path_separator) {
		if part in exclude_dirs {
			return true
		}
	}
	return false
}
