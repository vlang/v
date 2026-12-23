module driver

import arrays.parallel
import os

// A directory build that collects no V source files at all used to succeed
// silently and produce an empty program: building the wrong directory (for
// example a Rust project, or an empty folder) looked exactly like a good
// build. The compiler now warns, naming the directory, in that case. A
// directory that does hold sources, with or without a v.mod, must not warn.

fn test_directory_build_warns_only_when_sources_are_missing() {
	root := os.join_path(os.vtmp_dir(), 'v_empty_directory_build_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	empty := os.join_path(root, 'empty')
	vmod_only := os.join_path(root, 'vmod_only')
	sourced := os.join_path(root, 'sourced')
	dirs := [empty, vmod_only, sourced]
	for dir in dirs {
		os.mkdir_all(dir)!
	}
	os.write_file(os.join_path(vmod_only, 'v.mod'), "module demo\n\nname: 'demo'\nversion: '0.1.0'\n")!
	// A directory of V sources is a valid build target without a v.mod.
	os.write_file(os.join_path(sourced, 'main.v'), "fn main() {\n\tprintln('hello')\n}\n")!

	results := parallel.amap(dirs, fn (dir string) os.Result {
		out := os.join_path(dir, 'program')
		return os.exec([@VEXE, '-nocache', '-nocolor', '-o', out, dir])
	}, workers: 3)
	for i, result in results {
		dir := dirs[i]
		assert result.exit_code == 0, result.output
		if dir == sourced {
			assert !result.output.contains('no V source files were found'), result.output
		} else {
			assert result.output.contains('warning: no V source files were found in directory'), result.output
			assert result.output.contains(dir), result.output
		}
	}
}

fn test_empty_directory_json_diagnostics() {
	dir := os.join_path(os.vtmp_dir(), 'v_empty_json_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	for strict in [false, true] {
		mut args := [@VEXE, '-nocache', '-check', '-n', '-json-errors']
		if strict {
			args << '-W'
		}
		args << dir
		result := os.exec(args)
		assert result.exit_code == int(strict), result.output
		severity := if strict { 'error' } else { 'warning' }
		line := result.output.trim_space()
		assert line.split_into_lines().len == 1, line
		assert line.starts_with('{"severity":"${severity}","message":"no V source files were found in directory '), line
		assert line.ends_with('for this target"}'), line
	}
}

fn test_empty_directory_with_explicit_file_list_does_not_warn() {
	root := os.join_path(os.vtmp_dir(), 'v_empty_list_${os.getpid()}')
	dir := os.join_path(root, 'empty')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}')!
	result := os.exec([@VEXE, '-nocache', '-check', '-W', '-file-list', source, dir])
	assert result.exit_code == 0, result.output
	assert !result.output.contains('no V source files were found'), result.output
}
