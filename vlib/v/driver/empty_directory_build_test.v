module driver

import os

// A directory build that collects no V source files at all used to succeed
// silently and produce an empty program: building the wrong directory (for
// example a Rust project, or an empty folder) looked exactly like a good
// build. The compiler now warns, naming the directory, in that case. A
// directory that does hold sources, with or without a v.mod, must not warn.

fn test_build_of_empty_directory_warns_about_missing_sources() {
	dir := os.join_path(os.vtmp_dir(), 'v3_empty_directory_build_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	out := os.join_path(dir, 'empty_program')
	result := os.exec([@VEXE, '-nocache', '-nocolor', '-o', out, dir])
	assert result.exit_code == 0, result.output
	assert result.output.contains('warning: no V source files were found in directory'), result.output
	assert result.output.contains(dir), result.output
}

fn test_build_of_vmod_only_directory_warns_about_missing_sources() {
	dir := os.join_path(os.vtmp_dir(), 'v3_vmod_only_build_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'v.mod'), "module demo\n\nname: 'demo'\nversion: '0.1.0'\n")!
	out := os.join_path(dir, 'empty_program')
	result := os.exec([@VEXE, '-nocache', '-nocolor', '-o', out, dir])
	assert result.exit_code == 0, result.output
	assert result.output.contains('warning: no V source files were found in directory'), result.output
	assert result.output.contains(dir), result.output
}

fn test_build_of_directory_with_sources_does_not_warn() {
	dir := os.join_path(os.vtmp_dir(), 'v3_sourced_directory_build_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	// No v.mod on purpose: a directory of .v files is a legitimate build
	// target (single directory programs and examples rely on it).
	os.write_file(os.join_path(dir, 'main.v'), "fn main() {\n\tprintln('hello')\n}\n")!
	out := os.join_path(dir, 'program')
	result := os.exec([@VEXE, '-nocache', '-nocolor', '-o', out, dir])
	assert result.exit_code == 0, result.output
	assert !result.output.contains('no V source files were found'), result.output
}

fn test_empty_directory_json_diagnostics() {
	dir := os.join_path(os.vtmp_dir(), 'v3_empty_json_${os.getpid()}')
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
	root := os.join_path(os.vtmp_dir(), 'v3_empty_list_${os.getpid()}')
	dir := os.join_path(root, 'empty')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}')!
	result := os.exec([@VEXE, '-nocache', '-check', '-W', '-file-list', source, dir])
	assert result.exit_code == 0, result.output
	assert !result.output.contains('no V source files were found'), result.output
}
