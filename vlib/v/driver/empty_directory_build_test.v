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
	// The build still fails today, further in; the warning must name the real
	// cause before those errors.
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
