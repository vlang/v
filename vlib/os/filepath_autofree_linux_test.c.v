import io.util
import os

fn test_filepath_autofree_releases_path_temporaries() ! {
	clang := os.find_abs_path_of_executable('clang') or { return }
	work := util.temp_dir(pattern: 'v-os-filepath-autofree-')!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(work, 'main.v')
	executable := os.join_path(work, 'probe')
	os.write_file(source, 'import os
fn check(path string, expected string) {
	actual := os.abs_path(path)
	assert actual == expected
}
fn main() {
	wd := os.getwd()
	expected := wd + "/tmp/y"
	check("/tmp/x", "/tmp/x")
	check("tmp/y", expected)
}
')!
	// The existing startup argument leak is independent of path normalization.
	suppressions := os.join_path(work, 'lsan.supp')
	os.write_file(suppressions, 'leak:os__startup_arguments\n')!
	build := os.exec([@VEXE, '-autofree', '-gc', 'none', '-cc', clang, '-cflags',
		'-fsanitize=address -g', '-o', executable, source])
	assert build.exit_code == 0, build.output
	result := os.exec(['/usr/bin/env', 'ASAN_OPTIONS=detect_leaks=1',
		'LSAN_OPTIONS=suppressions=${suppressions}:exitcode=23', executable])
	assert result.exit_code == 0, result.output
}
