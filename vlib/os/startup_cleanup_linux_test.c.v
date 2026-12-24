import io.util
import os

fn test_os_startup_cleanup_without_gc() ! {
	gcc := os.find_abs_path_of_executable('gcc') or { return }
	lsan := os.exec([gcc, '-print-file-name=liblsan.so'])
	if lsan.exit_code != 0 || !os.is_file(lsan.output.trim_space()) { return }
	work := util.temp_dir(pattern: 'v-os-startup-cleanup-')!
	defer { os.rmdir_all(work) or {} }
	// LeakSanitizer can fail an internal check before the program starts, as seen in
	// the Ubuntu 20.04 container. Only a runtime that starts can test V.
	control_source := os.join_path(work, 'control.c')
	control := os.join_path(work, 'control')
	os.write_file(control_source, 'int main(void) { return 0; }\n')!
	control_build := os.exec([gcc, '-fsanitize=leak', '-o', control, control_source])
	if control_build.exit_code != 0 || os.exec([control]).exit_code != 0 {
		eprintln('> skipping: LeakSanitizer does not work on this host')
		return
	}
	source := os.join_path(work, 'main.v')
	executable := os.join_path(work, 'probe')
	os.write_file(source, 'import os\nfn main() { if os.args.len == 0 { exit(1) } }\n')!
	// Uncached production builds let GCC drop stores to unused startup constants.
	build := os.exec([@VEXE, '-nocache', '-prod', '-cc', gcc, '-gc', 'none', '-cflags',
		'-fsanitize=leak', '-ldflags', '-fsanitize=leak', '-o', executable, source])
	assert build.exit_code == 0, build.output
	result := os.exec(['/usr/bin/env', 'LSAN_OPTIONS=detect_leaks=1:exitcode=23', executable])
	assert result.exit_code == 0, result.output
}
