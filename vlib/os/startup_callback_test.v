import io.util
import os

fn test_startup_values_survive_init_exit_callbacks() ! {
	work := util.temp_dir(pattern: 'v-os-startup-callback-')!
	defer { os.rmdir_all(work) or {} }
	source := os.join_path(work, 'main.v')
	os.write_file(source, 'import os
fn init() { at_exit(check_args) or { panic(err) } }
fn check_args() { println(os.args[1]) }
fn main() {}
')!
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', source, 'still-live'])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'still-live', result.output
}

fn test_startup_cleanup_checks_with_windows_tcc_and_heap_tracking() {
	source := os.join_path(@VEXEROOT, 'vlib', 'os', 'clearenv_windows_test.c.v')
	result := os.exec([@VEXE, '-os', 'windows', '-cc', 'tcc', '-no-retry-compilation', '-b', 'c',
		'-gc', 'none', '-d', 'track_heap', '-nocache', '-check', source])
	assert result.exit_code == 0, result.output
}
