import os

const skill_vrace_source = '
fn main() {
	$if vrace ? {
		mut value := u64(0)
		mut token := u8(0)
		vrace_reset()
		vrace_write(&value)
		vrace_release(&token)
		vrace_acquire(&token)
		vrace_read(&value)
		assert vrace_report_count() == 0
		assert !vrace_capacity_exceeded()
		vrace_thread_exit()
		println("manual hooks enabled")
	} $else {
		println("manual hooks disabled")
	}
}
'

fn test_vrace_skill_flag_selects_manual_runtime() {
	root := os.join_path(os.vtmp_dir(), 'skill_vrace_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, skill_vrace_source.trim_left('\n')) or { panic(err) }
	enabled_job := spawn os.exec([@VEXE, '-gc', 'none', '-d', 'vrace', '-o',
		os.join_path(root, 'enabled'), 'run', source])
	disabled := os.exec([@VEXE, '-gc', 'none', '-o', os.join_path(root, 'disabled'), 'run', source])
	enabled := enabled_job.wait()
	assert enabled.exit_code == 0, enabled.output
	assert enabled.output.trim_space() == 'manual hooks enabled', enabled.output
	assert disabled.exit_code == 0, disabled.output
	assert disabled.output.trim_space() == 'manual hooks disabled', disabled.output
}
