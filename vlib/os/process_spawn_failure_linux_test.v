import os

// A failed fork must leave Process aborted, and no Process API may send a signal to
// pid <= 0: kill(-1, SIGKILL) reaches every process the user may signal. The fixture
// wraps fork to fail and kill to record calls without sending them.
fn test_failed_spawn_aborts_and_never_signals_invalid_pids() {
	$if !linux {
		return
	}
	work := os.join_path(os.vtmp_dir(), 'process_spawn_failure_${os.getpid()}')
	os.mkdir_all(work) or { panic(err) }
	defer {
		os.rmdir_all(work) or {}
	}
	source := os.join_path(@VEXEROOT, 'vlib', 'os', 'testdata', 'process_spawn_failure',
		'main.c.v')
	exe := os.join_path(work, 'process_spawn_failure')
	built := os.exec([@VEXE, '-no-retry-compilation', '-cc', 'cc', '-gc', 'none', '-o', exe, source])
	assert built.exit_code == 0, built.output
	ran := os.exec([exe])
	assert ran.exit_code == 0, ran.output
	assert ran.output.contains('process spawn failure passed'), ran.output
}
