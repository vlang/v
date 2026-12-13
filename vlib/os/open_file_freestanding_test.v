import os

// `-freestanding` sets `freestanding` without `syscalls`. On macOS `-syscalls` sets `syscalls`
// without `freestanding`. Each build must open, write and read a file, and reopen must report
// that it is not implemented, which shows it took its freestanding branch.
fn test_open_file_and_reopen_in_freestanding_and_syscalls_builds() ! {
	$if !((linux && (amd64 || arm64)) || macos) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'open_file_freestanding_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(@VEXEROOT, 'vlib/os/testdata/freestanding_open_file/open_reopen.v')
	for flag in ['-freestanding', '-syscalls'] {
		binary := os.join_path(root, 'open_reopen${flag}')
		built := os.exec([@VEXE, '-no-retry-compilation', '-cc', 'cc', flag, '-o', binary, source])
		assert built.exit_code == 0, '${flag}: ${built.output}'
		ran := os.exec([binary, os.join_path(root, 'data${flag}.txt')])
		assert ran.exit_code == 0, '${flag}: ${ran.output}'
		assert ran.output.contains('open=ok'), '${flag}: ${ran.output}'
		assert ran.output.contains('read=hello-fs'), '${flag}: ${ran.output}'
		assert ran.output.contains('reopen=err:File.reopen() is not implemented in freestanding builds'), '${flag}: ${ran.output}'
	}
}
