import os
import time

fn test_ast_watch_multiple_inputs() {
	root := os.join_path(os.vtmp_dir(), 'ast_watch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	tool := os.join_path(root, 'vast' + $if windows { '.exe' } $else { '' })
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vast')])
	assert build.exit_code == 0, build.output
	first := os.join_path(root, 'a.v')
	second := os.join_path(root, 'b.v')
	os.write_file(first, 'fn alpha() {}')!
	os.write_file(second, 'fn beta() {}')!
	mut proc := os.new_process(tool)
	proc.set_args(['ast', '-w', first, second])
	proc.run()
	defer {
		if proc.is_alive() { proc.signal_kill() }
		proc.wait()
		proc.close()
	}
	for name in ['beta', 'updated'] {
		if name == 'updated' {
			time.sleep(1100 * time.millisecond)
			os.write_file(second, 'fn updated() {}')!
		}
		sw := time.new_stopwatch()
		for sw.elapsed() < 10 * time.second {
			content := os.read_file(os.join_path(root, 'b.json')) or { '' }
			if content.contains(name) { break }
			time.sleep(50 * time.millisecond)
		}
		assert os.read_file(os.join_path(root, 'a.json'))!.contains('alpha')
		assert os.read_file(os.join_path(root, 'b.json'))!.contains(name)
	}
}
