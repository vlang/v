module main

import os
import time

// vast_test covers argument handling and `--check` behavior of `v ast`,
// including re-checking on changes in `-w` and `-c` watch modes.

fn test_absolute_path_keeps_absolute_input() {
	assert absolute_path(os.join_path(os.vtmp_dir(), 'demo.v')) == os.join_path(os.vtmp_dir(),
		'demo.v')
}

fn test_absolute_path_resolves_a_relative_input_against_the_cwd() {
	assert absolute_path('vast.v').starts_with(os.getwd())
	assert absolute_path('vast.v') == os.join_path(os.getwd(), 'vast.v')
}

fn test_absolute_path_handles_nested_relative_input() {
	assert absolute_path('vast/test/demo.v') == os.join_path(os.getwd(), 'vast', 'test', 'demo.v')
}

// NOTE: the `./` branch strips the prefix and rejoins with `os.getwd()`, which
// makes `./x` and `x` indistinguishable. Both resolve identically.
fn test_absolute_path_treats_dot_slash_as_a_plain_relative_path() {
	assert absolute_path('./vast.v') == absolute_path('vast.v')
	assert absolute_path('./vast.v') == os.join_path(os.getwd(), 'vast.v')
}

fn test_absolute_path_does_not_require_the_file_to_exist() {
	missing := absolute_path('vast_missing_${os.getpid()}.v')
	assert missing == os.join_path(os.getwd(), 'vast_missing_${os.getpid()}.v')
	assert !os.exists(missing)
}

fn build_vast_tool(root string) string {
	tool := os.join_path(root, 'vast' + $if windows { '.exe' } $else { '' })
	build := os.exec([@VEXE, '-o', tool, os.dir(@FILE)])
	assert build.exit_code == 0, build.output
	return tool
}

fn start_vast(tool string, args []string) &os.Process {
	mut env := os.environ()
	env['VEXE'] = @VEXE
	mut proc := os.new_process(tool)
	proc.set_args(args)
	proc.set_environment(env)
	proc.set_redirect_stdio()
	proc.run()
	return proc
}

fn wait_for_content(path string, needle string) bool {
	sw := time.new_stopwatch()
	for sw.elapsed() < 15 * time.second {
		content := os.read_file(path) or { '' }
		if content.contains(needle) {
			return true
		}
		time.sleep(50 * time.millisecond)
	}
	return false
}

fn wait_for_stderr(mut proc os.Process, needle string) string {
	sw := time.new_stopwatch()
	mut buf := ''
	for sw.elapsed() < 15 * time.second {
		chunk := proc.stderr_read()
		if chunk != '' {
			buf += chunk
			if buf.contains(needle) {
				return buf
			}
		}
		if !proc.is_alive() {
			buf += proc.stderr_slurp()
			return buf
		}
		time.sleep(50 * time.millisecond)
	}
	return buf
}

fn write_with_new_mtime(path string, content string) ! {
	before := os.file_last_mod_unix(path)
	for time.now().unix() <= before {
		time.sleep(50 * time.millisecond)
	}
	os.write_file(path, content)!
	for os.file_last_mod_unix(path) == before {
		time.sleep(50 * time.millisecond)
		os.write_file(path, content)!
	}
}

fn assert_watch_check_cycle(tool string, root string, flag string) ! {
	broken_src := "fn broken() {\n\tx := 1 + 'bad'\n\tprintln(x)\n}\nfn main() { broken() }\n"
	dir := os.join_path(root, flag[1..])
	os.mkdir_all(dir)!
	src := os.join_path(dir, 'demo.v')
	json_file := os.join_path(dir, 'demo.json')
	c_file := os.join_path(dir, 'demo.c')
	os.write_file(src, 'fn alpha() {}\nfn main() { alpha() }\n')!
	mut proc := start_vast(tool, ['ast', flag, '--check', src])
	defer {
		if proc.is_alive() {
			proc.signal_kill()
			proc.wait()
		}
		proc.close()
	}
	assert wait_for_content(json_file, 'alpha'), '${flag}: initial JSON missing alpha'
	if flag == '-c' {
		assert wait_for_content(c_file, 'alpha'), '${flag}: initial C file missing alpha'
	}
	write_with_new_mtime(src, broken_src)!
	stderr := wait_for_stderr(mut proc, 'cannot concatenate')
	assert stderr.contains('cannot concatenate'), '${flag}: expected check error on stderr, got: ${stderr}'
	assert proc.is_alive(), '${flag}: watcher exited on type error after edit'
	json_after_err := os.read_file(json_file)!
	assert json_after_err.contains('alpha'), '${flag}: JSON lost last valid AST on check error'
	assert !json_after_err.contains('broken'), '${flag}: JSON was overwritten on check error'
	if flag == '-c' {
		c_after_err := os.read_file(c_file)!
		assert c_after_err.contains('alpha'), '${flag}: C file lost last valid output on check error'
		assert !c_after_err.contains('broken'), '${flag}: C file was overwritten on check error'
	}
	write_with_new_mtime(src, 'fn fixed() {}\nfn main() { fixed() }\n')!
	assert wait_for_content(json_file, 'fixed'), '${flag}: JSON did not update after fix'
	if flag == '-c' {
		assert wait_for_content(c_file, 'fixed'), '${flag}: C file did not update after fix'
	}
}

fn test_watch_check_rechecks_on_every_change() {
	root := os.join_path(os.vtmp_dir(), 'vast_watch_check_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	tool := build_vast_tool(root)
	assert_watch_check_cycle(tool, root, '-w')!
	assert_watch_check_cycle(tool, root, '-c')!
}

fn test_watch_check_initially_broken_stays_alive() {
	root := os.join_path(os.vtmp_dir(), 'vast_watch_init_broken_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	tool := build_vast_tool(root)
	src := os.join_path(root, 'demo.v')
	json_file := os.join_path(root, 'demo.json')
	os.write_file(src, "fn broken() {\n\tx := 1 + 'bad'\n\tprintln(x)\n}\nfn main() { broken() }\n")!
	mut proc := start_vast(tool, ['ast', '-w', '--check', src])
	defer {
		if proc.is_alive() {
			proc.signal_kill()
			proc.wait()
		}
		proc.close()
	}
	stderr := wait_for_stderr(mut proc, 'cannot concatenate')
	assert stderr.contains('cannot concatenate'), 'expected initial check error on stderr, got: ${stderr}'
	assert proc.is_alive(), 'watcher exited on initial check error'
	assert !os.exists(json_file), 'JSON should not be created when initial check fails'
	write_with_new_mtime(src, 'fn fixed() {}\nfn main() { fixed() }\n')!
	assert wait_for_content(json_file, 'fixed'), 'JSON was not created after fixing initial error'
}

fn test_check_non_watch_exits_nonzero() {
	root := os.join_path(os.vtmp_dir(), 'vast_check_non_watch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	tool := build_vast_tool(root)
	src := os.join_path(root, 'demo.v')
	json_file := os.join_path(root, 'demo.json')
	os.write_file(src, "fn broken() {\n\tx := 1 + 'bad'\n\tprintln(x)\n}\nfn main() { broken() }\n")!
	mut proc := start_vast(tool, ['ast', '--check', src])
	defer {
		if proc.is_alive() {
			proc.signal_kill()
			proc.wait()
		}
		proc.close()
	}
	sw := time.new_stopwatch()
	for proc.is_alive() && sw.elapsed() < 15 * time.second {
		time.sleep(50 * time.millisecond)
	}
	assert !proc.is_alive(), 'non-watch --check did not exit within 15s'
	proc.wait()
	stderr := proc.stderr_slurp()
	assert proc.code != 0, 'expected non-zero exit code when --check fails outside watch mode'
	assert !os.exists(json_file), 'JSON should not be created when --check fails'
	assert stderr.contains('cannot concatenate'), stderr
}
