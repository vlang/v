module main

import os

struct CliRun {
	exit_code int
	stdout    string
	stderr    string
}

fn slurp_err(mut p os.Process) string {
	return p.stderr_slurp()
}

fn run_vsh(bin string, args []string, stdin_path string) CliRun {
	mut p := os.new_process(bin)
	p.set_args(args)
	if stdin_path.len > 0 {
		p.set_stdin_path(stdin_path)
	}
	p.set_redirect_stdio()
	defer {
		p.close()
	}
	p.run()
	t := spawn slurp_err(mut p)
	out := p.stdout_slurp()
	err_out := t.wait()
	p.wait()
	return CliRun{
		exit_code: p.code
		stdout:    out
		stderr:    err_out
	}
}

fn suite_work_dir() string {
	return os.join_path(os.vtmp_dir(), 'vsh_cli_suite_${os.getpid()}')
}

fn suite_vsh_bin() string {
	return os.join_path(suite_work_dir(), $if windows { 'vsh_test.exe' } $else { 'vsh_test' })
}

fn testsuite_begin() {
	dir := suite_work_dir()
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	cmd_dir := os.join_path(@VEXEROOT, 'cmd', 'vsh')
	res := os.exec([@VEXE, 'build', '-o', suite_vsh_bin(), cmd_dir])
	assert res.exit_code == 0, res.output
}

fn testsuite_end() {
	os.rmdir_all(suite_work_dir()) or {}
}

fn test_vsh_cli_parse_and_usage_errors() {
	opts_e := parse_cli(['vsh', '--mode=interpret', '--check', '--explain', '--timings', '-d',
		'alpha', '-e', 'println(1)', '--', '--child', 'arg']) or { panic(err) }
	assert opts_e.mode == .interpret
	assert opts_e.check_only && opts_e.explain && opts_e.show_timings
	assert opts_e.user_defines == ['alpha']
	assert opts_e.is_inline && opts_e.inline_source == 'println(1)'
	assert opts_e.script_args == ['--child', 'arg']

	opts_dash := parse_cli(['vsh', '--', '-dash.vsh', '-x', 'y']) or { panic(err) }
	assert opts_dash.script_path == '-dash.vsh'
	assert opts_dash.script_args == ['-x', 'y']

	opts_stdin := parse_cli(['vsh', '-', 's1', 's2']) or { panic(err) }
	assert opts_stdin.is_stdin && opts_stdin.script_args == ['s1', 's2']

	opts_space := parse_cli(['vsh', '--mode', 'compile', '--v-exe', '/tmp/v', '--vroot', '/tmp/vroot',
		'-e', 'println(1)']) or { panic(err) }
	assert opts_space.mode == .compile && opts_space.paired_v_exe == '/tmp/v'
		&& opts_space.vroot == '/tmp/vroot'

	bad_invocations := [
		['vsh'],
		['vsh', '--unknown'],
		['vsh', '-e'],
		['vsh', '-d'],
		['vsh', '-d', ''],
		['vsh', '-d', '--check', '-e', 'println(1)'],
		['vsh', '--mode'],
		['vsh', '--mode', '--check', '-e', 'println(1)'],
		['vsh', '--mode=bogus', '-e', 'println(1)'],
		['vsh', '--mode', 'bogus', '-e', 'println(1)'],
		['vsh', '--v-exe'],
		['vsh', '--v-exe', '--check', '-e', 'println(1)'],
		['vsh', '--v-exe=', '-e', 'println(1)'],
		['vsh', '--vroot'],
		['vsh', '--vroot', '--check', '-e', 'println(1)'],
		['vsh', '--vroot=', '-e', 'println(1)'],
		['vsh', '--version', '--report-fd=9'],
		['vsh', '--help', 'foo.vsh'],
		['vsh', '--'],
	]
	for argv in bad_invocations {
		if _ := parse_cli(argv) {
			assert false, 'expected parse_cli refusal for ${argv}'
		}
	}

	vsh_bin := suite_vsh_bin()
	v1 := run_vsh(vsh_bin, ['--version'], '')
	assert v1.exit_code == 0 && v1.stdout.starts_with('vsh ') && v1.stdout.contains('image=stdlib-'), v1.stdout
	v2 := run_vsh(vsh_bin, ['-V'], '')
	assert v2.exit_code == 0 && v2.stdout == v1.stdout
	h1 := run_vsh(vsh_bin, ['--help'], '')
	assert h1.exit_code == 0 && h1.stdout.contains('usage: vsh')
		&& h1.stdout.contains('--no-stdlib-image'), h1.stdout

	for bad_args in [
		[]string{},
		['--bogus'],
		['-e'],
		['-d'],
		['--mode=nope', '-e', 'println(1)'],
		['--vroot', '--check', '-e', 'println("RAN")'],
		['--v-exe', '--check', '-e', 'println("RAN")'],
		['-d', '--check', '-e', 'println("RAN")'],
		['--version', '--report-fd=9'],
		['--'],
		[os.join_path(suite_work_dir(), 'does_not_exist.vsh')],
		[suite_work_dir()],
	] {
		r := run_vsh(vsh_bin, bad_args, '')
		assert r.exit_code == 2, 'args=${bad_args} got=${r.exit_code} stderr=${r.stderr}'
		assert r.stdout == '', 'bad args must not execute: ${bad_args} stdout=${r.stdout}'
		assert r.stderr.contains('vsh:'), r.stderr
	}
	r_dir := run_vsh(vsh_bin, [suite_work_dir()], '')
	assert r_dir.exit_code == 2 && r_dir.stderr.contains('is a directory'), r_dir.stderr
}

fn test_vsh_cli_entry_forms_interpret_warnings_and_check() {
	tmp := os.join_path(suite_work_dir(), 'exec')
	os.mkdir_all(tmp) or { panic(err) }
	vsh_bin := suite_vsh_bin()
	vroot_flag := '--vroot=${@VEXEROOT}'
	vexe_flag := '--v-exe=${@VEXE}'

	// 1. Script file + args + --explain + --timings (interpreted path).
	marker := os.join_path(tmp, 'ran.txt')
	marker_v := marker.replace('\\', '/')
	f_vsh := os.join_path(tmp, 'hello.vsh')
	os.write_file(f_vsh, "os.write_file('${marker_v}', 'YES')!\nrest := os.args[1..]\nprintln('vsh:' + rest.join(','))\n") or {
		panic(err)
	}
	chk := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--check', '--explain', '--timings', f_vsh,
		'a', 'b'], '')
	assert chk.exit_code == 0, chk.stderr
	assert chk.stdout == ''
	assert chk.stderr.contains('vsh: route=interpret'), chk.stderr
	assert chk.stderr.contains('vsh: timings(us)'), chk.stderr
	assert !os.exists(marker), '--check must not execute script'

	run_f := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--explain', f_vsh, 'a', '-b'], '')
	assert run_f.exit_code == 0, run_f.stderr
	assert run_f.stdout == 'vsh:a,-b\n', run_f.stdout
	assert run_f.stderr.contains('vsh: route=interpret'), run_f.stderr
	assert os.exists(marker)

	// 2. Leading-dash filename via `--`.
	dash_vsh := os.join_path(tmp, '-dash.vsh')
	os.write_file(dash_vsh, "rest := os.args[1..]\nprintln('dash:' + rest.join(':'))\n") or {
		panic(err)
	}
	run_dash := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--', dash_vsh, 'x', 'y'], '')
	assert run_dash.exit_code == 0, run_dash.stderr
	assert run_dash.stdout == 'dash:x:y\n', run_dash.stdout

	// 3. Extensionless shebang script and standard .v file.
	ext_script := os.join_path(tmp, 'mytool')
	os.write_file(ext_script, "#!/usr/bin/env vsh\nrest := os.args[1..]\nprintln('ext:' + rest.join('|'))\n") or {
		panic(err)
	}
	run_ext := run_vsh(vsh_bin, [vroot_flag, vexe_flag, ext_script, 'p', 'q'], '')
	assert run_ext.exit_code == 0, run_ext.stderr
	assert run_ext.stdout == 'ext:p|q\n', run_ext.stdout

	dot_v := os.join_path(tmp, 'prog.v')
	os.write_file(dot_v, "import os\n\nfn main() {\n\trest := os.args[1..]\n\tprintln('dotv:' + rest.join('+'))\n}\n") or {
		panic(err)
	}
	run_v := run_vsh(vsh_bin, [vroot_flag, vexe_flag, dot_v, '1', '2'], '')
	assert run_v.exit_code == 0, run_v.stderr
	assert run_v.stdout == 'dotv:1+2\n', run_v.stdout

	// 4. Inline `-e` with `--` args and stdin `-` with args.
	run_inline := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '-e',
		"rest := os.args[1..]\nprintln('e:' + rest.join('/'))", '--', '--flag', 'val'], '')
	assert run_inline.exit_code == 0, run_inline.stderr
	assert run_inline.stdout == 'e:--flag/val\n', run_inline.stdout

	// --no-stdlib-image bypasses embedded stdlib image with identical output and image=0 timing.
	run_no_img := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--no-stdlib-image', '--timings', '-e',
		"rest := os.args[1..]\nprintln('e:' + rest.join('/'))", '--', '--flag', 'val'], '')
	assert run_no_img.exit_code == 0, run_no_img.stderr
	assert run_no_img.stdout == 'e:--flag/val\n', run_no_img.stdout
	assert run_no_img.stderr.contains('image=0 '), run_no_img.stderr

	stdin_file := os.join_path(tmp, 'stdin_src.txt')
	os.write_file(stdin_file, "rest := os.args[1..]\nprintln('stdin:' + rest.join(','))\n") or {
		panic(err)
	}
	run_stdin := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '-', 's1', 's2'], stdin_file)
	assert run_stdin.exit_code == 0, run_stdin.stderr
	assert run_stdin.stdout == 'stdin:s1,s2\n', run_stdin.stdout

	// 5. Process substitution / FIFO non-regular source path on POSIX shells (eval + compile).
	$if !windows {
		if os.is_executable('/bin/bash') {
			r_fifo_eval := run_vsh('/bin/bash', ['-c',
				'"$1" "$2" "$3" <(printf \'%s\\n\' \'println("fifo:" + os.args[1..].join(","))\') x y',
				'_', vsh_bin, vroot_flag, vexe_flag], '')
			assert r_fifo_eval.exit_code == 0, r_fifo_eval.stderr
			assert r_fifo_eval.stdout == 'fifo:x,y\n', r_fifo_eval.stdout

			r_fifo_cmp := run_vsh('/bin/bash', ['-c',
				'"$1" "$2" "$3" --mode compile <(printf \'%s\\n\' \'println("fifo-c:" + os.args[1..].join(","))\') p q',
				'_', vsh_bin, vroot_flag, vexe_flag], '')
			assert r_fifo_cmp.exit_code == 0, r_fifo_cmp.stderr
			assert r_fifo_cmp.stdout == 'fifo-c:p,q\n', r_fifo_cmp.stdout

			// /dev/stdin redirected from a regular file must compile the redirected content, not empty stdin.
			dev_stdin_src := os.join_path(tmp, 'dev_stdin_case.vsh')
			os.write_file(dev_stdin_src, "println('from-dev-stdin')\n") or { panic(err) }
			r_dev_stdin := run_vsh('/bin/bash', ['-c', '"$1" "$2" "$3" --mode=compile /dev/stdin < "$4"',
				'_', vsh_bin, vroot_flag, vexe_flag, dev_stdin_src], '')
			assert r_dev_stdin.exit_code == 0, r_dev_stdin.stderr
			assert r_dev_stdin.stdout == 'from-dev-stdin\n', r_dev_stdin.stdout

			// Regular file spelled via /dev/../<abs> keeps its real script directory (adjacent module -> exit 5, not 3).
			adj_root := os.join_path(tmp, 'adj_mod_case')
			os.mkdir_all(os.join_path(adj_root, 'localhelper')) or { panic(err) }
			os.write_file(os.join_path(adj_root, 'v.mod'), "Module {\n\tname: 'adj'\n}\n") or {
				panic(err)
			}
			os.write_file(os.join_path(adj_root, 'localhelper', 'helper.v'), "module localhelper\n\npub fn msg() string {\n\treturn 'hi'\n}\n") or {
				panic(err)
			}
			adj_entry := os.join_path(adj_root, 'entry.vsh')
			os.write_file(adj_entry, 'import localhelper\nprintln(localhelper.msg())\n') or {
				panic(err)
			}
			dev_dotdot := '/dev/..${adj_entry}'
			if os.exists(dev_dotdot) {
				r_dotdot := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--mode=interpret', dev_dotdot],
					'')
				assert r_dotdot.exit_code == 5, 'expected exit 5 via /dev/.. path, got ${r_dotdot.exit_code} stderr=${r_dotdot.stderr}'
				assert r_dotdot.stderr.contains('fallback reason: unadapted_module'), r_dotdot.stderr
			}
		}
		if os.is_executable('/usr/bin/python3') {
			// Non-blocking stdin pipe read error (EAGAIN) on `vsh -` must fail with exit 2 (no panic, no prefix run) on macOS and Linux.
			r_nb := run_vsh('/usr/bin/python3', ['-c',
				'import os, fcntl, subprocess, sys; r, w = os.pipe(); fcntl.fcntl(r, fcntl.F_SETFL, fcntl.fcntl(r, fcntl.F_GETFL) | os.O_NONBLOCK); os.write(w, b"println(\\"PREFIX_RAN\\")\\n"); p = subprocess.run([sys.argv[1], sys.argv[2], "--mode=interpret", "-"], stdin=r, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=10); sys.stdout.buffer.write(p.stdout); sys.stderr.buffer.write(p.stderr); sys.exit(p.returncode)',
				vsh_bin, vroot_flag], '')
			assert r_nb.exit_code == 2, 'expected exit 2 on non-EOF stdin error, got ${r_nb.exit_code} stderr=${r_nb.stderr}'
			assert !r_nb.stdout.contains('PREFIX_RAN'), r_nb.stdout
			assert !r_nb.stderr.contains('V panic:'), r_nb.stderr
		}
	}

	// 6. Checker warnings forwarded to stderr on interpreted (--check and run) and compiled --check.
	warn_v := os.join_path(tmp, 'warn.v')
	os.write_file(warn_v, "fn may_fail() !int {\n\treturn 42\n}\n\nfn main() {\n\tmay_fail()\n\tprintln('warn_ran')\n}\n") or {
		panic(err)
	}
	warn_chk := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--check', warn_v], '')
	assert warn_chk.exit_code == 0, warn_chk.stderr
	assert warn_chk.stderr.contains('warning:'), warn_chk.stderr
	warn_run := run_vsh(vsh_bin, [vroot_flag, vexe_flag, warn_v], '')
	assert warn_run.exit_code == 0, warn_run.stderr
	assert warn_run.stdout == 'warn_ran\n', warn_run.stdout
	assert warn_run.stderr.contains('warning:'), warn_run.stderr
	warn_cmp_chk := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--mode=compile', '--check', warn_v],
		'')
	assert warn_cmp_chk.exit_code == 0, warn_cmp_chk.stderr
	assert warn_cmp_chk.stderr.contains('warning:'), warn_cmp_chk.stderr
}

fn test_vsh_cli_exit_codes_and_fallback_modes() {
	tmp := os.join_path(suite_work_dir(), 'codes')
	os.mkdir_all(tmp) or { panic(err) }
	vsh_bin := suite_vsh_bin()
	vroot_flag := '--vroot=${@VEXEROOT}'
	vexe_flag := '--v-exe=${@VEXE}'

	// exit(n) propagates exact n; panic exits 1 with message on stderr.
	r_exit := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '-e', 'exit(17)'], '')
	assert r_exit.exit_code == 17, '${r_exit.exit_code}'

	r_panic := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '-e', "panic('kaboom')"], '')
	assert r_panic.exit_code == 1, '${r_panic.exit_code}'
	assert r_panic.stderr.contains('kaboom'), r_panic.stderr

	// InvalidProgram (syntax/type error) exits 3.
	r_inv := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '-e', "x := 1 + 'bad'\nprintln(x)"], '')
	assert r_inv.exit_code == 3, '${r_inv.exit_code} stderr=${r_inv.stderr}'
	assert r_inv.stderr.contains('error:'), r_inv.stderr

	// --mode=interpret on CompileRequired refuses with exit 5 and structured reasons (never compiles).
	marker := os.join_path(tmp, 'no_run.txt')
	marker_v := marker.replace('\\', '/')
	fb_vsh := os.join_path(tmp, 'needs_compile.vsh')
	os.write_file(fb_vsh, "import math\nwrite_file('${marker_v}', 'RAN')!\nrest := os.args[1..]\nprintln('fb:' + int(math.floor(3.9)).str() + ':' + rest.join(','))\n") or {
		panic(err)
	}
	r_refuse := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--mode=interpret', fb_vsh, 'a'], '')
	assert r_refuse.exit_code == 5, '${r_refuse.exit_code} stderr=${r_refuse.stderr}'
	assert r_refuse.stderr.contains('fallback reason: unadapted_module'), r_refuse.stderr
	assert !os.exists(marker), '--mode=interpret must not compile or run'

	r_refuse_chk := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--mode=interpret', '--check', fb_vsh],
		'')
	assert r_refuse_chk.exit_code == 5, '${r_refuse_chk.exit_code} stderr=${r_refuse_chk.stderr}'
	assert r_refuse_chk.stderr.contains('fallback reason: unadapted_module'), r_refuse_chk.stderr
	assert !os.exists(marker), '--mode=interpret --check must not compile or run'

	explained := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--mode=interpret', '--explain', fb_vsh], '')
	assert explained.exit_code == 5
	assert explained.stderr.contains('vsh: route=refused')
	assert !explained.stderr.contains('route=compile')
	assert explained.stderr.contains('fallback reason: unadapted_module')
	assert !os.exists(marker)

	// Compiled fallback route propagates exact script exit(n).
	r_fb_exit := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '-e',
		'import math\nprintln(int(math.floor(9.4)))\nexit(9)'], '')
	assert r_fb_exit.exit_code == 9, '${r_fb_exit.exit_code} stderr=${r_fb_exit.stderr}'
	assert r_fb_exit.stdout == '9\n', r_fb_exit.stdout

	// --mode=auto falls back cleanly, propagates args identically, and --explain shows route=compile.
	r_auto := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--explain', fb_vsh, 'a', 'b'], '')
	assert r_auto.exit_code == 0, r_auto.stderr
	assert r_auto.stdout == 'fb:3:a,b\n', r_auto.stdout
	assert r_auto.stderr.contains('vsh: route=compile'), r_auto.stderr
	assert r_auto.stderr.contains('unadapted_module'), r_auto.stderr

	// --mode=compile with -d define and --check.
	r_def := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--mode=compile', '-d', 'cli_def', '-e',
		"\$if cli_def { println('DEF=OK:' + os.args[1..].join(':')) } \$else { println('DEF=NO') }",
		'--', 'k1', 'k2'], '')
	assert r_def.exit_code == 0, r_def.stderr
	assert r_def.stdout == 'DEF=OK:k1:k2\n', r_def.stdout

	r_fb_chk := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--check', fb_vsh], '')
	assert r_fb_chk.exit_code == 0, r_fb_chk.stderr

	// --check on a CompileRequired script with a type error exits 3.
	r_fb_chk_bad := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--mode=compile', '--check', '-e',
		"x := 1 + 'nope'\nprintln(x)"], '')
	assert r_fb_chk_bad.exit_code == 3, '${r_fb_chk_bad.exit_code} stderr=${r_fb_chk_bad.stderr}'

	// Compile error in --mode=compile exits 4; missing --v-exe exits 4.
	r_fb_err := run_vsh(vsh_bin, [vroot_flag, vexe_flag, '--mode=compile', '-e',
		"x := 1 + 'nope'\nprintln(x)"], '')
	assert r_fb_err.exit_code == 4, '${r_fb_err.exit_code} stderr=${r_fb_err.stderr}'

	r_no_v := run_vsh(vsh_bin, [vroot_flag, '--v-exe=${os.join_path(tmp, 'missing_v')}',
		'--mode=compile', '-e', 'println(1)'], '')
	assert r_no_v.exit_code == 4, '${r_no_v.exit_code} stderr=${r_no_v.stderr}'

	// Silent or abnormal (rc != 1) paired executable in --check maps to exit 4 (infrastructure), not 3.
	$if !windows {
		if os.is_executable('/usr/bin/false') {
			r_silent_chk := run_vsh(vsh_bin, [vroot_flag, '--v-exe=/usr/bin/false', '--mode=compile',
				'--check', '-e', 'println(1)'], '')
			assert r_silent_chk.exit_code == 4, '${r_silent_chk.exit_code} stderr=${r_silent_chk.stderr}'
		}
		broken_v := os.join_path(tmp, 'broken_v_69')
		os.write_file(broken_v, '#!/bin/sh\necho "compiler unavailable" >&2\nexit 69\n') or {
			panic(err)
		}
		os.chmod(broken_v, 0o755) or { panic(err) }
		r_69 := run_vsh(vsh_bin, [vroot_flag, '--v-exe=${broken_v}', '--mode=compile', '--check',
			'-e', 'println(1)'], '')
		assert r_69.exit_code == 4, '${r_69.exit_code} stderr=${r_69.stderr}'
		assert r_69.stderr.contains('compiler unavailable'), r_69.stderr
	}
}
