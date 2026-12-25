module vtest

import os

const github_actions_env = 'GITHUB_ACTIONS'
const skip_ownership_env = 'VTEST_SKIP_OWNERSHIP'

fn ownership_and_autofree_fixture() string {
	root := os.join_path(os.vtmp_dir(), 'vtest_ownership_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

// GitHub Actions disables this coverage globally, and a local run opts in
// explicitly, so the two switches must be read as one flag.
fn test_skip_ownership_autofree_tests_reads_both_switches() {
	github := github_actions_env
	skip := skip_ownership_env
	previous_github := os.getenv_opt(github)
	previous_skip := os.getenv_opt(skip)
	defer {
		if value := previous_github {
			os.setenv(github, value, true)
		} else {
			os.unsetenv(github)
		}
		if value := previous_skip {
			os.setenv(skip, value, true)
		} else {
			os.unsetenv(skip)
		}
	}
	os.unsetenv(github)
	os.unsetenv(skip)
	assert !skip_ownership_autofree_tests()
	os.setenv(skip, '1', true)
	assert skip_ownership_autofree_tests()
	os.setenv(skip, '0', true)
	os.setenv(github, 'true', true)
	assert skip_ownership_autofree_tests()
	os.unsetenv(skip)
	assert skip_ownership_autofree_tests()
	// Only `true` marks Actions, and only `1` marks the opt-out.
	os.setenv(github, 'false', true)
	assert !skip_ownership_autofree_tests()
	os.setenv(github, '', true)
	assert !skip_ownership_autofree_tests()
	os.setenv(github, '', true)
	os.setenv(skip, 'yes', true)
	assert !skip_ownership_autofree_tests()
	os.setenv(github, 'true', true)
	assert skip_ownership_autofree_tests()
}

fn test_is_ownership_autofree_test_recognises_paths() {
	root := ownership_and_autofree_fixture()
	defer {
		os.rmdir_all(root) or {}
	}
	ownership_file := os.join_path(root, 'ownership', 'a_test.v')
	autofree_file := os.join_path(root, 'autofree_thing_test.v')
	plain_file := os.join_path(root, 'plain_test.v')
	for path in [ownership_file, autofree_file, plain_file] {
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, '') or { panic(err) }
	}
	assert is_ownership_autofree_test(ownership_file)
	assert is_ownership_autofree_test(autofree_file)
	assert !is_ownership_autofree_test(plain_file)
	// Windows separators and letter case must not hide the marker.
	assert is_ownership_autofree_test(ownership_file.replace('/', '\\'))
	assert is_ownership_autofree_test(ownership_file.to_upper())
	assert is_ownership_autofree_test('ownership/a_test.v')
	assert !is_ownership_autofree_test(os.join_path(root, 'ownership_notes', 'a_test.v'))
	// A path that does not exist is simply not an ownership test.
	assert !is_ownership_autofree_test(os.join_path(root, 'missing_test.v'))
}

fn test_is_ownership_autofree_test_reads_the_vflags_directive() {
	root := ownership_and_autofree_fixture()
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'a_test.v')
	os.write_file(path, '') or { panic(err) }
	assert !is_ownership_autofree_test(path)
	// The flags are read the way the `v` launcher reads them to pick the ownership compiler.
	for vflags in ['-autofree', '-no-parallel -autofree', '-autofree -gc none', '-ownership',
		'--ownership', '-d ownership', '-d ownership -gc none', '-define ownership=on', '-downership'] {
		os.write_file(path, '// vtest vflags: ${vflags}\nfn test_x() {}\n') or { panic(err) }
		assert is_ownership_autofree_test(path), vflags
	}
	for vflags in ['-prod', '-d autofree', '-d ownership_extra', '-autofree_extra', '-gc none',
		'-d', ''] {
		os.write_file(path, '// vtest vflags: ${vflags}\nfn test_x() {}\n') or { panic(err) }
		assert !is_ownership_autofree_test(path), vflags
	}
	// Like the test runner, only a directive at the start of a line counts.
	os.write_file(path, 'fn test_x() {\n\t// vtest vflags: -autofree\n}\n') or { panic(err) }
	assert !is_ownership_autofree_test(path)
}

fn test_is_ownership_autofree_test_reads_the_ownership_directive() {
	root := ownership_and_autofree_fixture()
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'a_test.v')
	for source in ['// vtest ownership\nimport os\n', '// vtest build: !windows\n// vtest ownership\n',
		'// vtest ownership // builds the ownership compiler\n', '// vtest ownership\r\nimport os\r\n',
		'import os\n\nfn test_x() {}\n// vtest ownership\n'] {
		os.write_file(path, source) or { panic(err) }
		assert is_ownership_autofree_test(path), source
	}
	for source in ['// vtest ownership_extra\n', '// vtest ownerships\n', '//vtest ownership\n',
		'fn test_x() {\n\t// vtest ownership\n}\n', "const x = '// vtest ownership'\n"] {
		os.write_file(path, source) or { panic(err) }
		assert !is_ownership_autofree_test(path), source
	}
}

// Since #29365, tests pass compiler flags as `os.exec` array elements. A flag in the
// source, in a string or in an array, is not enough: many tests pass `-ownership` only to
// check how the launcher parses it or that a compiler without ownership support rejects it.
fn test_is_ownership_autofree_test_ignores_flags_outside_the_directives() {
	root := ownership_and_autofree_fixture()
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'a_test.v')
	for source in [
		"fn test_x() {\n\tos.exec([v_bin, '-ownership', '-d', 'ownership', source])\n}\n",
		"fn test_x() {\n\tos.execute('\${vexe} -autofree -o out main.v')\n}\n",
		"fn test_x() {\n\tfor mode in ['-ownership', '-autofree'] {}\n}\n",
		'fn t() {\n\tx := 1 // -gc boehm\n\ty := 2 /* -ownership */\n}\n',
		'// Builds with `v -ownership` and `-d ownership`.\nfn test_x() {}\n',
	] {
		os.write_file(path, source) or { panic(err) }
		assert !is_ownership_autofree_test(path), source
	}
}

// The repository files from the CI report on #29365 that the detector must keep apart.
fn test_is_ownership_autofree_test_classifies_the_repository_tests() {
	vroot := os.real_path(os.join_path(os.dir(@FILE), '..', '..', '..', '..'))
	// They build the ownership compiler, or compile with `-ownership`/`-autofree`, and pass
	// those flags as `os.exec` array elements.
	for rel_path in [
		'vlib/v/compiler_tests/mutable_array_field_index_move_codegen_test.v',
		'vlib/v/compiler_tests/nested_default_clone_codegen_test.v',
		'vlib/v/compiler_tests/owned_array_borrow_storage_codegen_test.v',
		'vlib/v/transform/owned_array_storage_test.v',
	] {
		path := os.join_path(vroot, rel_path)
		assert os.is_file(path), path
		assert is_ownership_autofree_test(path), rel_path
	}
	// They pass the flags as data to argument parsers, check that a compiler without ownership
	// support rejects them, or (modulecache_test) compile with them in one test function out
	// of many. Their files are not ownership tests, and neither is this one.
	for rel_path in ['vlib/v/driver/c_compiler_flags_test.v', 'vlib/v/modulecache/modulecache_test.v',
		'vlib/v/compiler_tests/driver_cli_test.v', 'cmd/v/launcher_test.v',
		'vlib/v/util/vtest/vtest_filters_test.v'] {
		path := os.join_path(vroot, rel_path)
		assert os.is_file(path), path
		assert !is_ownership_autofree_test(path), rel_path
	}
}

fn test_filter_vtest_only_matches_on_the_configured_path() {
	previous := os.getenv_opt('VTEST_ONLY')
	defer {
		if value := previous {
			os.setenv('VTEST_ONLY', value, true)
		} else {
			os.unsetenv('VTEST_ONLY')
		}
	}
	os.unsetenv('VTEST_ONLY')
	// NOTE: with VTEST_ONLY unset every path matches: `''.split(',')` is `['']`,
	// and every string contains the empty pattern.
	assert filter_vtest_only(['a_test.v', 'b_test.v'], basepath: 'x') == ['x/a_test.v', 'x/b_test.v']
	os.setenv('VTEST_ONLY', 'a_', true)
	assert filter_vtest_only(['a_test.v', 'b_test.v'], basepath: 'x') == ['x/a_test.v']
	assert filter_vtest_only(['sub/a_test.v', 'b_test.v'], basepath: 'x') == ['x/sub/a_test.v']
	os.setenv('VTEST_ONLY', 'b_,nope', true)
	assert filter_vtest_only(['a_test.v', 'b_test.v'], basepath: '') == ['b_test.v']
	// The base path is joined before the match, so it takes part in it.
	assert filter_vtest_only(['c_test.v'], basepath: 'x') == []
	os.setenv('VTEST_ONLY', 'x/', true)
	assert filter_vtest_only(['c_test.v'], basepath: 'x') == ['x/c_test.v']
}

fn test_test_import_group_reads_the_imports_of_the_program() {
	for source, expected in {
		'import os\nimport v.types\n\nfn test_a() {}\n':                        'compiler'
		'module main\n\nimport v.gen.c as cgen\nfn test_a() {}\n':              'compiler'
		'// a comment\nimport net.http\nimport v.parser\nfn test_a() {}\n':     'compiler'
		'import net.http { Request }\nfn test_a() {}\n':                        'network'
		'import x.sessions.storage as store\nfn test_a() {}\n':                 'network'
		'#flag -lm\n@[has_globals]\nmodule main\nimport veb\nfn test_a() {}\n': 'network'
		'import os\nimport v.cmdexec\nimport v.tempname\nfn test_a() {}\n':     ''
		'import netlib\nimport v.genx\nfn test_a() {}\n':                       ''
		'import x.sessionsx\nimport v.g\nfn test_a() {}\n':                     ''
		'fn test_a() {}\n':                                                     ''
		'':                                                                     ''
		// A program that the test compiles.
		"import os\nconst program = '\nimport veb\nimport v.types\n'\n":        ''
	} {
		assert test_import_group(source) == expected, source
	}
}

fn test_redis_server_with_a_rewritten_title_on_the_default_port() {
	assert is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server *:6379')
	assert is_default_port_redis_server('12345   ??  Ss     0:01.23 /opt/homebrew/opt/redis/bin/redis-server 127.0.0.1:6379')
	assert is_default_port_redis_server('  321 ?        Ssl    0:00 redis-server ::1:6379')
	assert is_default_port_redis_server('  321 ?        Ssl    0:00 redis-server *:6379 [cluster]')
}

fn test_redis_server_with_a_rewritten_title_on_another_port() {
	// The default port is a prefix of these ports.
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server *:63790')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server 127.0.0.1:63799')
	// A server, that another tool started on a random port.
	assert !is_default_port_redis_server('12345   ??  Ss     0:01.23 /usr/bin/redis-server 127.0.0.1:54321')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server *:26379 [sentinel]')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server *:637')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server unixsocket:/tmp/redis.sock')
}

fn test_redis_server_without_a_rewritten_title() {
	// `set-proc-title no` keeps the original command line, which may not show the port.
	assert is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server /tmp/redis.conf')
	assert is_default_port_redis_server(' 1234 ?        Ssl    0:10 /usr/bin/redis-server /etc/redis/redis.conf')
	assert is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server')
	assert is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server --port 6379 --set-proc-title no')
	assert is_default_port_redis_server(' 1234 ?        Ssl    0:10 /src/redis-server-8.0/src/redis-server /tmp/redis.conf')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server --port 63790 --set-proc-title no')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 redis-server /tmp/redis.conf --port 7000')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 /src/redis-server-8.0/src/redis-server *:7000')
}

fn test_other_processes_are_not_redis_servers() {
	assert !is_default_port_redis_server('')
	assert !is_default_port_redis_server('  PID TTY      STAT   TIME COMMAND')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 mysqld --port 6379')
	assert !is_default_port_redis_server(' 1234 ?        Ssl    0:10 nc -l 127.0.0.1:6379')
}

fn test_session_flags_preserve_literal_arguments() {
	args := ['-cc', r'\\server\build tools\cc.exe', '-cflags', '-DNAME="two words"', "it's", '',
		'trailing\\']
	assert os.split_args(session_flags(args))! == args
	assert os.split_args(session_flags([]string{}))! == []string{}
}

// A renamed job would run the work again, or leave no Windows job to do it.
fn test_the_windows_jobs_that_leave_work_to_the_gcc_job_exist() {
	previous := os.getenv_opt('GITHUB_JOB')
	defer {
		if job := previous {
			os.setenv('GITHUB_JOB', job, true)
		} else {
			os.unsetenv('GITHUB_JOB')
		}
	}
	workflows := os.join_path(@VEXEROOT, '.github', 'workflows')
	for job, repeats in {
		'gcc-windows-self-tests':  false
		'msvc-windows-self-tests': true
		'tcc-windows':             true
	} {
		os.setenv('GITHUB_JOB', job, true)
		assert windows_job_repeats_the_gcc_job() == repeats, job
		workflow := os.join_path(workflows, 'windows_ci_${job.all_before('-')}.yml')
		if os.exists(workflow) {
			assert os.read_file(workflow)!.contains('\n  ${job}:'), job
		}
	}
}
