import os

fn test_failed_assert_drops_local_inside_defer() ! {
	check_failed_assert_defer('')!
	check_failed_assert_defer('defer { assert true }')!
}

fn check_failed_assert_defer(extra_defer string) ! {
	result := run_assert_fixture("fn test_fail() {
	defer {
		if true {
			marker := Marker{'dropped marker'}
		}
	}
	{
		${extra_defer}
		inner := Marker{'dropped inner'}
		assert false
	}
}
")!
	assert result.exit_code == 1, result.output
	assert result.output.contains('fn test_fail'), result.output
	assert result.output.count('dropped marker') == 1, result.output
	assert result.output.split_into_lines().filter(it.starts_with('dropped ')) == [
		'dropped marker',
		'dropped inner',
	], result.output
}

fn test_mixed_defer_cleanup_order() ! {
	result := run_assert_fixture("fn test_mixed() {
	{
		defer {
			if true {
				local_marker := Marker{'block'}
			}
		}
		defer(fn) {
			if true {}
		}
		assert false
		if true {}
	}
}

fn test_reverse() {
	{
		defer(fn) {
			if true {
				fn_marker := Marker{'function'}
			}
		}
		defer {
			if true {
				block_marker := Marker{'ordinary'}
			}
		}
		assert false
		if true {}
	}
}
")!
	assert result.exit_code == 1, result.output
	assert result.output.contains('fn test_mixed'), result.output
	assert result.output.contains('fn test_reverse'), result.output
	lines := result.output.split_into_lines()
	assert lines.count(it == 'block') == 1, result.output
	assert lines.filter(it in ['ordinary', 'function']) == ['ordinary', 'function'], result.output
}

fn test_failed_assert_releases_listener_for_next_test() ! {
	result := run_assert_fixture("fn test_fail_listener() ! {
		mut outer := net.listen_tcp(.ip, '127.0.0.1:0')!
		defer { outer.close() or {} }
		{
			listener := net.listen_tcp_owned(.ip, '127.0.0.1:0')!
			os.write_file(@FILE + '.addr', listener.addr()!.str())!
			assert false
		}
	}

	fn test_rebind() ! {
		addr := os.read_file(@FILE + '.addr')!
		rebound := net.listen_tcp_owned(.ip, addr.clone())!
		assert rebound.addr()!.str() == addr
		eprintln('rebound listener')
	}
", 'import net\nimport os\n')!
	assert result.exit_code == 1, result.output
	assert result.output.contains('fn test_fail_listener'), result.output
	assert result.output.split_into_lines().count(it == 'rebound listener') == 1, result.output
}

fn run_assert_fixture(body string, imports ...string) !os.Result {
	dir := os.join_path(os.vtmp_dir(), 'assert_drop_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'failed_test.v')
	os.write_file(source, "${imports.join('')}struct Marker implements Drop {
	name string
}

fn (mut m Marker) drop() {
	eprintln(m.name)
}

${body}")!
	return os.exec([@VEXE, '-ownership', '-gc', 'none', '-run-only', 'test_*', source])
}
