module native_fixture

import os

fn test_native_fixture_shares_fallback_with_other_test_files() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'tsession_native_fixture_${os.getpid()}')
	os.mkdir_all(root)!
	old_vtmp := os.getenv_opt('VTMP')
	os.setenv('VTMP', root, true)
	defer {
		if value := old_vtmp {
			os.setenv('VTMP', value, true)
		} else {
			os.unsetenv('VTMP')
		}
		os.rmdir_all(root) or {}
	}
	compiler := os.join_path(root, 'compiler')
	builds := os.join_path(root, 'builds')
	fallback := os.join_path(root, 'fallback')
	os.write_file(fallback, '#!/bin/sh\nprintf "fallback %s\\n" "$1"\n')!
	os.chmod(fallback, 0o755)!
	os.write_file(compiler, '#!/bin/sh
if [ "$1" = "-gc" ]; then
    echo build >> ${os.quoted_path(builds)}
    while [ "$1" != "-o" ]; do shift; done
    shift
    cp ${os.quoted_path(fallback)} "$1"
    exit 0
fi
case "$1" in
    supported) echo "direct command"; exit 0;;
    failure) echo "other compiler error" >&2; exit 2;;
    legacy) echo "X64 support is not compiled into this executable" >&2; exit 1;;
esac
echo "ARM64 support is not compiled into this executable" >&2
exit 1
')!
	os.chmod(compiler, 0o755)!

	first := run('arm64', compiler, os.join_path(root, 'first'), [
		compiler,
		'supported',
	])
	assert first.exit_code == 0, first.output
	assert first.output.trim_space() == 'direct command'
	failure := run('arm64', compiler, os.join_path(root, 'first'), [
		compiler,
		'failure',
	])
	assert failure.exit_code == 2
	assert failure.output.trim_space() == 'other compiler error'
	assert !os.exists(builds)
	for argument in ['first', 'second'] {
		result := run('arm64', compiler, os.join_path(root, argument), [
			compiler,
			argument,
		])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'fallback ${argument}'
	}
	assert os.read_lines(builds)! == ['build']
	legacy := run('amd64', compiler, os.join_path(root, 'legacy'), [compiler, 'legacy'])
	assert legacy.exit_code == 0, legacy.output
	assert legacy.output.trim_space() == 'fallback legacy'
	assert os.read_lines(builds)! == ['build', 'build']
}
