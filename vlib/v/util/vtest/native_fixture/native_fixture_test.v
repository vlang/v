module native_fixture

import os

fn test_native_fixture_shares_backend_build_with_other_test_files() {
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
	os.write_file(fallback, '#!/bin/sh
if [ "$1" = "failure" ]; then
    echo "compiler error" >&2
    exit 2
fi
printf "fixture %s\\n" "$1"
')!
	os.chmod(fallback, 0o755)!
	os.write_file(compiler, '#!/bin/sh
if [ "$1" = "-gc" ]; then
    printf "%s\\n" "$6" >> ${os.quoted_path(builds)}
    while [ "$1" != "-o" ]; do shift; done
    shift
    cp ${os.quoted_path(fallback)} "$1"
    exit 0
fi
echo "unexpected request to the launcher" >&2
exit 1
')!
	os.chmod(compiler, 0o755)!

	for argument in ['first', 'second'] {
		result := run('arm64', compiler, os.join_path(root, argument), [
			compiler,
			argument,
		])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'fixture ${argument}'
	}
	assert os.read_lines(builds)! == ['arm64']
	failure := run('arm64', compiler, os.join_path(root, 'first'), [compiler, 'failure'])
	assert failure.exit_code == 2
	assert failure.output.trim_space() == 'compiler error'
	amd64 := run('amd64', compiler, os.join_path(root, 'amd64'), [compiler, 'amd64'])
	assert amd64.exit_code == 0, amd64.output
	assert amd64.output.trim_space() == 'fixture amd64'
	assert os.read_lines(builds)! == ['arm64', 'amd64']
}
