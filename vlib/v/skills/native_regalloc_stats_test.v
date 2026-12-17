// vtest build: (macos && arm64) || (linux && amd64)

module main

import os
import v.util.vtest.native_fixture

fn test_native_regalloc_stats() {
	root := os.join_path(os.vtmp_dir(), 'regalloc_stats_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, 'fn main() { println(42) }')!
	backend := $if arm64 { 'arm64' } $else { 'amd64' }
	for flags in [[]string{}, ['-v', '-prod']] {
		result := native_fixture.run(backend, @VEXE, os.join_path(root, 'compiler'), [
			@VEXE,
			'-gc',
			'none',
			'-nocache',
			'-b',
			backend,
			'-show-regalloc-stats',
			...flags,
			'-o',
			os.join_path(root, 'app'),
			src,
		])
		assert result.exit_code == 0, result.output
		rows := result.output.split_into_lines().filter(it.starts_with('${backend} regalloc '))
		assert rows.len > 0, result.output
		$if arm64 {
			assert rows.last().starts_with('arm64 regalloc total intervals=')
			assert (rows.len > 1) == ('-v' in flags)
		} $else {
			assert rows.len == 1
			assert rows[0].starts_with('amd64 regalloc functions=')
			assert rows[0].contains(' candidates=0 ') == ('-prod' !in flags)
		}
	}
}
