module amd64

import os
import v.util.vtest.native_fixture

fn test_native_join_path_trims_and_normalizes_like_os() {
	$if !linux || !amd64 {
		return
	}
	path := os.join_path(os.vtmp_dir(), 'amd64_join_path_${os.getpid()}.v')
	output := path.all_before_last('.')
	test_compiler := output + '_compiler'
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
		os.rm(test_compiler) or {}
	}
	os.write_file(path, "import os
fn main() {
	println('[\${os.join_path('', '')}]')
	println('[\${os.join_path('/tmp/', 'x')}]')
	println('[\${os.join_path('', './b')}]')
	println('[\${os.join_path('a', 'b', 'c/')}]')
	println('[\${os.join_path_single('/tmp/', 'x')}]')
	println('[\${os.join_path_single('a/.', './b')}]')
}
")!
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	compiled := native_fixture.run('amd64', compiler, test_compiler, [compiler, '-gc', 'none',
		'-b', 'amd64', '-o', output, path])
	assert compiled.exit_code == 0, compiled.output
	result := os.exec([output])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().split_into_lines() == ['[]', '[/tmp/x]', '[b]', '[a/b/c/]',
		'[/tmp/x]', '[a/b]']
}
