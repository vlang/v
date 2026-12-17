module main

import os
import v.cmdexec

fn test_arm64_const_struct_update_copies_base_and_overrides_fields() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_struct_update_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.v')
		os.write_file(source, "struct Config {
	name string
	width int
	height int
}

const defaults = Config{
	name: 'original'
	width: 70
	height: 20
}

const config = Config{
	...defaults
	name: 'updated'
	height: 30
}

fn main() {
	assert config.name == 'updated'
	assert config.width == 70
	assert config.height == 30
	assert defaults.name == 'original'
	assert defaults.height == 20
	println('ok')
}
")!
		result := cmdexec.run(@VEXE, ['-silent', '-b', 'arm64', 'run', source])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'ok', result.output
	}
}
