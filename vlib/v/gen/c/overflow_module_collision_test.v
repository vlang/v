module main

import os
import v.cmdexec

// When a program also declares a module short-named `overflow`, the driver
// forces the full `builtin.overflow` identity and the helper definitions are
// emitted as `builtin__overflow__*`. The call sites must resolve the same
// canonical identity instead of calling a hardcoded `overflow__*` name.
fn test_overflow_helpers_link_with_conflicting_user_module() {
	root := os.join_path(os.vtmp_dir(), 'overflow_collision_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	sources := {
		'main.v':                    "module main\n\nimport local.overflow\n\n@[overflow: 'saturating']\nfn sat_add(x i8, y i8) i8 {\n\treturn x + y\n}\n\nfn main() {\n\ttx := i8(10)\n\tty := i8(20)\n\tprintln(tx + ty)\n\tprintln(sat_add(100, 100))\n\tprintln(overflow.tag())\n}\n"
		'local/overflow/overflow.v': "module overflow\n\npub fn tag() string {\n\treturn 'local'\n}\n"
	}
	for relative, source in sources {
		path := os.join_path(root, relative)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, source) or { panic(err) }
	}
	result := cmdexec.run(@VEXE, ['-check-overflow', 'run', os.join_path(root, 'main.v')])
	assert result.exit_code == 0, result.output
	assert result.output.contains('30'), result.output
	assert result.output.contains('127'), result.output
	assert result.output.contains('local'), result.output
}
