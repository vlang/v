module amd64

import os
import v.util.vtest.native_fixture

fn test_native_process_exec_preserves_split_and_quoted_argv() ! {
	$if !linux || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'amd64_process_argv_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	child_source := os.join_path(root, 'child.v')
	child := os.join_path(root, 'child with spaces')
	parent_source := os.join_path(root, 'parent.v')
	parent := os.join_path(root, 'parent')
	test_compiler := os.join_path(root, 'compiler')
	os.write_file(child_source, r'module main
import os
fn main() {
    println(os.args.len)
    for index, argument in os.args {
        println("${index} ${argument.len} ${argument.bytes().hex()}")
    }
    if os.args.len == 2 && os.args[1] == "--exit7" { exit(7) }
}
')!
	os.write_file(parent_source, 'module main\nimport os\nfn main() {\n' +
		'arguments := ["${child}", "", "one", "two words", "back\\\\slash", "double\\\"quote", "single\'quote"]\n' + r'
    mut quoted := []string{cap: arguments.len}
    for argument in arguments { quoted << os.quoted_path(argument) }
    split := os.split_args(quoted.join(" ")) or { panic(err) }
    assert split == arguments
    mut expected := "${arguments.len}\n"
    for index, argument in arguments {
        expected += "${index} ${argument.len} ${argument.bytes().hex()}\n"
    }
    direct := os.exec(arguments)
    assert direct.exit_code == 0, direct.output
    assert direct.output == expected
    roundtrip := os.exec(split)
    assert roundtrip.exit_code == 0, roundtrip.output
    assert roundtrip.output == expected
    unsuccessful := os.exec([arguments[0], "--exit7"])
    assert unsuccessful.exit_code == 7, unsuccessful.output
    assert unsuccessful.output.contains("1 7 2d2d6578697437\n")
}
')!
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	child_build := os.exec([compiler, '-gc', 'none', '-nocache', '-cc', 'cc', '-b', 'c', '-o',
		child, child_source])
	assert child_build.exit_code == 0, child_build.output
	assert os.exists(child), child_build.output
	parent_args := [compiler, '-gc', 'none', '-nocache', '-b', 'amd64', '-o', parent, parent_source]
	parent_build := native_fixture.run('amd64', compiler, test_compiler, parent_args)
	assert parent_build.exit_code == 0, parent_build.output
	assert os.exists(parent), parent_build.output
	result := os.exec([parent])
	assert result.exit_code == 0, result.output
}
