import os
import v.tempname

fn test_each_module_resolves_a_bare_import_to_its_own_child() ! {
	directory := os.join_path(os.vtmp_dir(), 'nested_imports_${tempname.unique_token()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	os.write_file(os.join_path(directory, 'v.mod'), "Module { name: 'probe' }")!
	for name, value in {
		'west': 11
		'east': 21
	} {
		parent := os.join_path(directory, name)
		child := os.join_path(parent, 'leaf')
		os.mkdir_all(child)!
		os.write_file(os.join_path(parent, '${name}.v'), 'module ${name}\nimport leaf\npub fn tag() int { return leaf.tag() }\n')!
		os.write_file(os.join_path(child, 'leaf.v'), 'module leaf\npub fn tag() int { return ${value} }\n')!
	}
	main_path := os.join_path(directory, 'main.v')
	for imports in ['import west\nimport east', 'import east\nimport west'] {
		os.write_file(main_path, '${imports}\nfn main() { println(west.tag()); println(east.tag()) }\n')!
		result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', main_path])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '11\n21'
	}
	os.write_file(main_path, 'import east.leaf as east_leaf\nimport west\nimport east\nfn main() { println(west.tag()); println(east.tag()); println(east_leaf.tag()) }\n')!
	for _ in 0 .. 2 {
		result := os.exec([@VEXE, '-gc', 'none', 'run', main_path])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '11\n21\n21'
	}
}
