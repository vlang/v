module main

import os

const c_infix_bodies = ['value := a + b; println(value.value)', 'a += b; println(a.value)']

fn write_c_infix_method(root string, name string, visibility string) ! {
	os.write_file(os.join_path(root, name, 'counter.c.v'), 'module ${name}
pub struct C.Counter { mut: value int }
pub fn used() {}
${visibility}fn (a C.Counter) + (b C.Counter) C.Counter { return C.Counter{value: a.value + b.value} }
')!
}

fn write_c_infix_cases(root string, imports string, prepare string) ! {
	// Keep a separate import in each file so -W checks both operators independently.
	for i, body in c_infix_bodies {
		os.write_file(os.join_path(root, 'case_${i}.v'), 'module main\nimport provider\n${imports}\nfn check_case_${i}() { ${prepare} mut a := provider.make(); b := provider.make(); ${body} }\n')!
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() { check_case_0(); check_case_1() }\n')!
}

fn test_imported_c_infix_visibility_and_import_usage() {
	root := os.join_path(os.vtmp_dir(), 'v3_c_infix_methods_${os.getpid()}')
	for name in ['provider', 'left', 'right'] { os.mkdir_all(os.join_path(root, name))! }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'c_infix_methods' }\n")!
	os.write_file(os.join_path(root, 'provider', 'counter.c.v'), 'module provider
pub struct C.Counter { mut: value int }
pub fn make() C.Counter { return C.Counter{} }
')!
	write_c_infix_method(root, 'left', 'pub ')!
	write_c_infix_cases(root, 'import left as extension', '')!
	for flags in [['-W'], ['-W', '-no-parallel']] {
		result := os.exec([@VEXE, ...flags, '-check', root])
		assert result.exit_code == 0, result.output
	}
	for i in 0 .. c_infix_bodies.len {
		os.rm(os.join_path(root, 'case_${i}.v'))!
	}
	write_c_infix_method(root, 'left', '')!
	for body in c_infix_bodies {
		os.write_file(os.join_path(root, 'main.v'), 'module main\nimport provider\nimport left as extension\nfn main() { extension.used(); mut a := provider.make(); b := provider.make(); ${body} }\n')!
		for flags in [['-W'], ['-W', '-no-parallel']] {
			result := os.exec([@VEXE, ...flags, '-check', root])
			assert result.exit_code != 0, result.output
		}
	}
	for name in ['left', 'right'] {
		write_c_infix_method(root, name, 'pub ')!
	}
	write_c_infix_cases(root, 'import left\nimport right', 'left.used(); right.used();')!
	result := os.exec([@VEXE, '-check', root])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	for i, body in c_infix_bodies {
		assert diagnostics.any(it.contains('case_${i}.v:')), '${body}: ${result.output}'
	}
}
