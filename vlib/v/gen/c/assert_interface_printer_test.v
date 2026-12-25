module main

import os
import v.cmdexec

const assert_interface_source = 'interface Value {}

struct Boxed {
	n int
}

struct NeverBoxed {
	unboxed_field_marker int
}

fn main() {
	println(NeverBoxed{1}.unboxed_field_marker)
	mut values := []Value{}
	values << 7
	values << Boxed{8}
	assert values[0] is int
	assert values[os.args.len] == values[0]
}
'

// Every type implements an empty interface. An assertion on such a value prints the types that
// the program boxed, and must not carry the printers of all others.
fn test_assertion_prints_only_boxed_types_of_an_empty_interface() ! {
	dir := os.join_path(os.vtmp_dir(), 'assert_interface_printer_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'import os\n\n' + assert_interface_source)!
	c_file := os.join_path(dir, 'main.c')
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-o', c_file, source])
	assert generated.exit_code == 0, generated.output
	c_code := os.read_file(c_file)!
	assert c_code.contains('_iface_str_dynamic_')
	assert !c_code.contains('    unboxed_field_marker: ')

	program := os.join_path(dir, 'main.exe')
	built := cmdexec.run(@VEXE, ['-gc', 'none', '-o', program, source])
	assert built.exit_code == 0, built.output
	failed := os.exec([program])
	assert failed.exit_code != 0
	assert failed.output.contains('Boxed{'), failed.output
	assert failed.output.contains('n: 8'), failed.output
	assert failed.output.contains('right value: values[0] = 7'), failed.output
}
