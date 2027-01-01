module main

import os

// A guest can import the `wasm` builder module. Its functions are lowered too,
// so none of them may need a runtime symbol that the WASM backend lacks.
fn test_guest_importing_the_wasm_module_compiles() ! {
	dir := os.join_path(os.vtmp_dir(), 'wasm_import_wasm_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'guest.v')
	os.write_file(source, "import wasm as _

@[export: 'identity']
pub fn identity(n int) int {
	return n
}

fn main() {}
")!
	output := os.join_path(dir, 'guest.wasm')
	result := os.exec([@VEXE, '-b', 'wasm', '-o', output, source])
	assert result.exit_code == 0, result.output
	module_bytes := os.read_bytes(output)!
	assert module_bytes[..4] == [u8(0x00), 0x61, 0x73, 0x6d]
}
