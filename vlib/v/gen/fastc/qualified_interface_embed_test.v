module fastc

import os
import v.cmdexec

// An interface may embed an interface of another module (`io.Reader`, as io.fs.File does);
// the embedded methods dispatch through the outer interface.
fn test_fastc_interface_embeds_an_imported_interface() {
	root := os.join_path(os.vtmp_dir(), 'fastc_qualified_interface_embed_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'embed'\n}\n")!
	os.write_file(os.join_path(root, 'main.v'), "module main

import io

pub interface File {
	io.Reader
	size() int
}

struct Bytes {
	data []u8
mut:
	pos int
}

fn (mut b Bytes) read(mut buf []u8) !int {
	if b.pos >= b.data.len {
		return io.Eof{}
	}
	n := copy(mut buf, b.data[b.pos..])
	b.pos += n
	return n
}

fn (b Bytes) size() int {
	return b.data.len
}

fn main() {
	mut file := File(&Bytes{
		data: [u8(72), 105]
	})
	mut buf := []u8{len: 8}
	n := file.read(mut buf) or { 0 }
	println('\${file.size()} \${buf[..n].bytestr()}')
}
")!
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root],
		os.real_path(os.join_path(@DIR, '../../../..')), {
			'VEXE':                   @VEXE
			'VFLAGS':                 ''
			'VOSARGS':                ''
			'V_MACOS_V3_NO_FALLBACK': '1'
		})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '2 Hi', run.output
}
