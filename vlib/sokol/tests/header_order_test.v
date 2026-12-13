module main

import os

fn test_sokol_module_headers_follow_their_dependencies() {
	test_dir := os.join_path(os.vtmp_dir(), 'sokol_header_order_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	sources := [
		'import sokol.sgl\nfn main() { sgl.shutdown() }',
		'import sokol.gfx\nimport sokol.sgl\nfn main() { sgl.shutdown()\ngfx.shutdown() }',
		'import sokol.sfons\nfn main() { println(sfons.rgba(1, 2, 3, 4)) }',
		'import sokol.sapp\nimport sokol.sfons\nfn main() { println(sapp.isvalid())\nprintln(sfons.rgba(1, 2, 3, 4)) }',
		'import sokol.gfx\nfn main() { gfx.shutdown() }',
	]
	for i, source in sources {
		v_file := os.join_path(test_dir, 'main_${i}.v')
		c_file := os.join_path(test_dir, 'main_${i}.c')
		os.write_file(v_file, source) or { panic(err) }
		built := os.exec([@VEXE, '-nocache', '-gc', 'none', '-o', c_file, v_file])
		assert built.exit_code == 0, built.output
		code := os.read_file(c_file) or { panic(err) }
		gfx_header := '#include "sokol_gfx.h"'
		gl_header := '#include "util/sokol_gl.h"'
		font_header := '#include "util/sokol_fontstash.h"'
		gfx_pos := code.index(gfx_header) or { panic('missing ${gfx_header}') }
		if i == sources.len - 1 {
			// Graphics-only programs must not acquire the immediate-mode renderer.
			assert !code.contains(gl_header)
			assert !code.contains(font_header)
			continue
		}
		gl_pos := code.index(gl_header) or { panic('missing ${gl_header}') }
		assert gfx_pos < gl_pos, 'case ${i}: sokol_gl.h precedes sokol_gfx.h'
		assert code.count(gl_header) == 1
		if source.contains('import sokol.sfons') {
			font_pos := code.index(font_header) or { panic('missing ${font_header}') }
			assert gl_pos < font_pos, 'case ${i}: sokol_fontstash.h precedes sokol_gl.h'
			assert code.count(font_header) == 1
		}
	}
}
