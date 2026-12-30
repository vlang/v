module main

import os
import v.cmdexec
import v.tempname

fn test_canvas_imports_and_struct_constants() {
	root := os.join_path(os.vtmp_dir(), 'canvas_${tempname.unique_token()}')
	palette := os.join_path(root, 'palette')
	os.mkdir_all(palette)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'canvas' }")!
	os.write_file(os.join_path(palette, 'palette.v'), 'module palette
import gg
pub struct Paint {
pub mut:
	color gg.Color
}
pub struct Layer {
pub mut:
	paint Paint
}
pub struct Theme {
pub mut:
	layer Layer
}
pub const theme = Theme{}
pub const paint = Paint{color: gg.red}
')!
	// Only the palette file imports gg by that name.
	os.write_file(os.join_path(root, 'pixel.v'), 'struct Pixel {
	a int
}
fn alpha(gg Pixel) int {
	return gg.a
}
')!
	os.write_file(os.join_path(root, 'main.v'), 'import gg as graphics
import palette
fn main() {
	assert alpha(Pixel{a: 12}) == 12
	mut theme := palette.theme
	assert theme.layer.paint.color.r == 0
	assert theme.layer.paint.color.a == 255
	theme.layer.paint.color.a = 64
	assert palette.theme.layer.paint.color.a == 255
	mut shade := palette.paint
	shade.color.a = 64
	assert shade.color.a == 64
	assert palette.paint.color.a == 255
	assert graphics.red.a == 255
	assert graphics.rgba(0, 0, 0, 42).a == 42
	mut ctx := &graphics.Context{}
	assert ctx.width == 0
	JS.eval("ctx.context = {fillText: function () {}}")
	ctx.draw_text(2, 3, "text", color: graphics.red, align: .center, vertical_align: .middle)
}
')!
	for backend in ['js', 'ts'] {
		output := os.join_path(root, 'canvas.${backend}')
		compiled := cmdexec.run_with_timeout(@VEXE, ['-b', backend, '-es', '5', '-o', output, root], 120_000)
		assert compiled.exit_code == 0, compiled.output
		source := os.read_file(output)!
		if backend == 'ts' {
			assert source.contains('ctx: gg__Context')
			assert source.contains('interface gg__Color {')
			if tsc := os.find_abs_path_of_executable('tsc') {
				checked := cmdexec.run_with_timeout(tsc, ['--outDir', root, output], 60_000)
				assert checked.exit_code == 0, checked.output
			} else {
				continue
			}
		} else {
			assert !source.contains('=>')
			assert !source.contains('const ')
		}
		if node := os.find_abs_path_of_executable('node') {
			run := cmdexec.run_with_timeout(node, [os.join_path(root, 'canvas.js')], 30_000)
			assert run.exit_code == 0, run.output
		}
	}
}
