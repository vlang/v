module sfons

import math

const mono_font = $embed_file('@VEXEROOT/examples/assets/fonts/RobotoMono-Regular.ttf')

fn test_bounds_follow_alignment_without_gpu_state() {
	ctx := &Context{
		state: &ContextState{}
	}
	assert ctx.add_font_mem('mono', mono_font.to_bytes(), false) != invalid
	ctx.set_size(24)
	mut asc := f32(0)
	mut desc := f32(0)
	mut height := f32(0)
	ctx.vert_metrics(&asc, &desc, &height)
	assert asc > 0 && desc < 0 && height > 0
	mut bounds := [4]f32{}
	width := ctx.text_bounds(100, 50, 'Test', &bounds[0])
	assert width > 0
	assert bounds[0] == 100
	assert math.abs(bounds[1] - (50 - asc)) < 0.001
	assert math.abs(bounds[2] - (100 + width)) < 0.001
	assert math.abs(bounds[3] - (50 - desc)) < 0.001
	mut top := f32(0)
	mut bottom := f32(0)
	ctx.line_bounds(50, &top, &bottom)
	assert top == bounds[1]
	assert math.abs(bottom - top - height) < 0.001
	ctx.set_alignment(.right | .top)
	assert ctx.text_bounds(100, 50, 'Test', &bounds[0]) == width
	assert bounds[2] == 100
	assert bounds[1] == 50
	ctx.line_bounds(50, &top, &bottom)
	assert top == 50
	ctx.set_alignment(.center | .middle)
	assert ctx.text_bounds(100, 50, 'Test', &bounds[0]) == width
	assert math.abs(bounds[0] + bounds[2] - 200) < 0.001
	assert math.abs(bounds[1] + bounds[3] - 100) < 0.001
	ctx.set_alignment(.left | .bottom)
	assert ctx.text_bounds(100, 50, 'Test', &bounds[0]) == width
	assert bounds[3] == 50
	ctx.line_bounds(50, &top, &bottom)
	assert math.abs(top - (50 + desc - asc)) < 0.001
}

fn test_empty_context_reports_no_advance_and_rejects_invalid_dimensions() {
	ctx := &Context{
		state: &ContextState{}
	}
	assert ctx.text_bounds(123, 45, 'Test', unsafe { nil }) == 0
	assert ctx.expand_atlas(0, 64) == 0
	assert ctx.expand_atlas(max_atlas_size + 1, 64) == 0
	assert ctx.reset_atlas(64, -1) == 0
	assert ctx.reset_atlas(64, max_atlas_size + 1) == 0
}
