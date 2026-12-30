// vtest build: present_node?
import gg

fn test_canvas_draw_text() {
	mut ctx := &gg.Context{}
	JS.eval('ctx.context = { fillText: function (s, x, y) { this.args = [s, x, y]; } }')
	ctx.draw_text(2, 3, 'text', align: .center, vertical_align: .middle, mono: true)
	assert bool(JS.eval('ctx.context.args.join(",") === "text,2,3"'))
	assert bool(JS.eval('ctx.context.textAlign === "center"'))
	assert bool(JS.eval('ctx.context.textBaseline === "middle"'))
	assert bool(JS.eval('ctx.context.font === "16px monospace"'))
	assert bool(JS.eval('ctx.context.fillStyle === "rgba(0,0,0,1)"'))
	mut shade := gg.red
	shade.a = 64
	ctx.draw_text(2, 3, 'shade', color: shade)
	assert bool(JS.eval('ctx.context.fillStyle === "rgba(255,0,0," + (64 / 255) + ")"'))
	ctx.draw_text(2, 3, 'red', color: gg.red)
	assert bool(JS.eval('ctx.context.fillStyle === "rgba(255,0,0,1)"'))
	ctx.draw_text(2, 3, 'translucent', color: gg.rgba(12, 34, 56, 128))
	assert bool(JS.eval('ctx.context.fillStyle === "rgba(12,34,56," + (128 / 255) + ")"'))
}
