// vtest build: present_node?
import gg

fn test_canvas_draw_text() {
	mut ctx := &gg.Context{}
	JS.eval('ctx.context = { fillText(...args) { this.args = args; } }')
	ctx.draw_text(2, 3, 'text', align: .center, vertical_align: .middle, mono: true)
	assert bool(JS.eval('ctx.context.args.join(",") === "text,2,3"'))
}
