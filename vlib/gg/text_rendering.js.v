module gg

pub enum HorizontalAlign {
	left
	center
	right
}

pub enum VerticalAlign {
	top
	middle
	bottom
	baseline
}

// draw_text draws text at the configured alignment relative to (x, y).
pub fn (mut ctx Context) draw_text(x int, y int, text_ string, cfg TextCfg) {
	ctx.context.fillStyle = cfg.color.to_css_string().str
	ctx.context.font = cfg.to_css_string().str
	align, baseline := cfg.canvas_alignment()
	ctx.context.textAlign = align.str
	ctx.context.textBaseline = baseline.str
	ctx.context.fillText(text_.str, JS.Number(x), JS.Number(y))
}
