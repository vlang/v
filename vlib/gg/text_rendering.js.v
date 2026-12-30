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
	canvas := ctx.context
	align := cfg.align.str()
	vertical := cfg.vertical_align.str()
	// Canvas accepts native JS strings and numbers. Avoid the legacy boxed values.
	JS.eval('(() => {
		const c = cfg.color;
		const style = (cfg.bold ? "bold " : "") + (cfg.italic ? "italic " : "");
		const family = cfg.mono ? "monospace" : cfg.family || "sans-serif";
		canvas.fillStyle = c ? "rgba(" + [c.r, c.g, c.b, c.a / 255].join(",") + ")" : "black";
		canvas.font = style + (cfg.size || 16) + "px " + family;
		canvas.textAlign = align || "left";
		canvas.textBaseline = vertical === "baseline" ? "alphabetic" : vertical || "top";
		canvas.fillText(text_, x, y);
	})()')
}
