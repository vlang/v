// WebGL 2 helpers for the gpu module. This file is compiled only by the
// JavaScript backend; native builds use gpu.v alone.
module gpu

// webgl2_supported reports whether the browser can create a WebGL 2 context.
pub fn webgl2_supported() bool {
	return bool(JS.eval('!!document.createElement("canvas").getContext("webgl2")'))
}

fn install_webgl2_helpers() {
	JS.eval('globalThis.__vbrowser_webgl2_context = (canvas) => canvas.getContext("webgl2");')
	JS.eval('globalThis.__vbrowser_webgl2_resize = (canvas, w, h) => { canvas.width = w; canvas.height = h; const gl = canvas.getContext("webgl2"); if (gl) gl.viewport(0, 0, w, h); };')
	JS.eval('globalThis.__vbrowser_webgl2_clear = (canvas, r, g, b, a) => { const gl = canvas.getContext("webgl2"); if (!gl) return; gl.clearColor(r, g, b, a); gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT); };')
	JS.eval('globalThis.__vbrowser_webgl2_param = (canvas, name) => { const gl = canvas.getContext("webgl2"); return gl ? gl.getParameter(name) : 0; };')
}

// webgl2_context returns the WebGL 2 context of a canvas, or null.
pub fn webgl2_context(canvas JS.Any) JS.Any {
	install_webgl2_helpers()
	return JS.__vbrowser_webgl2_context(canvas)
}

// webgl2_resize updates the drawing buffer and viewport.
pub fn webgl2_resize(canvas JS.Any, width int, height int) {
	install_webgl2_helpers()
	JS.__vbrowser_webgl2_resize(canvas, width, height)
}

// webgl2_clear clears color and depth.
pub fn webgl2_clear(canvas JS.Any, red f32, green f32, blue f32, alpha f32) {
	install_webgl2_helpers()
	JS.__vbrowser_webgl2_clear(canvas, red, green, blue, alpha)
}

// webgl2_max_texture_size returns the largest square texture the driver accepts.
pub fn webgl2_max_texture_size(canvas JS.Any) int {
	install_webgl2_helpers()
	name := int(JS.eval('WebGL2RenderingContext.MAX_TEXTURE_SIZE'))
	return int(JS.__vbrowser_webgl2_param(canvas, name))
}

// webgl2_max_vertex_attribs returns the number of vertex attribute slots.
pub fn webgl2_max_vertex_attribs(canvas JS.Any) int {
	install_webgl2_helpers()
	name := int(JS.eval('WebGL2RenderingContext.MAX_VERTEX_ATTRIBS'))
	return int(JS.__vbrowser_webgl2_param(canvas, name))
}
