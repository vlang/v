module gpu

import browser.internal.jsvalue as _

// gpu_supported reports whether WebGPU or WebGL2 is available.
pub fn gpu_supported() bool {
	return bool(JS.eval('!!(navigator.gpu || document.createElement("canvas").getContext("webgl2"))'))
}

fn install_gpu_helpers() {
	JS.eval('globalThis.__vbrowser_gpu_init = async (canvas, w, h) => { canvas.width = w; canvas.height = h; if (navigator.gpu) { try { const adapter = await navigator.gpu.requestAdapter(); if (adapter) { const device = await adapter.requestDevice(); const ctx = canvas.getContext("webgpu"); const format = navigator.gpu.getPreferredCanvasFormat(); ctx.configure({ device, format, alphaMode: "opaque" }); globalThis.__vbrowser_gpu = { kind: "webgpu", canvas, device, ctx, format }; canvas.dataset.gpu = "webgpu"; return "webgpu"; } } catch (e) {} } const gl = canvas.getContext("webgl2"); if (gl) { globalThis.__vbrowser_gpu = { kind: "webgl2", canvas, gl }; canvas.dataset.gpu = "webgl2"; return "webgl2"; } canvas.dataset.gpu = "none"; return "none"; };')
	JS.eval('globalThis.__vbrowser_gpu_clear = (r, g, b, a) => { const s = globalThis.__vbrowser_gpu; if (!s) return; if (s.kind === "webgl2") { s.gl.clearColor(r, g, b, a); s.gl.clear(s.gl.COLOR_BUFFER_BIT); return; } const enc = s.device.createCommandEncoder(); const pass = enc.beginRenderPass({ colorAttachments: [{ view: s.ctx.getCurrentTexture().createView(), clearValue: { r, g, b, a }, loadOp: "clear", storeOp: "store" }] }); pass.end(); s.device.queue.submit([enc.finish()]); };')
	JS.eval('globalThis.__vbrowser_gpu_resize = (w, h) => { const s = globalThis.__vbrowser_gpu; if (!s) return; s.canvas.width = w; s.canvas.height = h; };')
	JS.eval('globalThis.__vbrowser_then_text = (p, cb) => { p.then((v) => cb(String(v))); };')
}

// gpu_init configures a canvas for WebGPU when possible, otherwise WebGL2. It
// returns a promise resolving to "webgpu", "webgl2", or "none".
pub fn gpu_init(canvas JS.Any, width int, height int) JS.Any {
	install_gpu_helpers()
	return JS.__vbrowser_gpu_init(canvas, width, height)
}

// gpu_clear clears the configured surface to an RGBA color.
pub fn gpu_clear(r f32, g f32, b f32, a f32) {
	install_gpu_helpers()
	JS.__vbrowser_gpu_clear(r, g, b, a)
}

// gpu_resize changes the drawing buffer size.
pub fn gpu_resize(width int, height int) {
	install_gpu_helpers()
	JS.__vbrowser_gpu_resize(width, height)
}

// gpu_kind returns the initialized backend name, or "missing" before init.
pub fn gpu_kind() string {
	return string(JS.eval('globalThis.__vbrowser_gpu ? globalThis.__vbrowser_gpu.kind : "missing"'))
}

// gpu_then_text attaches a text callback to the initialization promise.
pub fn gpu_then_text(promise JS.Any, cb fn (string)) {
	install_gpu_helpers()
	JS.__vbrowser_then_text(promise, cb)
}
