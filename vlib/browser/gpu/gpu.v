module gpu

import browser

// backend_name returns the preferred graphics backend for the detected
// capabilities: WebGPU, then WebGL2, then Canvas 2D, then none.
pub fn backend_name(caps browser.Capabilities) string {
	if caps.webgpu {
		return 'webgpu'
	}
	if caps.webgl2 {
		return 'webgl2'
	}
	if caps.canvas_2d {
		return 'canvas2d'
	}
	return 'none'
}
