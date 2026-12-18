// Module web exposes the browser capabilities that a V web application can
// use. Browser-only functions live in `.js.v` files and are compiled only by
// the JavaScript backend.
module web

// GpuBackend is the graphics API selected for a web application.
pub enum GpuBackend {
	none
	canvas_2d
	webgl2
	webgpu
}

// Capabilities describes the browser features detected at runtime.
pub struct Capabilities {
pub:
	canvas_2d           bool
	webgl2              bool
	webgpu              bool
	opfs                bool
	indexed_db          bool
	file_system_access  bool
	workers             bool
	shared_array_buffer bool
	web_codecs          bool
	web_transport       bool
}

// best_gpu returns the strongest graphics backend available, preferring
// WebGPU, then WebGL 2, then Canvas 2D.
pub fn (c Capabilities) best_gpu() GpuBackend {
	if c.webgpu {
		return .webgpu
	}
	if c.webgl2 {
		return .webgl2
	}
	if c.canvas_2d {
		return .canvas_2d
	}
	return .none
}

// supports_persistent_storage reports whether the origin can keep files in a
// browser-managed filesystem.
pub fn (c Capabilities) supports_persistent_storage() bool {
	return c.opfs || c.indexed_db
}

// needs_cross_origin_isolation reports whether the page must be cross-origin
// isolated for shared-memory features.
pub fn (c Capabilities) needs_cross_origin_isolation() bool {
	return c.shared_array_buffer
}
