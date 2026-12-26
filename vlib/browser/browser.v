// module browser exposes the browser capabilities that a v browser application can
// use. Browser-only functions live in `.js.v` files and are compiled only by
// the JavaScript backend.
module browser

// GpuBackend is the graphics API selected for a web application.
pub enum GpuBackend {
	none
	canvas_2d
	webgl2
	webgpu
}

// Capabilities describes the browser surfaces detected at runtime. A false
// value means the API was not visible, not that the user denied a permission.
pub struct Capabilities {
pub mut:
	// Core output and GPU
	canvas_2d        bool
	webgl1           bool
	webgl2           bool
	webgpu           bool
	offscreen_canvas bool
	webxr            bool
	webnn            bool
	// Compute and concurrency
	wasm                bool
	wasm_simd           bool
	wasm_threads        bool
	shared_array_buffer bool
	atomics             bool
	workers             bool
	shared_workers      bool
	service_workers     bool
	worklets            bool
	// Documents and UI
	dom            bool
	svg            bool
	web_components bool
	css_houdini    bool
	fullscreen     bool
	pointer_lock   bool
	drag_and_drop  bool
	clipboard      bool
	notifications  bool
	// Storage and files
	opfs               bool
	indexed_db         bool
	cache_storage      bool
	file_system_access bool
	storage_buckets    bool
	storage_persist    bool
	local_storage      bool
	file_api           bool
	// Media
	web_codecs     bool
	web_audio      bool
	audio_worklet  bool
	media_recorder bool
	media_stream   bool
	screen_capture bool
	webrtc         bool
	web_speech     bool
	// Networking
	fetch              bool
	streams            bool
	websocket          bool
	server_sent_events bool
	webtransport       bool
	web_rtc_data       bool
	// Devices and sensors
	gamepad       bool
	webusb        bool
	webserial     bool
	webhid        bool
	webbluetooth  bool
	webmidi       bool
	webnfc        bool
	geolocation   bool
	wake_lock     bool
	vibration     bool
	battery       bool
	ambient_light bool
	device_motion bool
	// Identity, payments, and PWA
	web_authn        bool
	credentials      bool
	payment_request  bool
	web_share        bool
	contacts         bool
	push             bool
	manifest         bool
	file_handling    bool
	share_target     bool
	protocol_handler bool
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
	return c.opfs || c.indexed_db || c.cache_storage
}

// needs_cross_origin_isolation reports whether the page must be cross-origin
// isolated for shared-memory features.
pub fn (c Capabilities) needs_cross_origin_isolation() bool {
	return c.shared_array_buffer
}

// select_gpu returns the preferred GPU surface as a string. The string form is
// usable from the JavaScript backend, which cannot lower enum methods yet.
pub fn select_gpu(c Capabilities) string {
	if c.webgpu {
		return 'webgpu'
	}
	if c.webgl2 {
		return 'webgl2'
	}
	if c.webgl1 {
		return 'webgl1'
	}
	if c.canvas_2d {
		return 'canvas2d'
	}
	return 'none'
}

// select_storage returns the preferred persistent storage surface.
pub fn select_storage(c Capabilities) string {
	if c.opfs {
		return 'opfs'
	}
	if c.indexed_db {
		return 'indexed_db'
	}
	if c.cache_storage {
		return 'cache_storage'
	}
	return 'none'
}

// select_network returns the preferred networking surface.
pub fn select_network(c Capabilities) string {
	if c.webtransport {
		return 'webtransport'
	}
	if c.websocket {
		return 'websocket'
	}
	if c.fetch {
		return 'fetch'
	}
	return 'none'
}

// select_media returns the preferred media encoding surface.
pub fn select_media(c Capabilities) string {
	if c.web_codecs {
		return 'web_codecs'
	}
	if c.media_recorder {
		return 'media_recorder'
	}
	return 'none'
}

// select_compute returns the preferred compute surface.
pub fn select_compute(c Capabilities) string {
	if c.webgpu {
		return 'webgpu'
	}
	if c.wasm_simd {
		return 'wasm_simd'
	}
	if c.wasm {
		return 'wasm'
	}
	return 'none'
}

// select_worker returns the preferred worker surface.
pub fn select_worker(c Capabilities) string {
	if c.workers {
		return 'worker'
	}
	if c.shared_workers {
		return 'shared_worker'
	}
	if c.service_workers {
		return 'service_worker'
	}
	return 'none'
}

// select_file_import returns the preferred way to read user files.
pub fn select_file_import(c Capabilities) string {
	if c.file_system_access {
		return 'file_system_access'
	}
	if c.file_api {
		return 'file_api'
	}
	return 'none'
}
