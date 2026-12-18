module web

// detect_capabilities inspects the current browser and returns the features
// available to this page.
pub fn detect_capabilities() Capabilities {
	return Capabilities{
		canvas_2d:           true
		webgl2:              has_webgl2()
		webgpu:              has_webgpu()
		opfs:                has_opfs()
		indexed_db:          has_indexed_db()
		file_system_access:  has_file_system_access()
		workers:             has_workers()
		shared_array_buffer: has_shared_array_buffer()
		web_codecs:          has_web_codecs()
		web_transport:       has_web_transport()
	}
}

// canvas returns the DOM element with the given id. The result is a JS.Any
// because the V3 JavaScript backend does not yet expose the full DOM type
// hierarchy. Use canvas_exists when a null check is needed.
pub fn canvas(id string) JS.Any {
	JS.eval('globalThis.__vweb_get_element = (id) => document.getElementById(id)')
	return JS.__vweb_get_element(id)
}

// canvas_exists reports whether an element with the given id is in the DOM.
pub fn canvas_exists(id string) bool {
	JS.eval('globalThis.__vweb_has_element = (id) => !!document.getElementById(id)')
	return bool(JS.__vweb_has_element(id))
}

// is_secure_context reports whether the page runs in a secure context, which
// most modern browser APIs require.
pub fn is_secure_context() bool {
	return bool(JS.eval('window.isSecureContext'))
}

// device_pixel_ratio returns the current display scale factor.
pub fn device_pixel_ratio() f64 {
	return f64(JS.eval('window.devicePixelRatio || 1'))
}

fn has_webgl2() bool {
	return bool(JS.eval('!!document.createElement("canvas").getContext("webgl2")'))
}

fn has_webgpu() bool {
	return bool(JS.eval('!!navigator.gpu'))
}

fn has_opfs() bool {
	return bool(JS.eval('!!(navigator.storage && navigator.storage.getDirectory)'))
}

fn has_indexed_db() bool {
	return bool(JS.eval('typeof indexedDB !== "undefined"'))
}

fn has_file_system_access() bool {
	return bool(JS.eval('typeof window.showOpenFilePicker === "function"'))
}

fn has_workers() bool {
	return bool(JS.eval('typeof Worker !== "undefined"'))
}

fn has_shared_array_buffer() bool {
	return bool(JS.eval('typeof SharedArrayBuffer !== "undefined"'))
}

fn has_web_codecs() bool {
	return bool(JS.eval('typeof VideoEncoder !== "undefined"'))
}

fn has_web_transport() bool {
	return bool(JS.eval('typeof WebTransport !== "undefined"'))
}
