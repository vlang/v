// WebGPU helpers for the gpu module. This file is compiled only by the
// JavaScript backend; native builds use gpu.v alone.
//
// WebGPU is asynchronous. These helpers return the browser promise as an
// opaque JS.Any instead of blocking; the high-level gpu_init in gpu.js.v
// handles the common initialization path.
module gpu

// webgpu_supported reports whether navigator.gpu exists. An exposed GPU
// object does not guarantee that an adapter can be obtained.
pub fn webgpu_supported() bool {
	return bool(JS.eval('typeof navigator !== "undefined" && !!navigator.gpu'))
}

fn install_webgpu_helpers() {
	JS.eval('globalThis.__vbrowser_webgpu_adapter = (power, force) => navigator.gpu.requestAdapter({ powerPreference: power, forceFallbackAdapter: force });')
	JS.eval('globalThis.__vbrowser_webgpu_device = (adapter, label) => adapter.requestDevice({ label: label });')
}

// webgpu_request_adapter asks for a GPU adapter. Valid power preferences are
// "low-power" and "high-performance".
pub fn webgpu_request_adapter(power_preference string, force_fallback_adapter bool) JS.Any {
	install_webgpu_helpers()
	return JS.__vbrowser_webgpu_adapter(power_preference, force_fallback_adapter)
}

// webgpu_request_device asks for a device from an adapter.
pub fn webgpu_request_device(adapter JS.Any, label string) JS.Any {
	install_webgpu_helpers()
	return JS.__vbrowser_webgpu_device(adapter, label)
}
