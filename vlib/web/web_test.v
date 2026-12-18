module web

fn test_best_gpu_prefers_webgpu() {
	c := Capabilities{
		canvas_2d: true
		webgl2:    true
		webgpu:    true
	}
	assert c.best_gpu() == .webgpu
}

fn test_best_gpu_falls_back_to_webgl2() {
	c := Capabilities{
		canvas_2d: true
		webgl2:    true
	}
	assert c.best_gpu() == .webgl2
}

fn test_best_gpu_falls_back_to_canvas() {
	c := Capabilities{
		canvas_2d: true
	}
	assert c.best_gpu() == .canvas_2d
}

fn test_best_gpu_none() {
	assert Capabilities{}.best_gpu() == .none
}

fn test_storage_and_isolation_helpers() {
	assert Capabilities{ opfs: true }.supports_persistent_storage()
	assert !Capabilities{}.supports_persistent_storage()
	assert Capabilities{ shared_array_buffer: true }.needs_cross_origin_isolation()
	assert !Capabilities{}.needs_cross_origin_isolation()
}
