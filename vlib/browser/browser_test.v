module browser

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

fn test_select_surfaces_prefers_best_available() {
	all := Capabilities{
		webgpu:             true
		webgl2:             true
		webgl1:             true
		canvas_2d:          true
		opfs:               true
		indexed_db:         true
		cache_storage:      true
		webtransport:       true
		websocket:          true
		fetch:              true
		web_codecs:         true
		media_recorder:     true
		wasm_simd:          true
		wasm:               true
		workers:            true
		shared_workers:     true
		service_workers:    true
		file_system_access: true
		file_api:           true
	}
	assert select_gpu(all) == 'webgpu'
	assert select_storage(all) == 'opfs'
	assert select_network(all) == 'webtransport'
	assert select_media(all) == 'web_codecs'
	assert select_compute(all) == 'webgpu'
	assert select_worker(all) == 'worker'
	assert select_file_import(all) == 'file_system_access'
}

fn test_select_surfaces_fall_back_and_none() {
	assert select_gpu(Capabilities{ webgl2: true }) == 'webgl2'
	assert select_gpu(Capabilities{ canvas_2d: true }) == 'canvas2d'
	assert select_storage(Capabilities{ indexed_db: true }) == 'indexed_db'
	assert select_network(Capabilities{ fetch: true }) == 'fetch'
	assert select_media(Capabilities{ media_recorder: true }) == 'media_recorder'
	assert select_compute(Capabilities{ wasm: true }) == 'wasm'
	assert select_worker(Capabilities{ service_workers: true }) == 'service_worker'
	assert select_file_import(Capabilities{ file_api: true }) == 'file_api'
	assert select_gpu(Capabilities{}) == 'none'
	assert select_storage(Capabilities{}) == 'none'
	assert select_network(Capabilities{}) == 'none'
	assert select_media(Capabilities{}) == 'none'
	assert select_compute(Capabilities{}) == 'none'
	assert select_worker(Capabilities{}) == 'none'
	assert select_file_import(Capabilities{}) == 'none'
}
