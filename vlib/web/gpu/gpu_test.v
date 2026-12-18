module gpu

import web

fn test_backend_name_prefers_webgpu() {
	assert backend_name(web.Capabilities{
		canvas_2d: true
		webgl2:    true
		webgpu:    true
	}) == 'webgpu'
}

fn test_backend_name_falls_back() {
	assert backend_name(web.Capabilities{
		canvas_2d: true
		webgl2:    true
	}) == 'webgl2'
	assert backend_name(web.Capabilities{
		canvas_2d: true
	}) == 'canvas2d'
	assert backend_name(web.Capabilities{}) == 'none'
}
