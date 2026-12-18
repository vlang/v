import web

fn main() {
	caps := web.detect_capabilities()
	println('canvas2d: ${caps.canvas_2d}')
	println('webgl2: ${caps.webgl2}')
	println('webgpu: ${caps.webgpu}')
	println('opfs: ${caps.opfs}')
	println('indexedDB: ${caps.indexed_db}')
	println('file system access: ${caps.file_system_access}')
	println('workers: ${caps.workers}')
	println('shared array buffer: ${caps.shared_array_buffer}')
	println('web codecs: ${caps.web_codecs}')
	println('web transport: ${caps.web_transport}')
}
