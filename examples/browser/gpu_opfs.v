import browser
import browser.fs
import browser.gpu

fn gpu_ready(kind string) {
	println('gpu backend: ${kind}')
	gpu.gpu_clear(0.1, 0.2, 0.3, 1.0)
	println('gpu handle: ${gpu.gpu_kind()}')
}

fn opfs_text(text string) {
	println('opfs text: ${text}')
}

fn opfs_written() {
	p := fs.opfs_read_text('hello.txt')
	fs.opfs_then_text(p, opfs_text)
}

fn main() {
	canvas := browser.canvas('app')
	init := gpu.gpu_init(canvas, 640, 480)
	gpu.gpu_then_text(init, gpu_ready)
	write := fs.opfs_write_text('hello.txt', 'hello from V')
	fs.opfs_then_done(write, opfs_written)
}
