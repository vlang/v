// Build the v86 boot example. The first run downloads the emulator and a
// small Linux image; they are not committed to the repository.
import os

fn fetch(url string, path string) ! {
	if os.exists(path) {
		return
	}
	println('fetching ${url}')
	result := os.exec_opt(['curl', '-L', '--fail', '-o', path, url])!
	if result.exit_code != 0 {
		return error('curl failed for ${url}: ${result.output}')
	}
}

fn main() {
	dist := os.join_path(@DIR, 'dist')
	os.mkdir_all(dist)!
	fetch('https://github.com/copy/v86/releases/download/latest/libv86.js',
		os.join_path(dist, 'libv86.js'))!
	fetch('https://github.com/copy/v86/releases/download/latest/v86.wasm',
		os.join_path(dist, 'v86.wasm'))!
	fetch('https://raw.githubusercontent.com/copy/v86/master/bios/seabios.bin',
		os.join_path(dist, 'seabios.bin'))!
	fetch('https://raw.githubusercontent.com/copy/v86/master/bios/vgabios.bin',
		os.join_path(dist, 'vgabios.bin'))!
	fetch('https://i.copy.sh/linux4.iso', os.join_path(dist, 'linux4.iso'))!
	os.write_file(os.join_path(dist, 'index.html'), os.read_file(os.join_path(@DIR,
		'index.html'))!)!
	vlib := os.join_path(@VMODROOT, 'vlib')
	result := os.exec_opt([@VEXE, '-b', 'js', '-path', vlib, '-o', os.join_path(dist,
		'v86_boot.js'), os.join_path(@DIR, 'v86_boot.v')])!
	if result.exit_code != 0 {
		eprintln(result.output)
		exit(1)
	}
	println('built ${dist}')
	println('run: v browser serve ${dist}')
}
