// Build the QEMU-WASM boot example. The first run downloads the emulator,
// a Linux kernel/initrd/rootfs, and the terminal from their upstream sources;
// none of those assets are committed to the repository.
import os

fn fetch(url string, path string) ! {
	if os.exists(path) {
		return
	}
	println('fetching ${url}')
	result := os.exec_opt(['curl', '-sS', '-L', '--fail', '-o', path, url])!
	if result.exit_code != 0 {
		return error('curl failed for ${url}: ${result.output}')
	}
}

fn main() {
	arch := os.args[1] or { 'x86_64' }
	if arch !in ['x86_64', 'arm64'] {
		eprintln('usage: v run build.vsh [x86_64|arm64]')
		exit(1)
	}
	dist := os.join_path(@DIR, 'dist', arch)
	os.mkdir_all(dist)!
	fetch('https://unpkg.com/xterm@5.3.0/lib/xterm.js', os.join_path(dist, 'xterm.js'))!
	fetch('https://unpkg.com/xterm@5.3.0/css/xterm.css', os.join_path(dist, 'xterm.css'))!
	fetch('https://unpkg.com/xterm-pty/index.js', os.join_path(dist, 'xterm-pty.js'))!
	os.write_file(os.join_path(dist, 'qemu_wasm.js'), os.read_file(os.join_path(@DIR,
		'qemu_wasm.js'))!)!

	mut loaders := ''
	if arch == 'arm64' {
		asset_base := 'https://ktock.github.io/qemu-wasm-demo/images/raspi3ap'
		for name in ['load.js', 'qemu-system-aarch64.data', 'out.js', 'qemu-system-aarch64.wasm',
			'qemu-system-aarch64.worker.js'] {
			fetch('${asset_base}/${name}', os.join_path(dist, name))!
		}
		loaders = '<script src="load.js"></script>'
	} else {
		asset_base := 'https://ktock.github.io/qemu-wasm-demo/images/alpine-x86_64'
		for name in ['load-rootfs.js', 'load-rootfs.data', 'load-kernel.js', 'load-kernel.data',
			'load-initramfs.js', 'load-initramfs.data', 'load-rom.js', 'load-rom.data', 'out.js',
			'qemu-system-x86_64.wasm', 'qemu-system-x86_64.worker.js'] {
			fetch('${asset_base}/${name}', os.join_path(dist, name))!
		}
		loaders = '<script src="load-rootfs.js"></script>\n<script src="load-kernel.js"></script>\n<script src="load-initramfs.js"></script>\n<script src="load-rom.js"></script>'
	}

	mut flags := [@VEXE, '-b', 'js', '-path', os.join_path(@VMODROOT, 'vlib'), '-o',
		os.join_path(dist, 'qemu_boot.js')]
	if arch == 'arm64' {
		flags << '-d'
		flags << 'arm64'
	}
	flags << os.join_path(@DIR, 'qemu_boot.v')
	result := os.exec_opt(flags)!
	if result.exit_code != 0 {
		eprintln(result.output)
		exit(1)
	}
	html := os.read_file(os.join_path(@DIR, 'index.html'))!.replace('<!-- qemu-loaders -->',
		loaders)
	os.write_file(os.join_path(dist, 'index.html'), html)!
	if arch == 'x86_64' {
		vinix := os.exec_opt([@VEXE, '-b', 'js', '-path', os.join_path(@VMODROOT, 'vlib'), '-o',
			os.join_path(dist, 'vinix_boot.js'), os.join_path(@DIR, 'vinix_boot.v')])!
		if vinix.exit_code != 0 {
			eprintln(vinix.output)
			exit(1)
		}
		os.write_file(os.join_path(dist, 'vinix.html'), os.read_file(os.join_path(@DIR,
			'vinix.html'))!)!
	}
	println('built ${dist} for ${arch}')
	println('run: v browser serve ${dist}')
}
