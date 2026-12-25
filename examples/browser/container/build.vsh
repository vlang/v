// Build the browser container demo.
import os

fn copy_file(src string, dst string) ! {
	os.write_file(dst, os.read_file(src)!)!
}

fn main() {
	dist := os.join_path(@DIR, 'dist')
	os.mkdir_all(dist) or { panic(err) }
	for guest in ['guest', 'file_guest'] {
		result := os.exec_opt([@VEXE, '-b', 'wasm', '-o', os.join_path(dist, '${guest}.wasm'),
			os.join_path(@DIR, '${guest}.v')]) or { panic(err) }
		if result.exit_code != 0 {
			eprintln(result.output)
			exit(1)
		}
	}
	for name in ['index.html', 'main.js'] {
		copy_file(os.join_path(@DIR, name), os.join_path(dist, name)) or { panic(err) }
	}
	root := os.join_path(@VMODROOT, 'vlib', 'browser', 'container')
	for name in ['runtime.js', 'container_worker.js', 'wasi_shim.js'] {
		copy_file(os.join_path(root, name), os.join_path(dist, name)) or { panic(err) }
	}
	println('built ${dist}')
	println('run: v browser serve ${dist}')
}
