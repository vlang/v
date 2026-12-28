// Build the hybrid demo: compile the WASM part and copy the JS, WGSL, and HTML
// assets into dist/. Run with: v run build.vsh
import os

fn copy_file(src string, dst string) ! {
	data := os.read_file(src)!
	os.write_file(dst, data)!
}

fn main() {
	dist := os.join_path(@DIR, 'dist')
	os.mkdir_all(dist) or { panic(err) }

	wasm_out := os.join_path(dist, 'part.wasm')
	result := os.exec_opt([@VEXE, '-b', 'wasm', '-o', wasm_out, os.join_path(@DIR, 'part.v')]) or {
		panic(err)
	}
	if result.exit_code != 0 {
		eprintln(result.output)
		exit(1)
	}

	for name in ['index.html', 'main.js', 'square.wgsl'] {
		copy_file(os.join_path(@DIR, name), os.join_path(dist, name)) or { panic(err) }
	}
	copy_file(os.join_path(@VMODROOT, 'vlib', 'web', 'hybrid', 'runtime.js'),
		os.join_path(dist, 'runtime.js')) or { panic(err) }

	println('built ${dist}')
	println('run: v browser serve ${dist}')
}
