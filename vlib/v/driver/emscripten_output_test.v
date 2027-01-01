module driver

import os

fn test_emscripten_companions_leave_build_inputs_behind() ! {
	root := os.join_path(os.vtmp_dir(), 'emscripten_publish_${os.getpid()}')
	stage := os.join_path(root, 'build')
	output := os.join_path(root, 'output dir')
	os.mkdir_all(stage)!
	os.mkdir_all(output)!
	defer { os.rmdir_all(root) or {} }
	companions := ['src.wasm', 'src.data', 'src.worker.js', 'src.wasm.map', 'src.html.symbols',
		'src.html.map', 'src.mjs.symbols', 'src.wasm.js', 'src.wasm.js.map', 'src.wasm.js.symbols']
	for name in ['src.js', 'src.c', 'src.o', 'unrelated.wasm'] {
		os.write_file(os.join_path(stage, name), name)!
	}
	for name in companions {
		os.write_file(os.join_path(stage, name), name)!
	}
	publish_emscripten_companions(os.join_path(stage, 'src.js'), os.join_path(output, 'src.js'),
		false)!
	for name in companions {
		assert os.read_file(os.join_path(output, name))! == name
		assert !os.exists(os.join_path(stage, name))
	}
	for name in ['src.js', 'src.c', 'src.o', 'unrelated.wasm'] {
		assert os.exists(os.join_path(stage, name))
		assert !os.exists(os.join_path(output, name))
	}
	// No companion files is valid for SINGLE_FILE output.
	publish_emscripten_companions(os.join_path(stage, 'single.js'), os.join_path(output, 'single.js'),
		false)!
}

fn test_emscripten_companions_reject_destination_directories() ! {
	root := os.join_path(os.vtmp_dir(), 'emscripten_directory_${os.getpid()}')
	stage := os.join_path(root, 'build')
	output := os.join_path(root, 'output')
	os.mkdir_all(stage)!
	os.mkdir_all(os.join_path(output, 'app.wasm'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(stage, 'app.wasm'), 'wasm companion')!
	publish_emscripten_companions(os.join_path(stage, 'app.js'), os.join_path(output, 'app.js'),
		false) or {
		assert err.msg().contains('output is a directory')
		assert os.is_file(os.join_path(stage, 'app.wasm'))
		assert !os.exists(os.join_path(output, 'app.wasm', 'app.wasm'))
		return
	}
	assert false, 'a companion must not be moved inside an existing directory'
}

fn test_emscripten_driver_publishes_the_requested_output_set() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'emscripten_driver_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compiler := os.join_path(root, 'emcc')
	// Model Emscripten's documented filename contract without requiring its SDK.
	os.write_file(compiler, '#!/bin/sh\n' + r'output=""
while [ "$#" -gt 0 ]; do
  case "$1" in
    --version) echo "emcc (Emscripten)"; exit 0 ;;
    -o) shift; output="$1" ;;
  esac
  shift
done
[ -n "$output" ] || exit 1
stem="${output%.*}"
case "$output" in
  *.html) echo "$stem.js" > "$output"; echo "$stem.wasm" > "$stem.js" ;;
  *) echo "$stem.wasm" > "$output" ;;
esac
echo "wasm companion" > "$stem.wasm"
echo "data companion" > "$stem.data"
')!
	os.chmod(compiler, 0o755)!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { mut n := 1 n++ println(n) }\n')!
	for ext in ['js', 'mjs', 'html'] {
		output := os.join_path(root, 'output ${ext}', 'app.${ext}')
		args := [@VEXE, '-gc', 'none', '-os', 'wasm32_emscripten', '-cc', compiler, '-o', output,
			source]
		result := os.exec(args)
		assert result.exit_code == 0, result.output
		assert os.read_file(output)!.trim_space() == if ext == 'html' {
			'app.js'
		} else {
			'app.wasm'
		}
		assert os.read_file(os.join_path(os.dir(output), 'app.wasm'))!.trim_space() == 'wasm companion'
		assert os.read_file(os.join_path(os.dir(output), 'app.data'))!.trim_space() == 'data companion'
		if ext == 'html' {
			assert os.read_file(os.join_path(os.dir(output), 'app.js'))!.trim_space() == 'app.wasm'
		}
		// A cached launcher cannot stand in for the complete output set.
		os.rm(os.join_path(os.dir(output), 'app.wasm'))!
		rebuild := os.exec(args)
		assert rebuild.exit_code == 0, rebuild.output
		assert os.read_file(os.join_path(os.dir(output), 'app.wasm'))!.trim_space() == 'wasm companion'
	}
}

fn test_emscripten_missing_emcc_suggests_native_wasm() ! {
	root := os.join_path(os.vtmp_dir(), 'emscripten_missing_emcc_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println(1) }\n')!
	// `emcc` is intentionally not on PATH in the test environment; the driver
	// must report actionable guidance before trying to invoke it.
	linked := os.exec([@VEXE, '-gc', 'none', '-os', 'wasm32_emscripten', '-cc', 'emcc', '-o',
		os.join_path(root, 'app.html'), source])
	assert linked.exit_code != 0
	assert linked.output.contains('Install the Emscripten SDK'), linked.output
	assert linked.output.contains('v -b wasm'), linked.output
	c_only := os.exec([@VEXE, '-gc', 'none', '-os', 'wasm32_emscripten', '-cc', 'emcc', '-o',
		os.join_path(root, 'app.c'), source])
	assert c_only.exit_code == 0, c_only.output
}

fn test_late_directory_collision_preserves_previous_wasm() ! {
	root := os.join_path(os.vtmp_dir(), 'emscripten_previous_${os.getpid()}')
	stage := os.join_path(root, 'build')
	output := os.join_path(root, 'output')
	os.mkdir_all(stage)!
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(output, 'app.data'))!
	os.write_file(os.join_path(output, 'app.wasm'), 'previous')!
	os.write_file(os.join_path(stage, 'app.wasm'), 'replacement')!
	os.write_file(os.join_path(stage, 'app.data'), 'data')!
	publish_emscripten_companions(os.join_path(stage, 'app.js'), os.join_path(output, 'app.js'),
		false) or {
		assert err.msg().contains('output is a directory')
		assert os.read_file(os.join_path(output, 'app.wasm'))! == 'previous'
		assert os.read_file(os.join_path(stage, 'app.wasm'))! == 'replacement'
		return
	}
	assert false, 'a directory collision must fail before publication'
}
