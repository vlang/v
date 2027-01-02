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

// set_test_env sets the variable `name` for the child processes of a test and returns
// a function that restores it.
fn set_test_env(name string, value string) fn () {
	previous := os.getenv_opt(name)
	os.setenv(name, value, true)
	return fn [name, previous] () {
		if old := previous {
			os.setenv(name, old, true)
		} else {
			os.unsetenv(name)
		}
	}
}

fn test_emscripten_missing_emcc_suggests_native_wasm() ! {
	root := os.join_path(os.vtmp_dir(), 'emscripten_missing_emcc_${os.getpid()}')
	bin := os.join_path(root, 'bin')
	os.mkdir_all(bin)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println(1) }\n')!
	broken := os.join_path(root, 'broken.v')
	os.write_file(broken, 'fn main() { println(missing_name) }\n')!
	html := os.join_path(root, 'app.html')
	c_file := os.join_path(root, 'app.c')
	project := os.join_path(root, 'project')
	missing := os.join_path(root, 'missing', 'emcc')
	// The host may have an Emscripten SDK, and VFLAGS may name another compiler. V itself
	// needs no other program before the C compiler, so an empty directory is enough.
	restore_path := set_test_env('PATH', bin)
	defer { restore_path() }
	restore_vflags := set_test_env('VFLAGS', '')
	defer { restore_vflags() }
	base := [@VEXE, '-gc', 'none', '-os', 'wasm32_emscripten']
	for args in [
		['-cc', 'emcc', '-o', html, source],
		['-cc', 'em++', '-o', html, source],
		['-cc', missing, '-o', html, source],
		['-cc', 'emcc', '-shared', '-o', html, source],
		['-cc', 'emcc', '-o', os.join_path(root, 'app.o'), source],
		['-cc', 'emcc', 'run', source],
		// V selects emcc itself for this target.
		['-o', html, source],
		['run', source],
	] {
		mut command := base.clone()
		command << args
		result := os.exec(command)
		assert result.exit_code == 1, '${args}: ${result.output}'
		compiler := if args[0] == '-cc' { args[1] } else { 'emcc' }
		assert result.output.contains('C compiler `${compiler}` was not found'), '${args}: ${result.output}'
		assert result.output.contains('Install the Emscripten SDK'), '${args}: ${result.output}'
		assert result.output.contains('v -b wasm'), '${args}: ${result.output}'
		assert !os.exists(html), args.str()
	}
	// These never run a C compiler.
	for args in [
		['-check', source],
		['-check-syntax', source],
		['-print-v-files', source],
		['-print-watched-files', source],
		['-o', c_file, source],
		['-o', '-', source],
		['-generate-c-project', project, source],
	] {
		for cc in [[]string{}, ['-cc', 'emcc']] {
			mut command := base.clone()
			command << cc
			command << args
			result := os.exec(command)
			assert result.exit_code == 0, '${cc} ${args}: ${result.output}'
			assert !result.output.contains('Install the Emscripten SDK'), '${cc} ${args}'
		}
	}
	assert os.is_file(c_file)
	assert os.is_dir(project)
	// An error in the program is reported first, as with any other C compiler.
	mut command := base.clone()
	command << ['-o', html, broken]
	result := os.exec(command)
	assert result.exit_code == 1, result.output
	assert result.output.contains('missing_name'), result.output
	assert !result.output.contains('Install the Emscripten SDK'), result.output
}

fn test_require_emscripten_compiler_is_limited_to_its_own_drivers() ! {
	root := os.join_path(os.vtmp_dir(), 'emscripten_require_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	restore_path := set_test_env('PATH', root)
	defer { restore_path() }
	for cc in ['clang', 'ccache emcc', 'emcc.py', os.join_path(root, 'clang')] {
		v_require_emscripten_compiler('wasm32_emscripten', cc)!
	}
	v_require_emscripten_compiler('linux', 'emcc')!
	mut failed := false
	v_require_emscripten_compiler('wasm32_emscripten', 'emcc') or { failed = true }
	assert failed
	// An installed SDK passes, by name and by path.
	installed := os.join_path(root, $if windows { 'emcc.bat' } $else { 'emcc' })
	os.write_file(installed, '')!
	os.chmod(installed, 0o755)!
	v_require_emscripten_compiler('wasm32_emscripten', 'emcc')!
	v_require_emscripten_compiler('wasm32_emscripten', installed)!
}

fn test_emscripten_accepts_every_compiler_that_can_be_started() ! {
	$if windows {
		// The compiler is a shell script, and a file has no executable bit.
		return
	}
	root := os.join_path(os.vtmp_dir(), 'emscripten_lookup_${os.getpid()}')
	tools := os.join_path(root, 'tools')
	empty := os.join_path(root, 'empty')
	os.mkdir_all(tools)!
	os.mkdir_all(empty)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { println(1) }\n')!
	// Only shell builtins: PATH has no other program.
	script := '#!/bin/sh\n' + r'output=""
while [ "$#" -gt 0 ]; do
  case "$1" in
    --version) echo "emcc (Emscripten)"; exit 0 ;;
    -o) shift; output="$1" ;;
  esac
  shift
done
[ -n "$output" ] || exit 1
echo launcher > "$output"
'
	for path in [os.join_path(root, 'emcc'), os.join_path(tools, 'emcc')] {
		os.write_file(path, script)!
		os.chmod(path, 0o755)!
	}
	old_folder := os.getwd()
	os.chdir(root)!
	defer { os.chdir(old_folder) or { panic(err) } }
	restore_path := set_test_env('PATH', empty)
	defer { restore_path() }
	restore_vflags := set_test_env('VFLAGS', '')
	defer { restore_vflags() }
	base := [@VEXE, '-gc', 'none', '-os', 'wasm32_emscripten', '-o', 'app.html']
	// A bare name is also found in the current folder, and a path is relative to it.
	for cc in [[]string{}, ['-cc', 'emcc'], ['-cc', './emcc'], ['-cc', 'tools/emcc']] {
		mut command := base.clone()
		command << cc
		command << 'main.v'
		result := os.exec(command)
		assert result.exit_code == 0, '${cc}: ${result.output}'
		assert os.is_file('app.html'), cc.str()
		os.rm('app.html')!
	}
	// A compiler that exists but cannot be started is not reported as missing. Without any
	// executable bit, this holds for root too.
	os.chmod(os.join_path(tools, 'emcc'), 0o644)!
	for cc in ['tools/emcc', os.join_path(tools, 'emcc')] {
		mut command := base.clone()
		command << ['-cc', cc, 'main.v']
		result := os.exec(command)
		assert result.exit_code == 1, '${cc}: ${result.output}'
		assert result.output.contains('failed to execute'), '${cc}: ${result.output}'
		assert !result.output.contains('Install the Emscripten SDK'), '${cc}: ${result.output}'
	}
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
