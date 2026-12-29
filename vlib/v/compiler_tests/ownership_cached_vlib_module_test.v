import os

// see https://github.com/vlang/v/issues/36501
// The second build reads `toml` from the module cache. Its bodies must keep V's value
// semantics there, as they do when they come from vlib.
fn test_ownership_cached_vlib_module_keeps_value_semantics() {
	cc := 'cc'
	if os.exec([cc, '--version']).exit_code != 0 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'ownership_cached_vlib_module_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	previous_cache := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	defer {
		if value := previous_cache {
			os.setenv('V3CACHE', value, true)
		} else {
			os.unsetenv('V3CACHE')
		}
	}
	for name in ['cold', 'warm'] {
		source := os.join_path(root, '${name}.v')
		executable := os.join_path(root, name + if os.user_os() == 'windows' { '.exe' } else { '' })
		os.write_file(source, "import toml

struct Config {
	name string
}

fn main() {
	n := 1
	println(toml.encode(Config{'${name}\${n}'}))
}
")!
		build := os.exec([@VEXE, '-ownership', '-gc', 'none', '-cc', cc, '-v', '-o', executable,
			source])
		assert build.exit_code == 0, '${name}: ${build.output}'
		if name == 'warm' {
			assert build.output.split_into_lines().any(it.trim_space().starts_with('.vh files:')
				&& it.replace('\\', '/').contains('/toml_')), build.output
		}
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'name = "${name}1"', run.output
	}
}
