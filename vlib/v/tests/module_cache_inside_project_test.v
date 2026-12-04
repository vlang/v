import os

// These fixtures put the V3 module cache inside the project being built, the way
// VTMP-based tests and a project-local V3CACHE do. A warm cached header must be
// judged by the module it stands for, never as the project's own code.

struct SavedEnv {
	name    string
	value   string
	present bool
}

fn save_env(name string) SavedEnv {
	value := os.getenv_opt(name) or {
		return SavedEnv{
			name: name
		}
	}
	return SavedEnv{
		name:    name
		value:   value
		present: true
	}
}

fn (s SavedEnv) restore() {
	if s.present {
		os.setenv(s.name, s.value, true)
	} else {
		os.unsetenv(s.name)
	}
}

// pin_module_cache points the module cache at `dir`, whatever the runner exports:
// V3CACHE would move it elsewhere, and VFLAGS (e.g. `-nocache`) or
// V3_CACHE_FORCE_SOURCE would keep the cached headers from being written or read,
// hiding the regressions. It returns the previous values for restore().
fn pin_module_cache(dir string) []SavedEnv {
	saved := ['VTMP', 'V3CACHE', 'VFLAGS', 'V3_CACHE_FORCE_SOURCE', 'VMODULES'].map(save_env(it))
	os.setenv('VTMP', dir, true)
	os.setenv('V3CACHE', dir, true)
	os.unsetenv('VFLAGS')
	os.unsetenv('V3_CACHE_FORCE_SOURCE')
	return saved
}

// The module cache is only used with the platform `cc`, not with tcc.
fn module_cache_is_usable() bool {
	$if windows {
		return false
	}
	os.find_abs_path_of_executable('cc') or { return false }
	return true
}

fn build(dir string, name string, cache_only bool) {
	// The setup builds only need to publish the module headers and objects.
	command := if cache_only { ['env', 'V3_CACHE_REFRESH=1', @VEXE] } else { [@VEXE] }
	// All builds need the same flags to share a cache.
	res := os.exec([...command, '-cc', 'cc', '-enable-globals', '-o', os.join_path(dir, '${name}.exe'),
		os.join_path(dir, '${name}.v')])
	assert res.exit_code == 0, res.output
}

fn run_built(dir string, name string) string {
	res := os.exec([os.join_path(dir, '${name}.exe')])
	assert res.exit_code == 0
	return res.output.trim_space()
}

fn test_script_and_dependency_generics_use_a_warm_project_local_cache() {
	if !module_cache_is_usable() {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_project_local_cache_${os.getpid()}')
	app := os.join_path(root, 'app')
	vmodules := os.join_path(root, 'vmodules')
	os.mkdir_all(app)!
	os.mkdir_all(os.join_path(vmodules, 'mydep'))!
	saved := pin_module_cache(app)
	os.setenv('VMODULES', vmodules, true)
	defer {
		for s in saved {
			s.restore()
		}
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(vmodules, 'mydep', 'mydep.v'), 'module mydep

// pick returns the first item.
pub fn pick[T](items []T) T {
	x := items[0]
	return x
}
')!
	os.write_file(os.join_path(app, 'v.mod'), "Module {\n\tname: 'app'\n}\n")!
	os.write_file(os.join_path(app, 'warm.v'), "import mydep\n\nfn main() {\n\tprintln(mydep.pick(['a']))\n}\n")!
	build(app, 'warm', true)

	// A script beside the cache must treat its headers as dependencies.
	// Use a variable so the script goes through the module cache.
	os.write_file(os.join_path(app, 'script.v'), "message := 'after warm cache'\nprintln(message)\n")!
	build(app, 'script', false)
	assert run_built(app, 'script') == 'after warm cache'

	if os.walk_ext(app, '.vh').filter(os.file_name(it).starts_with('mydep_')).len == 0 {
		eprintln('> skipping: this platform did not cache the `mydep` header')
		return
	}
	// A local in the cached generic body must not shadow a project global.
	os.write_file(os.join_path(app, 'main.v'), 'import mydep

__global x = 7

fn main() {
	println(mydep.pick([3, 4]) + x)
}
')!
	build(app, 'main', false)
	assert run_built(app, 'main') == '10'
}
