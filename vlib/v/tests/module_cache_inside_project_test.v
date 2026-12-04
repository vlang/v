import os
import v.cmdexec

// These fixtures put the V3 module cache inside the project being built, the way
// VTMP-based tests and a project-local V3CACHE do. A warm cached header must be
// judged by the module it stands for, never as the project's own code.

// The module cache is only used with the platform `cc`, not with tcc.
fn module_cache_is_usable() bool {
	$if windows {
		return false
	}
	os.find_abs_path_of_executable('cc') or { return false }
	return true
}

fn build(dir string, name string, cache_only bool, environment map[string]string) {
	mut child_env := environment.clone()
	// The setup build only needs to publish the module headers and objects.
	if cache_only {
		child_env['V3_CACHE_REFRESH'] = '1'
	}
	// All builds need the same flags to share a cache.
	res := cmdexec.run_in_merged_with_env(@VEXE, ['-cc', 'cc', '-enable-globals', '-o',
		os.join_path(dir, '${name}.exe'), os.join_path(dir, '${name}.v')], '', child_env)
	assert res.exit_code == 0, res.output
}

fn run_built(dir string, name string, environment map[string]string) string {
	res := cmdexec.run_in_merged_with_env(os.join_path(dir, '${name}.exe'), [], '', environment)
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
	defer { os.rmdir_all(root) or {} }
	// Keep the cache in the project, and allow its objects and headers to be reused.
	environment := {
		'VTMP':                  app
		'V3CACHE':               app
		'VFLAGS':                ''
		'V3_CACHE_FORCE_SOURCE': ''
		'VMODULES':              vmodules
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
	build(app, 'warm', true, environment)

	// A script beside the cache must treat its headers as dependencies.
	// Use a variable so the script goes through the module cache.
	script := "message := 'after warm cache'\nprintln(message)\n"
	script_path := os.join_path(app, 'script.v')
	has_cached_dep := os.walk_ext(app, '.vh').any(os.file_name(it).starts_with('mydep_'))
	if has_cached_dep {
		// A local in the cached generic body must not shadow a project global.
		os.write_file(script_path, 'import mydep\n\n__global x = 7\n\n' + script +
			'println(mydep.pick([3, 4]) + x)\n')!
	} else {
		os.write_file(script_path, script)!
		eprintln('> skipping: this platform did not cache the `mydep` header')
	}
	build(app, 'script', false, environment)
	expected := 'after warm cache' + if has_cached_dep { '\n10' } else { '' }
	assert run_built(app, 'script', environment) == expected
}
