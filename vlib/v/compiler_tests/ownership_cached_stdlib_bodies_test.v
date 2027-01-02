import os

// A warm build parses the module cache's header instead of the module's sources. The
// bodies in it are still standard library code, which reports no ownership errors.
fn test_ownership_ignores_stdlib_bodies_read_from_the_module_cache() {
	root := os.join_path(os.vtmp_dir(), 'ownership_cached_stdlib_bodies_${os.getpid()}')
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
	// OpenApiDocument.json calls generic functions, so the header keeps its body.
	for name in ['cold', 'warm'] {
		source := os.join_path(root, '${name}.v')
		executable := os.join_path(root, name + if os.user_os() == 'windows' { '.exe' } else { '' })
		os.write_file(source, "import veb

fn main() {
	doc := veb.new_openapi(title: '${name}')!
	println(doc.json(false)!.contains('${name}'))
}
")!
		build := os.exec([@VEXE, '-ownership', '-gc', 'none', '-v', '-o', executable, source])
		assert build.exit_code == 0, build.output
		// The default C compiler on Windows builds without the module cache.
		if name == 'warm' && os.user_os() != 'windows' {
			assert build.output.split_into_lines().any(it.trim_space().starts_with('.vh files:')
				&& it.replace('\\', '/').contains('/veb_')), build.output
		}
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true', run.output
	}
}
