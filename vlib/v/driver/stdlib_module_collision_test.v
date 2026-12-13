module driver

import os
import v.parser
import v.pref

fn test_nested_module_does_not_shadow_stdlib_dependencies() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_stdlib_module_collision_' + os.getpid().str())
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	vroot := os.join_path(root, 'toolchain')
	vlib := os.join_path(vroot, 'vlib')
	stdlib_io := os.join_path(vlib, 'io')
	binary_dir := os.join_path(vlib, 'encoding', 'binary')
	project := os.join_path(root, 'repro')
	local_io := os.join_path(project, 'io')
	override_root := os.join_path(root, 'override')
	override_io := os.join_path(override_root, 'io')
	for dir in [stdlib_io, binary_dir, local_io, override_io] {
		os.mkdir_all(dir)!
	}
	stdlib_file := os.join_path(stdlib_io, 'io.v')
	reader := os.join_path(local_io, 'reader.v')
	main_file := os.join_path(project, 'main.v')
	binary_file := os.join_path(binary_dir, 'binary.v')
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'repro' }\n")!
	os.write_file(stdlib_file, 'module io\n')!
	os.write_file(reader, 'module io\nimport encoding.binary\n')!
	os.write_file(main_file, 'module main\nimport repro.io\n')!
	os.write_file(binary_file, 'module binary\nimport io\n')!
	os.write_file(os.join_path(override_io, 'io.v'), 'module io\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = vroot
	prefs.module_search_paths = [vlib]
	mut cache := map[string]V3ImportResolution{}

	// The application's short import is intentionally local, but a dotted
	// import of that same directory must not claim the standard module's name.
	assert resolve_project_or_pref_module_path_cached(prefs, 'io', main_file, project, mut
		cache) == local_io
	assert import_module_identity_with_path_cache(prefs, 'repro.io', main_file, project,
		local_io, mut cache) == 'repro.io'
	assert resolve_project_or_pref_module_path_cached(prefs, 'io', binary_file, project, mut
		cache) == stdlib_io
	assert import_module_identity_with_path_cache(prefs, 'encoding.binary', main_file,
		project, binary_dir, mut cache) == 'binary'

	// A standard-library importer still honors explicit global search roots.
	prefs.module_search_paths = [override_root, vlib]
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'io', binary_file, project, mut
		cache) == override_io
	assert resolve_project_or_pref_module_path_cached(prefs, 'io', main_file, project, mut
		cache) == local_io

	// A module test imports encoding.binary rather than io directly. Qualify
	// its initial module before seeding the names of already-parsed modules.
	prefs.module_search_paths = [vlib]
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_files([reader])
	imports := imports_from_files(mut a, [reader])
	assert 'io' !in imports
	canonicalize_colliding_initial_modules(mut a, prefs, [reader], imports)
	mut parsed_modules := map[string]bool{}
	mut identity_dirs := map[string]string{}
	mut dir_identities := map[string]string{}
	seed_initial_modules(mut a, [reader], imports, mut parsed_modules, mut identity_dirs, mut
		dir_identities)
	assert parsed_modules['repro.io']
	assert !parsed_modules['io']
	assert identity_dirs['repro.io'] == os.real_path(local_io)

	// An explicit short import of the project module resolves to the same
	// directory, so the initial file keeps that name instead of gaining a second
	// identity that would load its files twice.
	mut imported_parser := parser.Parser.new(prefs)
	mut imported_ast := imported_parser.parse_files([reader])
	canonicalize_colliding_initial_modules(mut imported_ast, prefs, [reader], {
		'io': true
	})
	mut imported_modules := map[string]bool{}
	mut imported_identity_dirs := map[string]string{}
	mut imported_dir_identities := map[string]string{}
	seed_initial_modules(mut imported_ast, [reader], {
		'io': true
	}, mut imported_modules, mut imported_identity_dirs, mut imported_dir_identities)
	assert imported_identity_dirs['io'] == os.real_path(local_io)
	assert 'repro.io' !in imported_identity_dirs
	assert !imported_modules['repro.io']

	// The standard module itself keeps the short name.
	mut stdlib_parser := parser.Parser.new(prefs)
	mut stdlib_ast := stdlib_parser.parse_files([stdlib_file])
	canonicalize_colliding_initial_modules(mut stdlib_ast, prefs, [stdlib_file], map[string]bool{})
	mut stdlib_modules := map[string]bool{}
	mut stdlib_identity_dirs := map[string]string{}
	mut stdlib_dir_identities := map[string]string{}
	seed_initial_modules(mut stdlib_ast, [stdlib_file], map[string]bool{}, mut stdlib_modules,
		mut stdlib_identity_dirs, mut stdlib_dir_identities)
	assert stdlib_modules['io']

	// A second spelling of the same physical module is not a collision.
	alias_root := os.join_path(root, 'alias')
	os.mkdir_all(alias_root)!
	alias_io := os.join_path(alias_root, 'io')
	os.symlink(stdlib_io, alias_io) or { return }
	prefs.module_search_paths = [vlib]
	cache.clear()
	assert import_module_identity_with_path_cache(prefs, 'alias.io', '', '', alias_io, mut
		cache) == 'io'
}
