module main

import os
import rand

// A dependency can ship alternative implementations for several backends.
// The snapshot is type-checked as C, so only the C family may be copied;
// otherwise `*.wasm.v` and `*.c.v` become duplicate project declarations.
fn test_project_sources_match_the_c_host_backend_family() {
	directory := os.join_path(os.vtmp_dir(), 'vverify_backend_family_test_${rand.uuid_v4()}')
	os.mkdir_all(directory) or { panic(err) }
	defer {
		os.rmdir_all(directory) or {}
	}
	dependency := os.join_path(directory, 'backendfiles')
	os.mkdir_all(dependency) or { panic(err) }
	os.write_file(os.join_path(dependency, 'backendfiles.v'),
		'module backendfiles\npub fn helper(x u32) u32 { return x }') or { panic(err) }
	os.write_file(os.join_path(dependency, 'backendfiles.wasm.v'),
		'module backendfiles\npub fn read(x u32) u32 { return x }') or { panic(err) }
	os.write_file(os.join_path(dependency, 'backendfiles.c.v'),
		'module backendfiles\npub fn read(x u32) u32 { return x }') or { panic(err) }
	path := os.join_path(directory, 'client.v')
	os.write_file(path, 'import backendfiles\nfn use(x u32) u32 { return backendfiles.read(x) }') or {
		panic(err)
	}
	project := load_verification_project([path]) or { panic(err) }
	mut names := []string{}
	for source in project.inputs() {
		names << os.file_name(source.file)
	}
	assert 'backendfiles.c.v' in names
	assert 'backendfiles.wasm.v' !in names
}

fn test_c_backend_selection_applies_to_root_paths() {
	dir := os.join_path(os.vtmp_dir(), 'vverify_roots_${rand.uuid_v4()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	for suffix in ['c', 'wasm', 'native', 'js'] {
		file := os.join_path(dir, 'root.${suffix}.v')
		os.write_file(file, 'module main\nfn read() u32 { return 1 }') or { panic(err) }
		if suffix != 'c' {
			if _ := load_verification_project([file]) {
				assert false, 'unexpected host C input ${file}'
			} else {
				assert err.msg().contains('not selected by the host C backend')
			}
		}
	}
	project := load_verification_project([dir]) or { panic(err) }
	assert project.inputs().len == 1
	assert os.file_name(project.inputs()[0].file) == 'root.c.v'
}
