module driver

import crypto.sha256
import os
import time
import v.flat
import v.gen.c as cgen
import v.modulecache
import v.pref

fn test_cached_embedded_inputs_require_current_payload_and_metadata() ! {
	root := os.real_path(os.join_path(os.vtmp_dir(), 'cached_embed_inputs_${os.getpid()}'))
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	entry := os.join_path(root, 'main.v')
	resource := os.join_path(root, 'payload.txt')
	os.write_file(entry, 'fn main() {}\n')!
	os.write_file(resource, 'first')!
	mut state := V3ModuleCacheState{
		manager:        modulecache.new_manager(root, 'embedded-test', true, '', '')
		objects:        {
			'sample': os.join_path(root, 'sample.o')
		}
		module_sources: {
			'sample': [os.join_path(root, 'sample.v')]
		}
	}
	input := 'sample:${resource}'
	mut recorded := {
		'module:sample': 'stable module'
	}
	recorded['external:${input}'] = modulecache.file_signature(resource)
	recorded['external-meta:${input}'] = modulecache.file_metadata_signature(resource)
	recorded['external-sha256:${input}'] = sha256.sum(os.read_bytes(resource)!).hex()
	state.manager.write_cgen([entry], '', recorded, 'unused C', '')!
	mut current := {
		'module:sample': 'stable module'
	}
	v3_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current == recorded
	// Even a same-length edit must not restore historical signatures.
	os.write_file(resource, 'other')!
	current = {
		'module:sample': 'stable module'
	}
	v3_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current.len == 1
	os.rm(resource)!
	v3_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current.len == 1
}

fn test_bundled_native_inputs_require_c_compiler_processing() {
	source := os.real_path(os.join_path(@VEXEROOT, 'thirdparty', 'zstd', 'zstd.c'))
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'zstd': [source]
		}
		native_paths:  {
			source: true
		}
	}
	closure := v3_native_input_closure(&inputs)
	assert closure.unassignable == source
	assert closure.inputs['zstd'] == [source]
	mut state := V3ModuleCacheState{}
	assert !prepare_v3_cache_external_inputs(mut state, &inputs, &closure)
}

fn test_forced_headers_remain_opaque_to_v() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_forced_headers_${os.getpid()}_${time.now().unix_nano()}')
	directory := os.join_path(root, 'vlib', 'forced')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(directory, 'forced.v')
	header := os.join_path(directory, 'forced.h')
	os.write_file(source, 'module forced\n')!
	os.write_file(header, '#define CHILD "nested.h"\n#include CHILD\n')!
	for option in ['-include', '-imacros', '--include', '--imacros'] {
		mut a := flat.FlatAst.new()
		a.add_val(.file, source)
		a.add_val(.module_decl, 'forced')
		a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('${option} @DIR/forced.h') })
		inputs := cgen.cache_native_inputs(&a, root, pref.host_target(), []string{}, map[string]string{}, map[string]bool{})
		assert inputs.user_supplied == ''
		closure := v3_native_input_closure(&inputs)
		assert closure.inputs['__v3_c_flags__'] == [os.real_path(header)]
		assert closure.unassignable == os.real_path(header)
		mut state := V3ModuleCacheState{}
		assert !prepare_v3_cache_external_inputs(mut state, &inputs, &closure)
	}
}

fn prescan_prefs(root string) &pref.Preferences {
	return &pref.Preferences{
		vroot:               @VEXEROOT
		backend:             'c'
		target:              pref.host_target()
		module_search_paths: [root]
	}
}

fn prescan_project(name string) string {
	root := os.join_path(os.vtmp_dir(), 'native_inputs_prescan_${name}_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(os.join_path(root, 'native'), mode: 0o755) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'prescan' }\n") or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'import os\nimport native\n\nfn main() {\n\tprintln(native.value() + os.args.len)\n}\n') or {
		panic(err)
	}
	return root
}

fn test_prescan_finds_a_native_header_of_an_imported_project_module() {
	root := prescan_project('header')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'native.h'), '#define NATIVE_VALUE 1\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native', 'native.v'), 'module native\n\n#include "@VMODROOT/native/native.h"\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
	// The native bridge of a TinyCC dynamic library tracks the header itself.
	assert !v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, true)
}

fn test_prescan_keeps_the_cache_for_programs_without_native_inputs() {
	root := prescan_project('plain')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'native.v'), 'module native\n\n#include <stdio.h>\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert !v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
	// A user search path in the C flags of the build is a native input too.
	assert v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), ['-I', root], false)
}

fn test_source_user_native_input_classifies_directives_like_the_cache() {
	target := pref.host_target()
	file := '/project/main.v'
	no_values := map[string]string{}
	assert cgen.source_user_native_input(file, '#include <stdio.h>\n', @VEXEROOT, target,
		[]string{}, no_values) == none
	assert cgen.source_user_native_input(file, '#include "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"\n',
		@VEXEROOT, target, []string{}, no_values) == none
	assert cgen.source_user_native_input(file, '\t#include "native.h"\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '"native.h"'
	assert cgen.source_user_native_input(file, '#pkgconfig sdl2\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '#pkgconfig sdl2'
	assert cgen.source_user_native_input(file, '#flag -I /project/include\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '/project/include'
	assert cgen.source_user_native_input(file, '#flag -lm\n', @VEXEROOT, target, []string{},
		no_values) == none
	assert cgen.source_user_native_input(file, 'fn main() {\n\ts := "#include \\"x.h\\""\n}\n',
		@VEXEROOT, target, []string{}, no_values) == none
}

fn test_native_input_build_marker_ignores_cache_and_restart_flags() {
	plain := v3_native_input_build_marker_for('/project', ['-o', 'app', 'ide'])
	// The build that restarts without the cache and the next build with the
	// same arguments share the marker.
	assert v3_native_input_build_marker_for('/project', ['-nocache', '-o', 'app', 'ide']) == plain
	assert v3_native_input_build_marker_for('/project', ['-v3-internal-tcc-no-retry', '-o', 'app',
		'ide']) == plain
	assert v3_native_input_build_marker_for('/project', ['-o', 'other', 'ide']) != plain
	assert v3_native_input_build_marker_for('/elsewhere', ['-o', 'app', 'ide']) != plain
}

fn test_prescan_lists_the_subdirectories_a_module_v_mod_names() {
	root := prescan_project('subdirs')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'v.mod'), "Module { name: 'native' subdirs: ['impl'] }\n") or {
		panic(err)
	}
	os.mkdir_all(os.join_path(root, 'native', 'impl')) or { panic(err) }
	os.write_file(os.join_path(root, 'native', 'impl', 'native.h'), '#define NATIVE_VALUE 1\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native', 'impl', 'native.v'), 'module native\n\n#include "@VMODROOT/impl/native.h"\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
}

fn test_marker_stays_while_native_inputs_keep_the_build_uncached() {
	assert !v3_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{})
	assert v3_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		user_supplied: '/project/native.h'
	})
	assert v3_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		module_inputs: {
			'net': ['/v/vlib/net/afunix.h']
		}
		native_paths:  {
			'/v/vlib/net/afunix.h': true
		}
	})
	// Paths that are only recorded, such as embedded files, do not block the cache.
	assert !v3_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		module_inputs: {
			'main': ['/project/data.bin']
		}
	})
}
