module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_strict_native_root = os.join_path(os.vtmp_dir(),
	'fastc_strict_native_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_strict_native_root) or {}
}

fn fastc_strict_native_program(target_headers bool) !string {
	root := os.join_path(fastc_strict_native_root, if target_headers { 'target' } else { 'hosted' })
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	mut entries := {
		'native_variadic':   'native_variadic_argument_entry'
		'optional_callback': 'native_optional_callback_entry'
		'generic_sizeof':    'native_generic_sizeof_entry'
	}
	mut files := {
		'probe_variadic/probe.c.v': $embed_file('testdata/strict_native/native_variadic.vv').to_string().replace_once('module main', 'module probe_variadic').replace_once('\nfn main() {}', '')
		'probe_variadic/sink.h':    $embed_file('testdata/strict_native/variadic_sink.h').to_string()
		'probe_variadic/native.c':  $embed_file('testdata/strict_native/native_variadic.c').to_string()
		'probe_callback/probe.v':   $embed_file('testdata/strict_native/optional_callback.vv').to_string().replace_once('module main', 'module probe_callback').replace_once('\nfn main() {}', '')
		'probe_generic/probe.v':    $embed_file('testdata/strict_native/generic_sizeof.vv').to_string().replace_once('module main', 'module probe_generic').replace_once('\nfn main() {}', '')
		'storage/storage.v':        $embed_file('testdata/strict_native/generic_storage.vv').to_string()
	}
	mut entry_source := 'module main
import probe_variadic
import probe_callback
import probe_generic
'
	mut native_args := [os.join_path(root, 'probe_variadic', 'native.c')]
	if target_headers {
		files['probe_legacy/probe.c.v'] = $embed_file('testdata/strict_native/legacy_alias.vv').to_string().replace_once('module main', 'module probe_legacy').replace_once('\nfn main() {}', '')
		files['probe_legacy/native.c'] = $embed_file('testdata/strict_native/legacy_alias.c').to_string()
		files['dev/port/port.c.v'] = $embed_file('testdata/strict_native/legacy_port.vv').to_string()
		files['probe_layout/probe.v'] = $embed_file('testdata/strict_native/native_layout.vv').to_string().replace_once('module main', 'module probe_layout').replace_once('\nfn main() {}', '')
		files['probe_exported/probe.v'] = $embed_file('testdata/strict_native/exported_root.vv').to_string().replace_once('module main', 'module probe_exported').replace_once('\nfn main() {}', '').replace('import helper', 'import export_helper').replace('helper.step()', 'export_helper.step()')
		files['export_helper/helper.v'] = $embed_file('testdata/strict_native/export_helper.vv').to_string().replace_once('module helper', 'module export_helper')
		files['helper/helper.v'] = $embed_file('testdata/strict_native/retained_helper.vv').to_string()
		entries['legacy_alias'] = 'legacy_alias_entry'
		entries['native_layout'] = 'native_layout_entry'
		entries['exported_root'] = 'native_api'
		entries['markused_root'] = 'helper__retained'
		native_args << os.join_path(root, 'probe_legacy', 'native.c')
		entry_source += '
import probe_legacy
import probe_layout
import probe_exported
import helper
fn main() {}
'
	} else {
		files['collection.c.v'] = $embed_file('testdata/strict_native/collection_fields.vv').to_string().replace_once('fn main()', 'fn probe_collection()')
		files['sort.v'] = $embed_file('testdata/strict_native/sort_comparator.vv').to_string().replace_once('fn main()', 'fn probe_sort()')
		entry_source += '
fn C.getenv(&char) &char
fn main() {
    selected := unsafe { C.getenv(c"FASTC_STRICT_NATIVE_CASE") }
    if selected == unsafe { nil } { panic("missing strict FastC native case") }
    match unsafe { cstring_to_vstring(selected) } {
        "collection_fields" { probe_collection() }
        "sort_comparator" { probe_sort() }
        "all" {
            println("collection_fields")
            probe_collection()
            println("sort_comparator")
            probe_sort()
        }
        else {}
    }
}
'
	}
	files['main.c.v'] = entry_source
	for relative, source in files {
		path := os.join_path(root, relative)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, source)!
	}

	// Select the C caller before V's main so the exported and markused fixtures
	// are still reachable solely from the separate native translation unit.
	mut callers := '#include <stdint.h>\n#include <stdio.h>\n#include <stdlib.h>\n#include <string.h>\n'
	mut dispatch := '__attribute__((constructor)) static void verify_native_case(void) {
    const char *selected = getenv("FASTC_STRICT_NATIVE_CASE");
    if (!selected) abort();
    const int run_all = strcmp(selected, "all") == 0;
'
	for name, entry in entries {
		callers += 'extern int32_t ${entry}(void);\n'
		dispatch += '    if (run_all || strcmp(selected, "${name}") == 0) {
        if (${entry}() != 42) {
            fputs("strict FastC native case failed: ${name}\\n", stderr);
            abort();
        }
        if (!run_all) return;
    }
'
	}
	dispatch += '    if (run_all) return;\n'
	if target_headers {
		dispatch += '    abort();\n'
	} else {
		dispatch += '    if (strcmp(selected, "collection_fields") != 0 &&
        strcmp(selected, "sort_comparator") != 0) abort();
'
	}
	driver := os.join_path(root, 'native_entries.c')
	os.write_file(driver, callers + dispatch + '}\n')!
	native_args << driver

	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.target = pref.host_target()
	prefs.target_libc_headers = target_headers
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	mut c_source := generate_files([root], prefs)!
	if !target_headers {
		c_source += '\nsize_t alias_map_value_size(void *value) { return ((map *)value)->data->value_bytes; }\n'
	}
	generated := os.join_path(root, 'program.c')
	os.write_file(generated, c_source)!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-Werror=implicit-function-declaration',
		generated, ...native_args, '-o', program])
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_strict_native_program(program string, name string) string {
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_STRICT_NATIVE_CASE': name
	})
	assert run.exit_code == 0, '${name} (${program}): ${run.output}'
	return run.output
}

fn run_fastc_strict_native_case(name string, target_headers bool) {
	program := fastc_strict_native_program(target_headers) or { panic(err) }
	if os.getenv('VTEST_ONLY_FN') != '' {
		output := run_fastc_strict_native_program(program, name)
		if name in ['collection_fields', 'sort_comparator'] {
			assert output.trim_space() == '42', output
		}
		return
	}
	completion := '${program}.passed'
	if os.is_file(completion) {
		return
	}
	// The native entries use local state or reset their probe-specific C counters.
	output := run_fastc_strict_native_program(program, 'all')
	if !target_headers {
		assert output.trim_space().split_into_lines() == ['collection_fields', '42', 'sort_comparator',
			'42'], output
	}
	os.write_file(completion, '') or { panic(err) }
}

fn fastc_strict_native_c_source(target_headers bool) string {
	program := fastc_strict_native_program(target_headers) or { panic(err) }
	return os.read_file(os.join_path(os.dir(program), 'program.c')) or { panic(err) }
}

fn test_fastc_collection_field_defaults_preserve_storage_width() {
	$if macos || linux {
		run_fastc_strict_native_case('collection_fields', false)
	}
}

// The generated comparator must return the platform-width V int via FnSortCB.
fn test_fastc_sort_comparator_returns_the_platform_int() {
	$if macos || linux {
		c_source := fastc_strict_native_c_source(false)
		assert c_source.contains('${fastc_platform_int_c_type} v_fastc_sort_Item_'), c_source
		run_fastc_strict_native_case('sort_comparator', false)
	}
}

fn test_fastc_target_layout_operators_and_hex_token_boundaries_execute() {
	$if macos || linux {
		run_fastc_strict_native_case('native_layout', true)
	}
}

fn test_fastc_native_variadic_arguments_preserve_borrowed_pointer_calls() {
	$if macos || linux {
		for target_headers in [false, true] {
			run_fastc_strict_native_case('native_variadic', target_headers)
		}
	}
}

fn test_fastc_optional_callback_alias_parameters_and_nested_fields_execute() {
	$if macos || linux {
		for target_headers in [false, true] {
			run_fastc_strict_native_case('optional_callback', target_headers)
		}
	}
}

fn test_fastc_imported_mutable_generic_array_sizeof_instances_execute() {
	$if macos || linux {
		for target_headers in [false, true] {
			c_source := fastc_strict_native_c_source(target_headers)
			assert !c_source.contains('sizeof(T)'), c_source
			for specialization, element in {
				'storage__reserve_mono_u16':                     'u16'
				'storage__reserve_mono_probe_generic__Item_ptr': 'probe_generic__Item*'
			} {
				signature := '\nOption ${specialization}('
				start := c_source.last_index(signature) or { panic('missing ${specialization}') }
				body := c_source[start..].all_before('\n}')
				assert body.contains('sizeof(${element})'), body
			}
			run_fastc_strict_native_case('generic_sizeof', target_headers)
		}
	}
}

fn test_fastc_legacy_native_alias_preserves_v_width_and_borrowed_storage() {
	$if macos || linux {
		c_source := fastc_strict_native_c_source(true)
		assert c_source.contains('dev__port__send('), c_source
		run_fastc_strict_native_case('legacy_alias', true)
	}
}

fn test_fastc_exported_entry_retains_transitive_private_helpers() {
	$if macos || linux {
		run_fastc_strict_native_case('exported_root', true)
	}
}

fn test_fastc_markused_entry_retains_native_symbol_and_private_callees() {
	$if macos || linux {
		run_fastc_strict_native_case('markused_root', true)
	}
}
