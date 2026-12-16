import os
import v.tests.testdata.module_cache_helpers { SavedEnv, assert_reused_modules, module_cache_asan_runtime_flags, module_cache_no_gc_flags, module_objects, new_project, parsed_source_files, pin_module_cache, save_env }

// Runtime reflection reparses original declarations and reuses eligible objects.

const reflection_runtime_env = 'fn C.getenv(const_name &char) &char

fn runtime_env(name &char) ?string {
	value := C.getenv(name)
	if isnil(value) {
		return none
	}
	// Copy the non-null string returned by libc into a V string.
	return unsafe { cstring_to_vstring(value) }
}
'

fn run_cached_program(main_file string) string {
	res := os.exec([@VEXE, '-cc', 'clang', ...module_cache_no_gc_flags(), '-show-timings',
		'-no-retry-compilation', 'run', main_file])
	assert res.exit_code == 0, res.output
	return res.output
}

fn test_cached_reflection_preserves_caller_environment() {
	$if !linux && !macos {
		return
	}
	root := new_project('module_cache_reflection_environment')
	mut saved := pin_module_cache(os.join_path(root, 'cache'))
	saved << save_env('VMODULES')
	defer {
		for env in saved {
			env.restore()
		}
		os.rmdir_all(root) or {}
	}
	os.unsetenv('V3_CACHE_TRACE')
	modules := os.join_path(root, 'modules')
	listed := os.join_path(modules, 'listed')
	os.mkdir_all(listed)!
	listed_file := os.join_path(listed, 'listed.v')
	os.cp(os.join_path(@VEXEROOT, 'vlib/v/tests/testdata/cached_reflection/listed.vv'), listed_file)!
	mtime := os.file_last_mod_unix(listed_file) - 5
	os.utime(listed_file, mtime, mtime)!
	os.setenv('VMODULES', modules, true)
	main_file := os.join_path(root, 'main.c.v')
	uncached_exe := os.join_path(root, 'uncached')
	trace_file := os.join_path(root, 'reflection.trace')
	program := 'import listed
import v.reflection

${reflection_runtime_env}
fn main() {
	f := reflection.get_funcs().filter(it.name == "all_after_last")[0]
	assert reflection.get_string_by_idx(f.file_idx).ends_with("string.v")
	assert listed.marker() == 1
	assert reflection.get_funcs().filter(it.name == "only_listed" && it.mod_name == "listed").len == 1
	assert arguments()[1..] == ["program-argument"]
	println("compile:" + $env("V3_CACHE_FORCE_SOURCE"))
	if value := runtime_env(c"V3_CACHE_FORCE_SOURCE") {
		println("runtime:set:" + value)
	} else {
		println("runtime:unset")
	}
}
'
	runtime_flags := module_cache_asan_runtime_flags()
	for i, flags in [([]string{}), ['-cc', 'cc']] {
		os.write_file(main_file, program)!
		os.setenv('V3CACHE', os.join_path(root, 'cache${i}'), true)
		for ci, caller in [SavedEnv{ name: 'V3_CACHE_FORCE_SOURCE' },
			SavedEnv{ name: 'V3_CACHE_FORCE_SOURCE', present: true },
			SavedEnv{ name: 'V3_CACHE_FORCE_SOURCE', present: true, value: 'caller-value' },
			SavedEnv{ name: 'V3_CACHE_FORCE_SOURCE', present: true, value: '1' }] {
			caller.restore()
			// Exercise function listing after two edits with a warm module cache.
			edited := ci in [1, 2]
			if edited {
				os.write_file(main_file, program + '\npub fn added_${ci}() {}\n')!
			}
			expected := 'compile:${caller.value}\nruntime:' + if caller.present {
				'set:${caller.value}'
			} else {
				'unset'
			}
			// The unset and explicitly empty cases have the same compile-time
			// value. Run their shared reference under both environments.
			if i == 0 {
				uncached := if ci == 1 {
					os.exec([uncached_exe, 'program-argument'])
				} else {
					os.exec([@VEXE, '-nocache', '-o', uncached_exe, 'run', main_file, 'program-argument'])
				}
				assert uncached.exit_code == 0, uncached.output
				assert uncached.output.trim_space() == expected, uncached.output
			}
			trace_enabled := ci == 0 || edited
			mut cached_args := if trace_enabled {
				['/bin/sh', '-c', 'V3_CACHE_TRACE=1 exec "$@" 2>"$0"', trace_file, @VEXE]
			} else {
				[@VEXE]
			}
			cached_args << flags
			cached_args << runtime_flags
			cached_args << ['run', main_file, 'program-argument']
			// Each compiler keeps its cache as the caller environment changes.
			cached := os.exec(cached_args)
			trace := if trace_enabled { os.read_file(trace_file)! } else { '' }
			assert cached.exit_code == 0, '${cached.output}\n${trace}'
			// Native object cache tracing also writes diagnostics to stdout.
			output := if trace_enabled {
				cached.output.split_into_lines().filter(!it.starts_with('  C object cache ')).join('\n')
			} else {
				cached.output
			}
			assert output.trim_space() == expected, cached.output
			if trace_enabled {
				assert trace.contains('runtime reflection needs the original source-file metadata'), trace
			}
			if edited {
				if _, left_out := trace.split_once('V3 cached declarations: left out ') {
					assert left_out.all_before(' functions').int() <= 0, trace
				}
			}
		}
	}
}

fn test_incremental_program_reuses_shared_literals_and_keeps_new_literals() {
	$if !macos {
		return
	}
	os.find_abs_path_of_executable('clang') or { return }
	root := new_project('module_cache_reuse_incremental_literals')
	saved := pin_module_cache(os.join_path(root, 'cache'))
	defer {
		for env in saved {
			env.restore()
		}
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	os.write_file(main_file, 'fn main() { shared := "shared"; assert shared.len == 6; println(shared); println("first") }') or {
		panic(err)
	}
	cold := run_cached_program(main_file)
	assert parsed_source_files(cold) > 1, cold
	assert cold.contains('shared\nfirst\n'), cold
	os.write_file(main_file, 'fn main() { shared := "shared"; assert shared.len == 6; println(shared); println("second") }') or {
		panic(err)
	}
	warm := run_cached_program(main_file)
	assert_reused_modules(warm)
	assert warm.contains('cgen (incremental)'), warm
	assert warm.contains('shared\nsecond\n'), warm
	repeated := run_cached_program(main_file)
	assert_reused_modules(repeated)
	assert repeated.contains('cgen (cached)'), repeated
	assert repeated.contains('shared\nsecond\n'), repeated
}

fn test_cached_reflection_retry_preserves_source_locations_and_caller_environment() {
	$if windows {
		return
	}
	os.find_abs_path_of_executable('clang') or { return }
	root := new_project('module_cache_reuse_reflection_environment')
	mut saved := pin_module_cache(os.join_path(root, 'cache'))
	saved << save_env('V_MODULE_CACHE_REUSE_CALLER_ENV')
	defer {
		for env in saved {
			env.restore()
		}
		os.rmdir_all(root) or {}
	}
	os.setenv('V_MODULE_CACHE_REUSE_CALLER_ENV', 'caller-env', true)
	main_file := os.join_path(root, 'main.c.v')
	program := 'import v.reflection

${reflection_runtime_env}
const private_value = \$env("V3_INTERNAL_CACHE_FORCE_SOURCE")
const caller_value = \$env("V3_CACHE_FORCE_SOURCE")
const ordinary_value = \$env("V_MODULE_CACHE_REUSE_CALLER_ENV")
const trace_value = \$env("V3_CACHE_TRACE")
fn main() {
	file_idx := reflection.get_funcs().filter(it.name == "all_after_last")[0].file_idx
	println("CACHE_ENV reflection=" + reflection.get_string_by_idx(file_idx).ends_with("string.v").str())
	private_env := runtime_env(c"V3_INTERNAL_CACHE_FORCE_SOURCE")
	caller_env := runtime_env(c"V3_CACHE_FORCE_SOURCE")
	ordinary_env := runtime_env(c"V_MODULE_CACHE_REUSE_CALLER_ENV") or { "" }
	trace_env := runtime_env(c"V3_CACHE_TRACE") or { "" }
	println("CACHE_ENV private compile=[" + private_value + "]")
	println("CACHE_ENV private runtime=[" + (private_env or { "" }) + "]")
	println("CACHE_ENV private present=" + (private_env != none).str())
	println("CACHE_ENV caller compile=[" + caller_value + "]")
	println("CACHE_ENV caller runtime=[" + (caller_env or { "" }) + "]")
	println("CACHE_ENV caller present=" + (caller_env != none).str())
	println("CACHE_ENV ordinary compile=[" + ordinary_value + "]")
	println("CACHE_ENV ordinary runtime=[" + ordinary_env + "]")
	println("CACHE_ENV trace compile=[" + trace_value + "]")
	println("CACHE_ENV trace runtime=[" + trace_env + "]")
}
'
	os.write_file(main_file, program) or { panic(err) }
	cold := run_cached_program(main_file)
	assert_reflection_retry_environment(cold, none)
	objects := module_objects(root)
	assert objects.len > 0
	object_times := objects.map(os.file_last_mod_unix(it))
	mut object_contents := map[string][]u8{}
	for object in objects {
		object_contents[object] = os.read_bytes(object) or { panic(err) }
	}
	changed := program.replace('fn main() {', 'fn suffix() string { return "string.v" }\nfn main() {')
		.replace('ends_with("string.v")', 'ends_with(suffix())')
	os.write_file(main_file, changed) or { panic(err) }
	for caller_value in [?string(none), ?string('caller-control')] {
		if value := caller_value {
			os.setenv('V3_CACHE_FORCE_SOURCE', value, true)
		}
		warm := run_cached_program(main_file)
		assert_reflection_retry_environment(warm, caller_value)
		assert module_objects(root) == objects
		assert objects.map(os.file_last_mod_unix(it)) == object_times
		for object in objects {
			current := os.read_bytes(object) or { panic(err) }
			assert current == object_contents[object]
		}
	}
}

fn assert_reflection_retry_environment(output string, caller_value ?string) {
	expected_caller := caller_value or { '' }
	caller_present := caller_value != none
	expected := ['CACHE_ENV reflection=true', 'CACHE_ENV private compile=[]',
		'CACHE_ENV private runtime=[]', 'CACHE_ENV private present=false',
		'CACHE_ENV caller compile=[${expected_caller}]',
		'CACHE_ENV caller runtime=[${expected_caller}]', 'CACHE_ENV caller present=${caller_present}',
		'CACHE_ENV ordinary compile=[caller-env]', 'CACHE_ENV ordinary runtime=[caller-env]',
		'CACHE_ENV trace compile=[1]', 'CACHE_ENV trace runtime=[1]']
	assert output.count('runtime reflection needs the original source-file metadata') == 1, output
	assert parsed_source_files(output) > 1, output
	assert output.split_into_lines().filter(it.starts_with('CACHE_ENV ')) == expected, output
}
