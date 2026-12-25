module brotli

import os
import v.cmdexec

const brotli_test_libraries_available = is_available()

fn skip_without_brotli() bool {
	if brotli_test_libraries_available {
		return false
	}
	eprintln('skipping compress.brotli tests; libbrotli is not available')
	return true
}

struct BrotliTestCallbackSink {
mut:
	data  []u8
	calls int
}

fn collect_brotli_test_chunk(chunk []u8, userdata voidptr) int {
	mut sink := unsafe { &BrotliTestCallbackSink(userdata) }
	sink.data << chunk
	sink.calls++
	return chunk.len
}

fn abort_brotli_test_chunk(_ []u8, userdata voidptr) int {
	mut sink := unsafe { &BrotliTestCallbackSink(userdata) }
	sink.calls++
	return 0
}

fn test_brotli_roundtrip_text() {
	if skip_without_brotli() {
		return
	}
	data := 'Hello Brotli! '.repeat(1000).bytes()
	compressed := compress(data, mode: .text, quality: 5)!
	assert compressed.len < data.len
	decompressed := decompress(compressed)!
	assert decompressed == data
}

fn test_brotli_roundtrip_empty() {
	if skip_without_brotli() {
		return
	}
	data := []u8{}
	compressed := compress(data)!
	decompressed := decompress(compressed)!
	assert decompressed == data
}

fn test_brotli_roundtrip_binary() {
	if skip_without_brotli() {
		return
	}
	data := []u8{len: 4096, init: u8(index * 31 + (index >> 2))}
	compressed := compress(data, quality: 3)!
	decompressed := decompress(compressed)!
	assert decompressed == data
}

fn test_brotli_callback_full_decode_and_abort() {
	if skip_without_brotli() {
		return
	}
	block := 'callback output '.repeat(128).bytes()
	data := block.repeat(64)
	compressed := compress(data, quality: 4)!
	mut full := BrotliTestCallbackSink{
		data: []u8{cap: data.len}
	}
	defer {
		// The sink owns the collected bytes.
		unsafe { full.data.free() }
	}
	count := decompress_with_callback(compressed, collect_brotli_test_chunk, voidptr(&full))!
	assert count == data.len
	assert full.data == data
	assert full.calls > 1

	mut aborted := BrotliTestCallbackSink{}
	partial_count := decompress_with_callback(compressed, abort_brotli_test_chunk,
		voidptr(&aborted))!
	assert partial_count == 0
	assert aborted.calls == 1
}

fn test_brotli_decompress_bounded() {
	if skip_without_brotli() {
		return
	}
	data := []u8{len: 1 << 20}
	compressed := compress(data, quality: 5)!
	exact := decompress_bounded(compressed, data.len)!
	assert exact == data
	over_limit := decompress_bounded(compressed, data.len - 1) or {
		assert err.msg().contains('exceeds the limit')
		[]u8{}
	}
	assert over_limit.len == 0
	zero_limit := decompress_bounded(compressed, 0) or {
		assert err.msg().contains('exceeds the limit')
		[]u8{}
	}
	assert zero_limit.len == 0
	negative_limit := decompress_bounded(compressed, -1) or {
		assert err.msg().contains('must not be negative')
		[]u8{}
	}
	assert negative_limit.len == 0
	empty_compressed := compress([]u8{})!
	empty := decompress_bounded(empty_compressed, 0)!
	assert empty.len == 0
}

fn test_brotli_invalid_params() {
	if skip_without_brotli() {
		return
	}
	compress('bad params'.bytes(), quality: 12) or {
		assert err.msg() == 'brotli: quality must be between 0 and 11'
		return
	}
	assert false
}

fn test_brotli_invalid_stream() {
	if skip_without_brotli() {
		return
	}
	decompress('not brotli'.bytes()) or {
		assert err.msg().starts_with('brotli:')
		return
	}
	assert false
}

fn start_msan_linkage_probe(root string) ![]thread os.Result {
	mut jobs := []thread os.Result{}
	if !brotli_test_libraries_available {
		eprintln('skipping compress.brotli MSan linkage test; libbrotli is not available')
		return jobs
	}
	compiler := os.find_abs_path_of_executable('clang') or { return jobs }
	os.mkdir_all(root)!
	header := os.join_path(root, 'runtime.h')
	os.write_file(header, '#include <stddef.h>\nvoid __msan_unpoison(const volatile void *ptr, size_t len);\n' +
		'int brotli_msan_calls(void);\nint brotli_msan_exported(void);\n')!
	runtime := os.join_path(root, 'runtime.c')
	// Older glibc headers expose RTLD_DEFAULT only with GNU extensions enabled.
	os.write_file(runtime, '#define _GNU_SOURCE 1\n#include "runtime.h"\n#include <dlfcn.h>\nstatic int calls;\n' +
		'__attribute__((visibility("hidden"))) void __msan_unpoison(const volatile void *ptr, size_t len) { if (ptr && len) calls++; }\n' +
		'int brotli_msan_calls(void) { return calls; }\n' +
		'int brotli_msan_exported(void) { return dlsym(RTLD_DEFAULT, "__msan_unpoison") != NULL; }\n')!
	source := os.join_path(root, 'probe.c.v')
	os.write_file(source, 'module main\nimport compress.brotli\n#flag "${runtime}"\n#include "${header}"\n' +
		'fn C.brotli_msan_calls() int\nfn C.brotli_msan_exported() int\n' +
		'fn main() {\n data := "unexported sanitizer runtime".bytes()\n' +
		' encoded := brotli.compress(data)!\n decoded := brotli.decompress(encoded)!\n' +
		' assert decoded == data\n assert C.brotli_msan_calls() >= 2\n' +
		' assert C.brotli_msan_exported() == 0\n}\n')!
	// Exercise the feature-selected linkage on hosts without a MemorySanitizer
	// runtime. The hidden mock deliberately cannot be found using dlsym.
	jobs << spawn cmdexec.run_in_merged_with_env(@VEXE, ['-cc', compiler, '-nocache', '-gc', 'none',
		'-cflags', '-D__has_feature(x)=x -Dmemory_sanitizer=1 -Wno-builtin-macro-redefined', 'run',
		source], @VEXEROOT, {
		'VFLAGS': ''
	})
	return jobs
}

// Keep Clang as the normal regression compiler; constrained CI can select
// the bundled TinyCC to exercise the same module cache contract.
fn module_cache_test_compiler() ?string {
	selected := os.getenv('V_BROTLI_MODULE_CACHE_TEST_CC')
	if selected != '' {
		return selected
	}
	return os.find_abs_path_of_executable('clang') or { return none }
}

fn module_cache_test_objects(cache string) []string {
	mut objects := []string{}
	for path in os.walk_ext(cache, '.o') {
		name := os.file_name(path)
		// macOS also caches generated program units, which can differ between
		// cold and warm builds without invalidating any imported module.
		if !name.starts_with('program_prefix_') && !name.starts_with('program_main_') {
			objects << path
		}
	}
	objects.sort()
	return objects
}

fn test_module_cache_objects_ignore_program_units() ! {
	root := os.join_path(os.vtmp_dir(), 'brotli_cache_objects_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'module_first.o')
	second := os.join_path(root, 'module_second.o')
	os.write_file(first, '')!
	os.write_file(os.join_path(root, 'program_main_cold.o'), '')!
	objects := module_cache_test_objects(root)
	assert objects == [first]
	os.write_file(os.join_path(root, 'program_main_warm.o'), '')!
	os.write_file(os.join_path(root, 'program_prefix_warm.o'), '')!
	assert module_cache_test_objects(root) == objects
	// A different module object must still fail the reuse check, even when
	// the number of module objects stays the same.
	os.rm(first)!
	os.write_file(second, '')!
	assert module_cache_test_objects(root) != objects
}

fn test_brotli_msan_linkage_and_web_import_module_cache() ! {
	$if !linux && !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'brotli_web_cache_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// The hidden MSan runtime uses -nocache and its own source directory.
	// Join it before cleanup even when a cache check fails or is skipped.
	msan := start_msan_linkage_probe(os.join_path(root, 'msan'))!
	defer {
		for result in msan.wait() {
			assert result.exit_code == 0, result.output
		}
	}
	compiler := module_cache_test_compiler() or { return }
	cache := os.join_path(root, 'cache')
	environment := {
		'VFLAGS':         ''
		'V3CACHE':        cache
		'V3_CACHE_TRACE': '1'
	}
	// Populate and verify the shared HTTP cache before building its dependents.
	check_web_module_cache(root, compiler, environment, {
		'net.http': 'http.Request'
	})!
	check_web_module_cache(root, compiler, environment, {
		'net.websocket': 'websocket.Client'
		'veb':           'veb.Context'
	})!
}

fn check_web_module_cache(root string, compiler string, environment map[string]string, modules map[string]string) ! {
	names := modules.keys()
	mut programs := []string{}
	for module_name in names {
		type_name := modules[module_name]
		program := os.join_path(root, module_name.replace('.', '_'))
		programs << program
		// net.http already depends on Brotli. Link the unpoison helper in both builds
		// and exercise it when the optional runtime libraries are installed.
		program_source := if module_name == 'net.http' {
			'import ${module_name}
import compress.brotli

fn main() {
	if brotli.is_available() {
		encoded := brotli.compress([]u8{}, brotli.CompressParams{})!
		assert brotli.decompress(encoded, brotli.DecompressParams{})!.len == 0
	}
	println(sizeof(${type_name}) > 0)
}
'
		} else {
			'import ${module_name}\nfn main() { println(sizeof(${type_name}) > 0) }\n'
		}
		os.write_file(program + '.v', program_source)!
	}
	mut cached_objects := []string{}
	for build in 0 .. 2 {
		mut workers := []thread os.Result{}
		for program in programs {
			workers << spawn cmdexec.run_in_merged_with_env(@VEXE, ['-cc', compiler, '-o', program,
				program + '.v'], @VEXEROOT, environment)
		}
		// Inspect the cache only after all writers have finished.
		results := workers.wait()
		objects := module_cache_test_objects(environment['V3CACHE'])
		for i, result in results {
			module_name := names[i]
			assert result.exit_code == 0, '${module_name}: ${result.output}'
			assert !result.output.contains('module cache fallback'), result.output
			if build == 0 {
				module_object_prefix := modules[module_name].all_before('.') + '_'
				assert objects.any(os.file_name(it).starts_with(module_object_prefix)), '${module_name}: no object for the imported module was cached: ${result.output}'
				if module_name == 'net.http' {
					assert objects.any(os.file_name(it).starts_with('brotli_')), 'Brotli module was not cached: ${result.output}'
				}
			}
			run := cmdexec.run(programs[i], [])
			assert run.exit_code == 0, run.output
			assert run.output == 'true\n', run.output
		}
		if build == 0 {
			cached_objects = objects.clone()
		} else {
			assert objects == cached_objects, '${names}: cached module objects changed'
		}
	}
}
