module driver

import os
import time
import v.cmdexec
import v.modulecache
import v.pref

fn test_c_flags_after_preprocessing_drop_macros_and_folders_of_headers() {
	assert c_flags_after_preprocessing([])? == []
	assert c_flags_after_preprocessing(['-std=gnu11', '-fPIC', '-w', '-O2', '-pthread'])? == [
		'-std=gnu11',
		'-fPIC',
		'-w',
		'-O2',
		'-pthread',
	]
	assert c_flags_after_preprocessing(['-DA=1', '-D', 'B', '-UC', '-U', 'D', '-Ia', '-I', 'b',
		'-isystem', 'c', '-isystemd', '-iquote', 'e', '-iquotef', '-idirafter', 'g', '-Og'])? == ['-Og']
	// The operand of a flag is not a flag.
	assert c_flags_after_preprocessing(['-target', '-D', '-arch', '-I', '-mllvm', '-E', '-isysroot',
		'-include'])? == ['-target', '-D', '-arch', '-I', '-mllvm', '-E', '-isysroot', '-include']
	assert c_flags_after_preprocessing(['-D', '-include', '-g'])? == ['-g']
	for flag in ['@flags.rsp', '-Wp,-DA', '-Xpreprocessor', '-Xclang', '-include', '-includea.h',
		'-imacros', '-include-pch', '-fmodules', '-fmodule-map-file=a', '-fprofile-use=a',
		'-fprofile-generate', '--coverage', '-ftest-coverage', '-fplugin=a', '-save-temps', '-MD',
		'-E', '-x', '-xc++', '-dD', '--config', '-specs=a', '-g3', '-ggdb3'] {
		if flags := c_flags_after_preprocessing(['-g', flag, 'operand']) {
			assert false, '${flag}: ${flags}'
		}
	}
}

fn test_c_preprocessed_signature_is_that_of_the_text() {
	root := os.join_path(os.vtmp_dir(), 'c_preprocessed_signature_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'text.i')
	if signature := c_preprocessed_signature(path) {
		assert false, signature
	}
	mut seen := map[string]bool{}
	padding := ' '.repeat(64 * 1024)
	for text in ['', ' ', '  ', 'int a;', 'int b;', padding, padding + 'a', padding + 'b', '"file.inc"'] {
		os.write_file(path, text)!
		signature := c_preprocessed_signature(path)?
		assert signature == c_preprocessed_signature(path)?
		assert signature !in seen
		seen[signature] = true
	}
	// The assembler looks for these files in the folders of headers.
	for directive in ['.incbin "a"', '.include "a"', '.INCBIN "a"'] {
		for start in 0 .. directive.len {
			os.write_file(path, padding[start..] + directive)!
			if signature := c_preprocessed_signature(path) {
				assert false, '${directive} at ${start}: ${signature}'
			}
		}
	}
}

fn test_c_objects_are_shared_by_flags_that_make_the_same_text_of_the_source() ! {
	$if windows {
		return
	}
	compiler := os.find_abs_path_of_executable('cc') or { return }
	mut stats := CObjectCacheStats{}
	if c_object_compiler_is_tinycc(compiler, mut stats) {
		return
	}
	// A file of the checkout changed long ago.
	source := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'modulecache', 'file_metadata.c'))
	if !modulecache.file_unchanged_since(source, time.utc().unix()) {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'c_preprocessed_object_${os.getpid()}')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(cache)!
	defer { os.rmdir_all(root) or {} }
	mut objects := []string{}
	flag_sets := [['-DUNUSED=1', '-I', root], ['-I' + cache, '-DUNUSED=2'], ['-O1', '-DUNUSED=1'],
		['-Dv3_modulecache_file_metadata=other_name'], ['-O1', '-I', cache], ['-O1', '-DUNUSED=2']]
	for flags in flag_sets {
		plan := CObjectFlagPlan{
			cache_dir:    cache
			common_flags: flags
		}
		for _ in 0 .. 2 {
			objects << compile_cached_c_source_object(source.all_before_last('.') + '.o', source,
				'c', &plan, '', '', false, '', [], pref.host_target(), compiler, false, root, mut
				stats)!
		}
	}
	assert stats.dependency_scan_fallbacks == 0
	for i := 0; i < objects.len; i += 2 {
		assert os.is_file(objects[i])
		assert objects[i] == objects[i + 1] // by its manifest
	}
	assert objects[0] == objects[2]
	// GCC 9 emits different command-line line markers when there is no -D flag.
	// Compare the actual opaque preprocessor output, not just the presumed C tokens.
	mut texts := []string{}
	for index in [2, 4] {
		text_path := os.join_path(root, 'comparison_${index}.i')
		dep_path := os.join_path(root, 'comparison_${index}.d')
		mut args := ['-std=gnu11', '-fwrapv', '-w']
		args << flag_sets[index]
		args << ['-x', 'c', '-E', '-MD', '-MF', dep_path, '-MT', 'v3cache', '-o', text_path, source]
		result := cmdexec.run(compiler, args)
		assert result.exit_code == 0, result.output
		texts << os.read_file(text_path)!
	}
	same_text := texts[0] == texts[1]
	assert (objects[4] == objects[8]) == same_text
	// Always require sharing for two unused macro values at the same optimization level.
	assert objects[4] == objects[10]
	assert objects[0] != objects[4]
	assert objects[0] != objects[6]
	assert os.read_bytes(objects[0])! != os.read_bytes(objects[6])!
	assert objects[8] != objects[0]
	assert objects[8] != objects[6]
	expected_misses := if same_text { 3 } else { 4 }
	assert stats.misses == expected_misses
	assert stats.dependency_scans == 6
	assert stats.dependency_manifest_hits == 6
	// What the preprocessor wrote does not stay.
	assert os.ls(cache)!.filter(it.contains('.tmp.')) == []

	// A file that changed moments ago may change again without a trace: its objects are named
	// by the contents that it had before and after they were compiled.
	fresh := os.join_path(root, 'fresh.c')
	os.write_file(fresh, 'int fresh_value(void) { return 1; }\n')!
	assert share_preprocessed_c_object(cache, fresh + '.o', fresh, compiler, ['-x', 'c'],
		pref.host_target(), os.join_path(cache, 'fresh.manifest'), mut stats) == none
	// Assembler and other languages are not preprocessed like this.
	for args in [['-x', 'assembler-with-cpp'], ['-x', 'objective-c'], []string{},
		['-include', 'stdio.h', '-x', 'c']] {
		assert share_preprocessed_c_object(cache, source + '.o', source, compiler, args,
			pref.host_target(), os.join_path(cache, 'other.manifest'), mut stats) == none
	}
}
