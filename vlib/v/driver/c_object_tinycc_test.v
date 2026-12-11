module driver

import os
import v.cmdexec
import v.pref

fn test_tinycc_depfile_requires_the_exact_output_and_complete_dependencies() ! {
	root := os.join_path(os.vtmp_dir(), 'tcc depfile parser ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'source.c')
	header := os.join_path(root, 'header.h')
	os.write_file(source, '')!
	os.write_file(header, '')!
	escaped_source := source.replace(' ', '\\ ')
	escaped_header := header.replace(' ', '\\ ')
	// The target is literal, so drive letters and spaces must not be split.
	for object in ['C:/cache with spaces/native.o', '/cache/native.o'] {
		for newline in ['\n', '\r\n'] {
			output := object + ': ' + '\\' + newline + '  ' + escaped_source
				+ ' ' + escaped_header + newline
			mut paths := map[string]string{}
			deps := c_object_tinycc_depfile(output, object, source, mut paths)
			assert !deps.used_fallback
			assert deps.files.len == 2
			assert source in deps.files
			assert header in deps.files
		}
		mut paths := map[string]string{}
		for output in ['', 'other.o: ' + escaped_source, object + ':',
			object + ': ' + escaped_header, object + ': missing.c'] {
			assert c_object_tinycc_depfile(output, object, source, mut paths).used_fallback
		}
	}
}

fn test_tinycc_cold_objects_compile_once_even_when_the_depfile_cannot_be_cached() ! {
	$if windows {
		return // Counting wrapper uses a POSIX shell.
	}
	bundled := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	compiler := if os.is_executable(bundled) {
		bundled
	} else {
		os.find_abs_path_of_executable('tcc') or { return }
	}
	if !pref.ccompiler_is_tinycc(compiler) {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'tcc_object_depfile_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for mode in ['normal', 'missing', 'changed'] {
		dir := os.join_path(root, mode)
		cache := os.join_path(dir, 'cache')
		inputs := os.join_path(dir, 'inputs')
		os.mkdir_all(cache)!
		os.mkdir_all(inputs)!
		source := os.join_path(inputs, 'unit.c')
		header := os.join_path(inputs, 'value.h')
		main := os.join_path(dir, 'main.c')
		log := os.join_path(dir, 'calls')
		wrapper := os.join_path(dir, 'tcc')
		os.write_file(source, '#include "value.h"\nint value(void) { return VALUE; }\n')!
		os.write_file(header, '#define VALUE 1\n')!
		os.write_file(main, 'int value(void); int main(void) { return value() != 1; }\n')!
		os.write_file(log, '')!
		after_compile := match mode {
			'missing' { 'rm -f "$depfile"' }
			'changed' { 'printf "#define VALUE 2\\n" > ${os.quoted_path(header)}' }
			else { ':' }
		}
		os.write_file(wrapper, '#!/bin/sh
printf "%s\\n" "$@" >> ${os.quoted_path(log)}
${os.quoted_path(compiler)} "$@" || exit $?
compiling=0
depfile=
previous=
for arg do
	if [ "$previous" = "-MF" ]; then depfile=$arg; fi
	if [ "$arg" = "-c" ]; then compiling=1; fi
	previous=$arg
done
if [ "$compiling" = 1 ]; then
	${after_compile}
fi
')!
		os.chmod(wrapper, 0o755)!
		mut stats := CObjectCacheStats{}
		args := ['-I', inputs, '-x', 'c']
		object := compile_c_object_with_manifest(source + '.o', source, wrapper, args,
			pref.host_target(), dir, cache, false, mut stats)!
		assert os.is_file(object)
		calls := os.read_lines(log)!
		assert calls.filter(it == '-c').len == 1, calls.str()
		assert calls.filter(it == '-MD').len == 1, calls.str()
		assert calls.filter(it == '-M') == [], calls.str()
		assert stats.dependency_scans == 1
		if mode == 'missing' {
			assert stats.dependency_scan_fallbacks == 1
			assert stats.temporary_objects == [object]
			assert os.walk_ext(cache, '.manifest') == []
		} else if mode == 'changed' {
			assert stats.input_snapshot_races == 1
			assert stats.temporary_objects == [object]
			assert os.walk_ext(cache, '.manifest') == []
		} else if stats.temporary_objects.len == 0 {
			// Filesystems whose identities can certify the compile get a warm hit
			// without starting another compiler or dependency scan.
			mut warm := CObjectCacheStats{}
			again := compile_c_object_with_manifest(source + '.o', source, wrapper, args,
				pref.host_target(), dir, cache, false, mut warm)!
			assert again == object
			assert warm.dependency_manifest_hits == 1
			assert os.read_lines(log)!.filter(it == '-c').len == 1
		} else {
			assert stats.input_snapshot_races == 1 || stats.dependency_scan_fallbacks == 1
			assert stats.temporary_objects == [object]
			assert os.walk_ext(cache, '.manifest') == []
		}
		binary := os.join_path(dir, 'program')
		linked := cmdexec.run(compiler, [main, object, '-o', binary])
		assert linked.exit_code == 0, linked.output
		run := cmdexec.run(binary, [])
		assert run.exit_code == 0, run.output
		assert os.ls(cache)!.filter(it.starts_with('tcc.tmp.')) == []
	}
}
