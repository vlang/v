module fastc

import os

fn test_unit_object_cache_restores_only_the_same_text() {
	dir := os.join_path(os.vtmp_dir(), 'fastc_unit_object_cache_test_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	cache := FastcUnitObjectCache{
		dir:    dir
		prefix: 'program'
		key:    7
	}
	first := cache.unit_key('int f(void) { return 1; }')
	second := cache.unit_key('int f(void) { return 2; }')
	assert first != second
	compiled := os.join_path(dir, 'compiled.o')
	os.write_file(compiled, 'object one')!
	cache.publish(0, first, compiled, '', '')
	restored := os.join_path(dir, 'restored.o')
	assert cache.restore(0, first, restored)
	assert os.read_file(restored)! == 'object one'
	assert !cache.restore(0, second, restored)
	assert !cache.restore(1, first, restored)
	// A new object replaces the slot's previous one.
	os.write_file(compiled, 'object two')!
	cache.publish(0, second, compiled, '', '')
	assert !cache.restore(0, first, restored)
	assert cache.restore(0, second, restored)
	assert os.read_file(restored)! == 'object two'
	assert os.ls(dir)!.filter(it.starts_with('program-0-')).len == 1
}

fn test_unit_object_cache_is_off_without_headers() {
	assert !fastc_new_unit_object_cache('/tmp/program', 'tcc', [], '').enabled()
}

fn test_tracked_unit_object_cache_checks_the_reported_headers() {
	dir := os.join_path(os.vtmp_dir(), 'fastc_tracked_unit_cache_test_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	header := os.join_path(dir, 'value.h')
	os.write_file(header, '#define VALUE 1\n')!
	cache := FastcUnitObjectCache{
		dir:            dir
		prefix:         'program'
		key:            7
		tracks_headers: true
		signatures:     &FastcHeaderSignatures{}
	}
	key := cache.unit_key('#include "value.h"\nint f(void) { return VALUE; }')
	compiled := os.join_path(dir, 'unit.o')
	os.write_file(compiled, 'object')!
	depfile := compiled + '.d'
	os.write_file(depfile, '${compiled}: \\\n  -\\\n  ${header}\n')!
	cache.publish(0, key, compiled, depfile, '-')
	restored := os.join_path(dir, 'restored.o')
	assert cache.restore(0, key, restored)
	// A later build reads the header again.
	os.write_file(header, '#define VALUE 2\n')!
	next_build := FastcUnitObjectCache{
		...cache
		signatures: &FastcHeaderSignatures{}
	}
	assert !next_build.restore(0, key, restored)
}

fn test_depfile_inputs_follow_continuations() {
	assert fastc_depfile_inputs('a.o: \\\n  a.c \\\n  /x/b\\ c.h\n') == ['a.c', '/x/b c.h']
}
