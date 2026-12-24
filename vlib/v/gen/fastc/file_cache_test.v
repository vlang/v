// vtest batch: allowed
module fastc

import os
import strings
import v.cmdexec
import v.flat

fn test_file_cache_round_trips_a_file_output() {
	mut fixed := flat.TypeTextBindings{}
	fixed.set('Array_fixed_u8_4', 'u8[4]')
	output := FastcFileGenOutput{
		prototypes:        'void f(void);\n'
		body:              'void f(void) {}\n#define X 1\n'
		directive_lines:   [FastcCDirectiveLine{
			start: 16
			end:   28
			kind:  2
		}]
		function_ids:      [3, -1]
		function_spans:    [0, 15]
		proto_spans:       [0, 14]
		ref_starts:        [0, 1]
		refs:              [7]
		root_refs:         [9]
		has_main_entry:    true
		export_prototypes: ['void g(void);']
		fixed_array_types: fixed
		composite_types:   {
			'Box': true
		}
		spawn_typedefs:    {
			'a': 'typedef int a;'
		}
		spawn_helpers:     {
			'h': 'void h(void) {}'
		}
		mono_definitions:  {
			'm': 'int m(void) { return 0; }'
		}
		c_flags:           ['-lm']
		preinclude_lines:  ['#include <stdio.h>']
	}
	mut w := FastcCacheWriter{
		out: strings.new_builder(256)
	}
	w.file_output(&output)
	mut r := FastcCacheReader{
		data: w.out.str()
	}
	decoded := r.file_output()
	assert !r.failed
	assert r.pos == r.data.len
	assert decoded.prototypes == output.prototypes
	assert decoded.body == output.body
	assert decoded.directive_lines == output.directive_lines
	assert decoded.function_ids == output.function_ids
	assert decoded.function_spans == output.function_spans
	assert decoded.proto_spans == output.proto_spans
	assert decoded.ref_starts == output.ref_starts
	assert decoded.refs == output.refs
	assert decoded.root_refs == output.root_refs
	assert decoded.has_main_entry
	assert decoded.export_prototypes == output.export_prototypes
	assert decoded.fixed_array_types.value('Array_fixed_u8_4') == 'u8[4]'
	assert decoded.composite_types == output.composite_types
	assert decoded.spawn_typedefs == output.spawn_typedefs
	assert decoded.spawn_helpers == output.spawn_helpers
	assert decoded.mono_definitions == output.mono_definitions
	assert decoded.c_flags == output.c_flags
	assert decoded.preinclude_lines == output.preinclude_lines
}

fn test_file_cache_reader_rejects_a_truncated_entry() {
	mut w := FastcCacheWriter{
		out: strings.new_builder(64)
	}
	w.text('a longer string')
	text := w.out.str()
	mut r := FastcCacheReader{
		data: text[..text.len - 3]
	}
	r.text()
	assert r.failed
}

// The fingerprint and the stored outputs must cover every field that generation reads
// and produces: a field added to either struct has to be added to file_cache.v, or a
// changed declaration could reuse stale generated C.
fn test_file_cache_covers_every_context_and_output_field() {
	mut context_fields := 0
	$for _ in FastcFileGenContext.fields {
		context_fields++
	}
	// prefs is covered by the build key, and file_cache is the cache itself.
	assert context_fields == 48, 'update fastc_file_context_fingerprint for the new FastcFileGenContext field'
	mut output_fields := 0
	$for _ in FastcFileGenOutput.fields {
		output_fields++
	}
	// failed and error_message are not stored: failed outputs are never cached.
	assert output_fields == 21, 'update FastcCacheWriter.file_output and FastcCacheReader.file_output for the new FastcFileGenOutput field'
}

fn test_file_cache_finds_external_markers() {
	assert fastc_external_markers('fn main() { println(1) }') == 0
	assert fastc_external_markers('#flag -I @VMODROOT/c') == fastc_marker_flag | fastc_marker_vmod
	assert fastc_external_markers("const data = \$embed_file('a.bin')") == fastc_marker_embed
	assert fastc_external_markers("x := \$env('HOME')") == fastc_marker_uncacheable
	assert fastc_external_markers('const at = @BUILD_DATE') == fastc_marker_uncacheable
	assert fastc_external_markers('#pkgconfig gtk') == fastc_marker_uncacheable
}

fn test_file_cache_function_literal_offsets_only_matter_with_literals() {
	assert !fastc_source_may_hold_function_literal('unsafe { nil }')
	assert fastc_source_may_hold_function_literal('fn () {}')
}

// An edit inside a function body reuses the other files' generated C; the result must
// equal a build without the cache, also after an edit that changes declarations.
fn test_file_cache_rebuild_matches_an_uncached_build() {
	vexe := @VEXE
	root := os.join_path(os.vtmp_dir(), 'fastc_file_cache_test_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'lib'))!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'cachetest'\n}\n")!
	os.write_file(os.join_path(root, 'lib', 'lib.v'), 'module lib

pub struct Point {
pub:
	x int
	y int = 2
}

pub fn twice[T](value T) T {
	return value + value
}

pub fn make(x int) Point {
	return Point{
		x: twice(x)
	}
}
')!
	main_path := os.join_path(root, 'main.v')
	for step, body in ['println(lib.make(1))', 'println(lib.make(2).x + 1000)',
		'println(lib.twice(3.5))'] {
		os.write_file(main_path, 'module main

import lib

fn main() {
	${body}
}
')!
		if step == 2 {
			// A declaration change in another file: the shared context changes.
			lib_path := os.join_path(root, 'lib', 'lib.v')
			os.write_file(lib_path, os.read_file(lib_path)!.replace('y int = 2', 'y int = 3\n\tz int'))!
		}
		cached := os.join_path(root, 'cached.c')
		uncached := os.join_path(root, 'uncached.c')
		cached_build := cmdexec.run_in(vexe, ['-b', 'fastc', '-o', cached, '.'], root)
		assert cached_build.exit_code == 0, cached_build.output
		uncached_build := cmdexec.run_in(vexe, ['-b', 'fastc', '-nocache', '-o', uncached, '.'],
			root)
		assert uncached_build.exit_code == 0, uncached_build.output
		assert os.read_file(cached)! == os.read_file(uncached)!, 'step ${step}'
	}
}

fn test_file_cache_keeps_the_most_recently_used_builds() {
	root := os.join_path(os.vtmp_dir(), 'fastc_file_cache_eviction_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	for i in 0 .. fastc_kept_build_caches + 3 {
		dir := os.join_path(root, 'fastc_files_${i}')
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'used'), '')!
		// Older builds were used longer ago.
		os.utime(os.join_path(dir, 'used'), 1000 + i, 1000 + i)!
	}
	current := os.join_path(root, 'fastc_files_0')
	fastc_evict_build_caches(root, current)
	kept := os.ls(root)!.filter(it.starts_with('fastc_files_'))
	assert kept.len == fastc_kept_build_caches + 1
	assert 'fastc_files_0' in kept
	assert 'fastc_files_10' in kept
	assert 'fastc_files_1' !in kept
}
