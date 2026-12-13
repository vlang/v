module fastc

import os
import strings
import v.cmdexec
import v.pref

fn build_metadata_fixture(root string, program string, c_pieces []string) !os.Result {
	$if linux || macos {
		if clang := os.find_abs_path_of_executable('clang') {
			c_path := os.join_path(root, 'main.c')
			write_c_pieces(c_path, c_pieces)!
			return cmdexec.run(clang, ['-std=gnu11', '-pthread', '-o', program, c_path, '-lm'])
		}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-nocache',
		'-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
}

fn test_build_metadata_keeps_declarations_stable_and_initializes_dependents() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_metadata_init_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'metadata'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'metadata_test' }")!
	os.write_file(os.join_path(root, 'metadata', 'value.v'), r'module metadata
pub const stamp = @BUILD_TIMESTAMP
pub const date = @BUILD_DATE
pub const clock = @BUILD_TIME
pub const copied = stamp
pub const parsed = stamp.i64()
struct Snapshot { captured string = stamp }
pub const saved = Snapshot{}
__global initialized = copied
__global snapshot = Snapshot{}
fn init() {
    assert copied == stamp && initialized == stamp
    assert saved.captured == stamp && snapshot.captured == stamp
    assert parsed > 0 && date.len > 0 && clock.len > 0
}
')!
	os.write_file(os.join_path(root, 'main.v'), r'module main
import metadata
const stamp = @BUILD_TIMESTAMP
const date = @BUILD_DATE
const clock = @BUILD_TIME
const copied = stamp
const literal = "@BUILD_TIMESTAMP"
fn main() {
    assert metadata.copied == metadata.stamp
    assert metadata.parsed == metadata.stamp.i64()
    assert metadata.stamp == @BUILD_TIMESTAMP
    assert metadata.date == @BUILD_DATE
    assert metadata.clock == @BUILD_TIME
    assert copied == metadata.stamp
    assert date == metadata.date
    assert clock == metadata.clock
    assert literal == "@BUILD_TIMESTAMP"
}
')!
	base := pref.new_preferences()
	mut heads := []string{cap: 2}
	mut initializers := []string{cap: 2}
	mut c_pieces := []string{}
	for stamp in ['100', '200'] {
		prefs := pref.Preferences{
			...base
			vroot:           @VEXEROOT
			backend:         'fastc'
			ccompiler:       'clang'
			building_v:      true
			enable_globals:  true
			user_defines:    ['gc_none', 'no_backtrace', 'v3_backend']
			build_timestamp: stamp
			build_date:      'date_${stamp}'
			build_time:      'time_${stamp}'
		}
		generated := generate_files_with_source_paths([root], &prefs)!
		c_pieces = generated.c_pieces
		heads << c_pieces[..generated.units.head_end].join('')
		initializers << c_pieces[generated.units.head_end..generated.units.solo_end].join('')
		assert heads.last().contains('#define main__literal ')
		assert !heads.last().contains('#define main__stamp ')
		assert !heads.last().contains('date_${stamp}')
		assert initializers.last().contains('date_${stamp}')
	}
	assert heads[0] == heads[1]
	assert initializers[0] != initializers[1]

	// Run the last generated fixture to check its startup order.
	program := os.join_path(root, 'program')
	build := build_metadata_fixture(root, program, c_pieces)!
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_c_piece_output_flushes_partial_buffers_and_preserves_binary_bytes() {
	root := os.join_path(os.vtmp_dir(), 'fastc_c_pieces_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	output := os.join_path(root, 'pieces.c')
	large_piece := strings.repeat(`x`, 1024 * 1024 + 3)
	pieces := ['', large_piece, '\x00\xff', 'tail']
	write_c_pieces(output, pieces) or { panic(err) }
	assert os.read_file(output) or { panic(err) } == pieces.join('')
}

fn test_fastc_c_piece_output_reports_device_write_errors() {
	$if linux {
		pieces := []string{len: 64, init: 'x'.repeat(1024)}
		write_c_pieces('/dev/full', pieces) or { return }
		assert false, 'the final buffered write must report the full device'
	}
}

fn test_large_embedded_files_link_from_a_separate_object() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_payload_object_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'other')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	payload := []u8{len: fastc_payload_unit_min_bytes + 3, init: u8(index % 251)}
	mut sum := u64(0)
	for b in payload {
		sum += b
	}
	os.write_file_array(os.join_path(root, 'payload.bin'), payload) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), r"module main

import other

fn main() {
	bytes := $embed_file('payload.bin').to_bytes()
	mut sum := u64(0)
	for b in bytes {
		sum += b
	}
	println('${bytes.len + other.offset()} ${sum}')
}
") or {
		panic(err)
	}
	// The first build compiles without caches, the second publishes the payload object
	// and the third reuses it. A different offset keeps the executable cache cold.
	for run, flags in [['-nocache'], []string{}, []string{}] {
		os.write_file(os.join_path(root, 'other', 'other.v'), 'module other\n\npub fn offset() int {\n\treturn ${run}\n}\n') or {
			panic(err)
		}
		program := os.join_path(root, 'program_${run}')
		mut args := ['-b', 'fastc']
		args << flags
		args << ['-o', program, root]
		build := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert build.exit_code == 0, build.output
		result := cmdexec.run(program, [])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '${payload.len + run} ${sum}'
	}
}

const interleaved_import_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_fastc_import_scan_bound_ignores_longer_identifiers() {
	assert fastc_source_last_word_index('', 'import') == -1
	assert fastc_source_last_word_index('imp', 'import') == -1
	assert fastc_source_last_word_index('imported imports _import import2', 'import') == -1
	assert fastc_source_last_word_index('import os\nfn imported() { imports := 1 }', 'import') == 0
	assert fastc_source_last_word_index('import os\nimport strings\nfn imported() {}', 'import') == 10
	// Comments and strings remain conservative candidates for the lexer.
	assert fastc_source_last_word_index('// import absent', 'import') == 3
	assert fastc_source_last_word_index('"import absent"', 'import') == 1
	prefs := pref.new_preferences()
	header := fastc_scan_source_header('module main\nimport os\nconst imported = 1\nimport strings\nfn imports() {}\n', 'import_word_bound.v', prefs) or { panic(err) }
	assert header.import_order == ['os', 'strings']
}

fn test_fastc_imports_after_declarations_keep_source_order() {
	prefs := pref.new_preferences()
	header := fastc_scan_source_header(r'module main
import strings
const marker = 1
import (
	v.token as tok
	v.flat { NodeId }
)
struct Holder { value int }
fn ignored() string { return "import absent" }
import os
// import absent
', 'interleaved_imports.v', prefs) or { panic(err) }
	assert header.import_order == ['strings', 'v.token', 'v.flat', 'os']
	assert header.imports['tok'] == 'v.token'
	assert header.imports[fastc_selective_import_key('NodeId')] == 'v.flat'
	assert header.imports['os'] == 'os'
	assert 'absent' !in header.imports
}

fn test_fastc_selected_import_rejects_private_function() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_selected_functions_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(root, 'alpha'))!
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "selected_functions" }')!
	os.write_file(os.join_path(root, 'alpha', 'alpha.v'), $embed_file('testdata/selected_alpha.vv').to_string())!
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, r'module main
import alpha { hidden }
fn main() { println(hidden()) }
') or { panic(err) }
	for backend in ['c', 'fastc'] {
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-nocache', '-gc', 'none',
			'-o', os.join_path(root, 'private_${backend}'), main_path], '', interleaved_import_compiler_env)
		assert build.exit_code != 0, backend
		assert build.output.contains('private'), '${backend}: ${build.output}'
	}
}

fn test_fastc_full_runtime_honors_module_search_paths() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_module_search_path_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'encoding')) or { panic(err) }
	os.mkdir_all(os.join_path(root, 'consumer')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'encoding', 'encoder.v'), r'module encoding
pub struct TextEncoder {}
pub fn (_ TextEncoder) encode() string { return "project encoding" }
') or { panic(err) }
	os.write_file(os.join_path(root, 'consumer', 'consumer.v'), r'module consumer
import encoding
pub fn encode(value encoding.TextEncoder) string { return value.encode() }
') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), r'module main
import encoding
import consumer
fn main() { println(consumer.encode(encoding.TextEncoder{})) }
') or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	prefs.module_search_paths = [root, os.join_path(prefs.vroot, 'vlib')]
	for selfhost in [false, true] {
		prefs.selfhost = selfhost
		mut cache := map[string]string{}
		for source in ['main.v', 'consumer/consumer.v'] {
			path := os.join_path(root, source)
			key := fastc_module_cache_key(prefs, path, 'encoding')
			resolved := fastc_resolve_module_dir(key, 'encoding', path, prefs, '', mut cache)
			assert resolved == os.real_path(os.join_path(root, 'encoding')), resolved
		}
		assert cache.len == 2
	}
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-path', '${root}|@vmodules|@vlib',
		'-nocache', '-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'project encoding', run.output
}

fn test_fastc_resolve_memos_distinguish_search_path_order_and_selfhosting() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	paths := [os.join_path(os.vtmp_dir(), 'fastc_memo_search', 'main.v')]
	default_memo := fastc_resolve_memo_path_of_real(paths, prefs)
	prefs.selfhost = true
	selfhost_memo := fastc_resolve_memo_path_of_real(paths, prefs)
	assert selfhost_memo != default_memo
	prefs.module_search_paths = ['/first', '/second']
	ordered_memo := fastc_resolve_memo_path_of_real(paths, prefs)
	assert ordered_memo != selfhost_memo
	prefs.module_search_paths = ['/second', '/first']
	assert fastc_resolve_memo_path_of_real(paths, prefs) != ordered_memo
}
