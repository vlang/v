module fastc

import os
import strings
import time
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
	cached_program := os.join_path(root, 'program')
	cache_dir := os.join_path(os.vtmp_dir(), 'v3_fastc_unit_cache')
	prefix := fastc_payload_cache_prefix(cached_program)
	for run, flags in [['-nocache'], []string{}, []string{}] {
		os.write_file(os.join_path(root, 'other', 'other.v'), 'module other\n\npub fn offset() int {\n\treturn ${run}\n}\n') or {
			panic(err)
		}
		program := if run == 0 { os.join_path(root, 'program_0') } else { cached_program }
		mut args := ['-b', 'fastc']
		args << flags
		args << ['-o', program, root]
		// A serial test runner still needs a split build to exercise the payload cache.
		build := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
			'VJOBS':   '2'
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert build.exit_code == 0, build.output
		result := cmdexec.run(program, [])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '${payload.len + run} ${sum}'
		if run > 0 {
			cached := (os.ls(cache_dir) or { []string{} }).filter(it.starts_with(prefix))
			assert cached.len == 1, cached.str()
		}
	}
	for name in os.ls(cache_dir) or { []string{} } {
		if name.starts_with(prefix) {
			os.rm(os.join_path(cache_dir, name)) or {}
		}
	}
}

// A new payload object of an output replaces the previous ones of that output only.
fn test_stale_payload_objects_of_the_same_output_are_removed() {
	dir := os.join_path(os.vtmp_dir(), 'fastc_payload_prune_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	prefix := fastc_payload_cache_prefix('/tmp/a/program')
	other := fastc_payload_cache_prefix('/tmp/b/program')
	assert prefix != other
	for name in ['${prefix}old.o', '${prefix}new.o', '${other}old.o', 'unit_x.o'] {
		os.write_file(os.join_path(dir, name), 'x') or { panic(err) }
	}
	fastc_remove_stale_payload_objects(dir, prefix, os.join_path(dir, '${prefix}new.o'))
	mut left := os.ls(dir) or { panic(err) }
	left.sort()
	mut want := ['${prefix}new.o', '${other}old.o', 'unit_x.o']
	want.sort()
	assert left == want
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

const loom2v_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_fastc_directory_entry_with_toml_and_function_literals() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_loom2v_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fastc_loom2v' }") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native.c'), 'int native_answer(void) { return 42; }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native.h'), 'int native_answer(void);\n') or {
		panic(err)
	}
	os.mkdir_all(os.join_path(root, 'typesonly')) or { panic(err) }
	os.write_file(os.join_path(root, 'unused.c'), '#error unused native input was compiled\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'typesonly', 'types.v'), r'module typesonly
#flag @VMODROOT/unused.c
fn C.unused_native_answer() i32
pub struct Marker {
	value int
}
pub interface NativeValue {
	native_answer() i32
}
pub fn (m Marker) native_answer() i32 {
	return C.unused_native_answer()
}
') or { panic(err) }
	os.write_file(os.join_path(root, 'helpers.v'), r'module main

import toml

#flag @VMODROOT/native.c
#include "@VMODROOT/native.h"
fn C.native_answer() i32

type Words = [2]u16

const properties = [
	1
	2
	3
]!

struct Packet {
	words Words
}

struct Owner {
	publish fn (string) string
}

struct Entry {
	value int
}

fn pair() (Entry, string) {
	return Entry{value: 42}, "ok"
}

fn choose(flag bool) Entry {
	entry, _ := if flag { pair() } else { pair() }
	return entry
}

fn result_entry(ok bool) !Entry {
	if !ok {
		return error("entry missing")
	}
	return Entry{value: 42}
}

fn result_field(ok bool) !int {
	return (result_entry(ok)!).value
}

fn pick[T](first T, second T, unused voidptr) T {
	return if first < second { first } else { second }
}

fn make_owner(index map[string]int) Owner {
	return Owner{
		publish: fn [index] (name string) string {
			if value := index[name] {
				return "${value}"
			}
			return "missing"
		}
	}
}

fn table(value toml.Any) map[string]toml.Any {
	if value !is map[string]toml.Any {
		return map[string]toml.Any{}
	}
	return value.as_map()
}

fn array_length(value toml.Any) int {
	if value is []toml.Any {
		return value.len
	}
	return -1
}
') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), r'module main

import toml
import typesonly
import math
import os
import v.pref

@[if fastc_loom_debug ?]
fn debug(value string) {
	println(value)
}

fn main() {
	assert os.environ().len > 0
	assert pref.module_search_stop_marker == ".v.mod.stop"
	_ := typesonly.Marker{}
	doc := toml.parse_text("[item]\nvalue = 42\nitems = [1, 2]\n") or { panic(err) }
	println(C.native_answer())
	assert properties.len == 3
	index := 1
	minimum := [u32(0x80), 0x800, 0x10000][index]
	assert minimum == u32(0x800)
	address := uint(0x12345)
	unsafe {
		assert uint(voidptr(address)) == address
	}
	assert "${u8(0):02x}" == "00"
	assert "${u8(255):02x}" == "ff"
	assert choose(true).value == 42
	assert choose(false).value == 42
	field_value := result_field(true)!
	assert field_value == 42
	failed_field := result_field(false) or {
		assert err.msg() == "entry missing"
		-1
	}
	assert failed_field == -1
	assert pick(18, 2, unsafe { nil }) == 2
	assert math.min(18, 2) == 2
	base := ["a", "b"]
	assert [...base, "c", ...base].join(",") == "a,b,c,a,b"
	values := table(doc.value("item"))
	mut placement := map[string]bool{}
	placement["remote"] = (values["absent"] or { toml.Any(false) }).bool() || "m4" != ""
	assert placement["remote"]
	nested := (doc.value("item").as_map()["missing"] or { toml.Any(map[string]toml.Any{}) }).as_map()["fd"] or { toml.Any(false) }
	assert !nested.bool()
	aot := toml.parse_text("[[signal]]\nname = \"A\"\n[[signal]]\nname = \"B\"\n") or { panic(err) }
	signals := aot.value("signal").array()
	assert signals.len == 2
	assert signals[0].as_map()["name"].string() == "A"
	assert signals[1].as_map()["name"].string() == "B"
	debug("disabled map interpolation: ${values}")
	println(values.len)
	assert int((values["value"] or { toml.Any(0) }).int()) == 42
	println(array_length(values["items"]))
	println(array_length(values["value"]))
	first := make_owner({"answer": 42})
	second := make_owner({"answer": 7})
	println(first.publish("answer"))
	println(second.publish("answer"))
	println(first.publish("absent"))
	hexes := fn (bytes []u8) string {
		return bytes.map("0x${it.hex()}").join(", ")
	}
	println(hexes([u8(16), 2]))
}
') or { panic(err) }
	// Directory inputs must keep target/backend filtering and exclude tests.
	os.write_file(os.join_path(root, 'bad.native.v'), 'invalid native source') or { panic(err) }
	os.write_file(os.join_path(root, 'bad_test.v'), 'invalid test source') or { panic(err) }
	program := os.join_path(root, 'program')
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-nocache',
		'-o', program, root], '', loom2v_compiler_env)
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output == '42\n2\n2\n-1\n42\n7\nmissing\n0x10, 0x02\n', run.output
}

// A program file named on its own is compiled alone, as by the C backend, so
// independent programs can share a directory (as in `examples/`).
fn test_fastc_real_builtin_file_entry_excludes_sibling_programs() {
	root := os.join_path(os.vtmp_dir(), 'fastc_lone_entry_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'first.v'), "import os\n\nfn main() {\n\tprintln('first \${os.args.len}')\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'second.v'), "fn main() {\n\tprintln('second')\n}\n") or {
		panic(err)
	}
	for name, expected in {
		'first':  'first 1\n'
		'second': 'second\n'
	} {
		program := os.join_path(root, name)
		compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
			'-nocache', '-o', program, os.join_path(root, '${name}.v')], '', loom2v_compiler_env)
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output == expected, run.output
	}
}

fn test_fastc_directory_entry_filters_sources_and_reports_empty_directory() {
	root := os.join_path(os.vtmp_dir(), 'fastc_entry_dir_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	prefs := pref.new_preferences()
	if _ := fastc_expand_entry_paths([root], prefs) {
		assert false, 'empty directory unexpectedly accepted'
	} else {
		assert err.msg().contains('has no V source files for this target')
	}
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { println(answer()) }') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'helper.v'), 'fn answer() int { return 42 }') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'bad.wasm.v'), 'invalid wasm source') or { panic(err) }
	os.write_file(os.join_path(root, 'bad_test.v'), 'invalid test source') or { panic(err) }
	result := generate_files_with_source_paths([root], prefs) or { panic(err) }
	assert result.source_paths.len == 2, result.source_paths.str()
	assert result.c_source().contains('answer(void)'), result.c_source()
}

fn test_fastc_shared_library_source_flags_keep_relative_paths() {
	// The source path is resolved like any other one; on Windows that adds the drive.
	project := os.dir(os.real_path('/tmp/project/source.v'))
	for library in ['libexample.dylib', 'libexample.so', 'libexample.so.1', 'native.c'] {
		assert fastc_flag_is_skippable('./lib/${library}')
		args := fastc_c_flag_args('./lib/${library}', @VEXEROOT, '/tmp/project/source.v') or {
			panic(err)
		}
		assert args == [os.join_path(project, 'lib', library)], args.str()
	}
}

fn test_fastc_native_input_deduplication_preserves_link_order_and_option_operands() {
	inputs := ['helper.c', 'helper.o', 'helper.obj', 'helper.m', 'helper.mm']
	assert fastc_deduplicate_native_files([...inputs, ...inputs]) == inputs
	flags := ['-I', 'helper.c', 'helper.c', '-L', 'helper.o', 'helper.o', '-force_load', 'helper.o',
		'-l', 'helper.c', 'helper.c', 'first.a', 'second.a', 'first.a', '-lcycle', '-lcycle', '-include',
		'helper.c', 'native.lib', 'native.lib']
	assert fastc_deduplicate_native_files(flags) == ['-I', 'helper.c', 'helper.c', '-L', 'helper.o',
		'helper.o', '-force_load', 'helper.o', '-l', 'helper.c', 'first.a', 'second.a', 'first.a',
		'-lcycle', '-lcycle', '-include', 'helper.c', 'native.lib', 'native.lib']
}

fn test_fastc_native_inputs_shared_by_imports_are_emitted_once() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_shared_native_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'shared_native' }")!
	helper := os.join_path(root, 'shared.c')
	os.write_file(helper, 'int shared_value(void) { return 42; }\n')!
	native_helper := os.real_path(helper)
	for name in ['first', 'second'] {
		os.mkdir_all(os.join_path(root, name))!
		os.write_file(os.join_path(root, name, name + '.v'), 'module ${name}\n#flag @VMODROOT/shared.o\nfn C.shared_value() int\npub fn value() int { return C.shared_value() }\n')!
	}
	main := os.join_path(root, 'main.v')
	os.write_file(main, 'import first\nimport second\nfn main() { assert first.value() + second.value() == 84 }\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	generation := generate_files_with_source_paths([main], prefs)!
	// `@VMODROOT/shared.o` keeps its `/` after the root, which uses `\` on Windows.
	assert generation.c_flags.filter(it.replace('\\', '/') == native_helper.replace('\\', '/')).len == 1, generation.c_flags.str()
}

// math links a module-definition file for Windows TinyCC (`#flag windows ... .def`),
// which TinyCC takes as a link input like a library.
fn test_fastc_windows_module_definition_file_is_a_link_input() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_def_input_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'imports.def'), 'LIBRARY ucrtbase.dll\nEXPORTS\nfma\n')!
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, '#flag windows @DIR/imports.def\nfn main() {}\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.ccompiler = 'tinyc'
	prefs.target = pref.target_from('windows', 'amd64')!
	generation := generate_files_with_source_paths([source_file], prefs)!
	assert generation.c_flags.any(os.file_name(it) == 'imports.def'), generation.c_flags.str()
}

fn test_fastc_native_flags_select_existing_paths() {
	root := os.join_path(os.vtmp_dir(), 'fastc native flags ${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	missing := os.join_path(root, 'missing.so')
	first := os.join_path(root, 'first.so')
	second := os.join_path(root, 'second.so')
	os.write_file(first, '') or { panic(err) }
	os.write_file(second, '') or { panic(err) }
	for macro_name in [r'$first_existing', r'$when_first_existing'] {
		args := fastc_c_flag_args("${macro_name}('${missing}', '${first}', '${second}')", root,
			os.join_path(root, 'main.v')) or { panic(err) }
		assert args == [first], args.str()
		prefixed := fastc_c_flag_args("-I${macro_name}('${missing}', '@VEXEROOT')", root,
			os.join_path(root, 'main.v')) or { panic(err) }
		assert prefixed == ['-I${root}'], prefixed.str()
	}
	args := fastc_c_flag_args("-I\$when_first_existing('${missing}') -DIGNORED=1", root,
		os.join_path(root, 'main.v')) or { panic(err) }
	assert args.len == 0
	if _ := fastc_c_flag_args("\$first_existing('${missing}')", root,
		os.join_path(root, 'main.v')) {
		assert false, 'a required missing path was accepted'
	} else {
		assert err.msg().contains('none of the paths'), err.msg()
	}

	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, "#flag \$when_first_existing('${missing}', '${first}')\nfn main() {}") or {
		panic(err)
	}
	generated := generate_files_with_source_paths([source_file], prefs) or { panic(err) }
	assert first in generated.c_flags, generated.c_flags.str()
	os.write_file(source_file, "#flag \$when_first_existing('${missing}')\nfn main() {}") or {
		panic(err)
	}
	skipped := generate_files_with_source_paths([source_file], prefs) or { panic(err) }
	assert skipped.c_flags.len == 0, skipped.c_flags.str()
}

fn test_fastc_linux_atomic_library_directives() {
	root := os.join_path(os.vtmp_dir(), 'fastc_linux_atomic_flags_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'import sync.stdatomic as _\nfn main() {}') or {
		panic(err)
	}
	for arch in ['amd64', 'arm64'] {
		mut prefs := pref.new_preferences()
		prefs.vroot = @VEXEROOT
		prefs.building_v = true
		prefs.ccompiler = 'tinyc'
		prefs.target = pref.target_from('linux', arch) or { panic(err) }
		prefs.user_defines << 'v3_backend'
		generation := generate_files_with_source_paths([root], prefs) or { panic(err) }
		assert generation.source_paths.any(it.replace('\\', '/').ends_with('sync/stdatomic/1.declarations.c.v'))
		assert !generation.c_flags.any(it.contains(r'$when_first_existing'))
		assert generation.c_source().contains('int main(')
	}
}

fn test_fastc_linux_gc_atomic_support_without_sync_import() {
	root := os.join_path(os.vtmp_dir(), 'fastc_linux_gc_atomic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { println(42) }') or { panic(err) }
	for libc in ['musl', 'glibc'] {
		for arch in ['amd64', 'arm64'] {
			mut prefs := pref.new_preferences()
			prefs.vroot = @VEXEROOT
			prefs.backend = 'fastc'
			prefs.building_v = true
			prefs.ccompiler = 'tinyc'
			prefs.target = pref.target_from('linux', arch) or { panic(err) }
			prefs.user_defines = ['v3_backend', 'gcboehm', libc]
			// Exercise both initial resolution and reuse of its source memo.
			for _ in 0 .. 2 {
				generation := generate_files_with_source_paths([root], prefs) or { panic(err) }
				assert generation.source_paths.any(it.ends_with('builtin_d_gcboehm.c.v'))
				has_stdatomic := generation.source_paths.any(it.replace('\\', '/').ends_with('sync/stdatomic/1.declarations.c.v'))
				assert has_stdatomic == !(libc == 'musl' && arch == 'amd64'), '${libc}/${arch}'
				assert !generation.c_flags.any(it.ends_with('atomic.S')), generation.c_flags.str()
				assert generation.c_source().contains('int main(')
			}
		}
	}
}

fn test_fastc_native_helpers_link_before_static_archives() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_native_archive_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	provider := os.join_path(root, 'provider.c')
	object := os.join_path(root, 'provider.o')
	archive := os.join_path(root, 'provider.a')
	os.write_file(provider, 'int library_answer(void) { return 42; }\n') or { panic(err) }
	// Match FastC's object format; the macOS system compiler emits Mach-O.
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	compiled := cmdexec.run(tcc, [
		'-B${os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'lib')}',
		'-c',
		provider,
		'-o',
		object,
	])
	assert compiled.exit_code == 0, compiled.output
	archived := cmdexec.run(tcc, ['-ar', 'rcs', archive, object])
	assert archived.exit_code == 0, archived.output
	os.write_file(os.join_path(root, 'helper.c'),
		'int library_answer(void);\nint native_answer(void) { return library_answer(); }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.c.v'), r'module main
#flag @DIR/provider.a
#flag @DIR/helper.c
@[c_extern]
fn C.native_answer() i32
fn main() {
	assert C.native_answer() == 42
	println("archive")
}
') or { panic(err) }
	for jobs in ['1', '2'] {
		program := os.join_path(root, 'program_${jobs}')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-o',
			program, root], '', {
			'VFLAGS':  ''
			'VOSARGS': ''
			'VJOBS':   jobs
		})
		assert build.exit_code == 0, '${jobs} jobs: ${build.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'archive', run.output
	}
}

fn test_fastc_prepared_link_recognizes_native_c_sources() {
	$if macos && !tinyc && !fastc_selfhost ?&& !v3_backend ? {
		root := os.join_path(os.vtmp_dir(), 'fastc_link_source_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'helper.c')
		os.write_file(source, 'int native_answer(void) { return 42; }\n') or { panic(err) }
		assert fastc_libtcc_is_link_input(source)
		assert !fastc_libtcc_is_link_input(os.join_path(root, 'missing.c'))
		assert !fastc_libtcc_is_link_input(root)
		tcc_lib := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'lib')
		sdk := cmdexec.macos_sdk_root()
		assert sdk != ''
		mut link := fastc_prepare_link(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe'),
			tcc_lib, ['-std=gnu11', '-B${tcc_lib}', '-Werror=implicit-function-declaration'],
			['-L${tcc_lib}', '-L${os.join_path(sdk, 'usr', 'lib')}'])
		defer { fastc_discard_link(mut link) }
		assert fastc_prepared_link_accepts_inputs(&link)
	}
}

fn test_fastc_existing_path_macros_preserve_quoted_commas() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_quoted_paths_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'native, helper.a')
	os.write_file(path, '') or { panic(err) }
	selected, enabled := fastc_expand_existing_path_macros('PRE\$first_existing("@DIR/missing", "@DIR/native, helper.a")POST', root, os.join_path(root, 'main.v')) or { panic(err) }
	assert enabled
	// `@DIR/native, helper.a` keeps its `/` after the directory, which uses `\` on Windows.
	expanded := '${root}/native, helper.a'
	assert selected == 'PRE' + os.quoted_path(expanded) + 'POST'
	optional, optional_enabled := fastc_expand_existing_path_macros(r"-L$when_first_existing('@DIR/native, helper.a', '@DIR/missing')", root, os.join_path(root, 'main.v')) or { panic(err) }
	assert optional_enabled
	assert optional == '-L' + os.quoted_path(expanded)
}

fn test_fastc_linux_prealloc_without_spawn_requires_pthread_linking() {
	root := os.join_path(os.vtmp_dir(), 'fastc_linux_tls_link_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { println(42) }') or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.backend = 'fastc'
	prefs.building_v = true
	prefs.ccompiler = 'tinyc'
	prefs.target = pref.target_from('linux', 'amd64') or { panic(err) }
	prefs.user_defines = ['v3_backend', 'gc_none', 'prealloc']
	generation := generate_files_with_source_paths([root], prefs) or { panic(err) }
	assert generation.c_source().contains('pthread_key_create')
	assert generation.uses_threads
}

// The gettid helper declares `syscall` itself: a strict feature mode such as
// `-D_POSIX_C_SOURCE=200809L` hides glibc's declaration in <unistd.h>.
fn test_fastc_glibc_gettid_helper_compiles_in_a_strict_feature_mode() {
	$if !(linux && glibc) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_strict_gettid_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'strict.c')
	os.write_file(source, c_selfhost_preamble_includes + c_selfhost_post_directives +
		'int main(void) { return gettid() == getpid() ? 0 : 1; }\n') or { panic(err) }
	program := os.join_path(root, 'strict')
	tcc_base := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'lib', 'tcc')
	compiled := cmdexec.run(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe'), [
		'-B${tcc_base}',
		'-D_POSIX_C_SOURCE=200809L',
		'-Werror=implicit-function-declaration',
		'-o',
		program,
		source,
	])
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_glibc_gettid_declares_syscall_with_strict_feature_flags() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_gettid_declaration_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	// A strict system header can hide syscall; check the actual preamble without its prototype.
	source := '#include <stddef.h>\ntypedef int pid_t;\n#ifndef __linux__\n#define __linux__ 1\n#endif\n#ifndef __GLIBC__\n#define __GLIBC__ 2\n#endif\n#define SYS_gettid 186\n' + c_selfhost_post_directives.all_before('#ifndef memory_order_relaxed')
	path := os.join_path(root, 'gettid.c')
	os.write_file(path, source) or { panic(err) }
	check := cmdexec.run('cc', ['-std=c11', '-D_POSIX_C_SOURCE=200809L',
		'-Werror=implicit-function-declaration', '-fsyntax-only', path])
	assert check.exit_code == 0, check.output
}

fn test_fastc_os_execute_capture_flags_match_target_and_freestanding_mode() ! {
	os_dir := os.join_path(@VEXEROOT, 'vlib', 'os')
	object := os.join_path(os_dir, 'execute_capture_nix.o')
	helper := if os.is_file(object) {
		object
	} else {
		os.join_path(os_dir, 'execute_capture_nix.c')
	}
	for target_os in ['windows', 'linux', 'macos'] {
		for freestanding in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.vroot = @VEXEROOT
			prefs.building_v = true
			prefs.target = pref.target_from(target_os, 'amd64')!
			if freestanding {
				prefs.user_defines << 'freestanding'
			}
			files := pref.get_v_files_from_dir_for_target(os_dir, prefs.user_defines, prefs.target)
				.filter(os.file_name(it).starts_with('execute_capture_'))
			mut sources := []FastcSourceFile{}
			for path in files {
				source := os.read_file(path)!
				sources << FastcSourceFile{
					path:   path
					source: source
					header: fastc_scan_source_header(source, path, prefs)!
				}
			}
			_, _, flags := generate_source_files(sources, map[string]string{}, prefs)!
			expected := if target_os != 'windows' && !freestanding { [helper] } else { []string{} }
			// `@VEXEROOT/vlib/os/...` keeps its `/` after the root, which uses `\` on Windows.
			assert flags.map(it.replace('\\', '/')) == expected.map(it.replace('\\', '/')), '${target_os}, freestanding=${freestanding}: ${flags}'
		}
	}
}

fn test_fastc_cross_target_prod_uses_target_allocator_defines() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_target_prod_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
$if prealloc ? { $compile_error("target libc must retain its own allocator") }
$if parallel ? { $compile_error("target libc must retain its own runtime defines") }
$if prod {
	fn production_target() int { return 42 }
} $else {
	$compile_error("cross-target C output must preserve production branches")
}
fn main() { production_target() }
') or { panic(err) }
	c_file := os.join_path(root, 'kernel.c')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-prod', '-nocache', '-os',
		'vinix', '-arch', pref.host_arch(), '-target-libc-headers', '-nofloat', '-gc', 'none',
		'-no-closures', '-d', 'no_backtrace', '-exclude', '@vlib/builtin/backtraces_nix.c.v', '-o',
		c_file, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	c_source := os.read_file(c_file) or { panic(err) }
	assert c_source.contains('main__production_target('), c_source
	assert !c_source.contains('static _Thread_local VMemoryBlock* g_memory_block;'), c_source
}

fn test_fastc_target_output_preserves_kernel_entry_and_native_callback_names() {
	mut prefs := pref.new_preferences()
	prefs.target_libc_headers = true
	prefs.target = pref.target_from('vinix', 'amd64') or { panic(err) }
	prefs.is_prod = true
	c_source := generate(r'module main
fn C.native_hook(value int) int
@[export: "native_callback"]
fn callback(value int) int { return value + 1 }
fn kmain() {
	C.native_hook(callback(41))
}
fn main() { kmain() }
', 'target_callbacks.v', prefs) or { panic(err) }
	assert c_source.contains('void main__kmain(void)'), c_source
	assert c_source.contains('native_callback('), c_source
	assert c_source.contains('extern int native_hook(int);'), c_source
	assert !c_source.contains('setvbuf(stdout'), c_source
	assert !c_source.contains('atexit(v_fastc'), c_source
}

fn test_fastc_staged_target_sources_keep_local_modules_and_filtered_siblings() {
	root := os.join_path(os.vtmp_dir(), 'fastc_staged_target_${os.getpid()}')
	original := os.join_path(root, 'original')
	stage := os.join_path(root, 'stage')
	vroot := os.join_path(root, 'vroot')
	for dir in [original, os.join_path(original, 'time'), os.join_path(original, 'drm'), stage,
		os.join_path(stage, 'time'), os.join_path(vroot, 'vlib', 'builtin'),
		os.join_path(vroot, 'vlib', 'time')] {
		os.mkdir_all(dir) or { panic(err) }
	}
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(stage, 'v.mod'), 'Module { name: "staged" }') or { panic(err) }
	main_source := os.join_path(original, 'main.v')
	time_source := os.join_path(original, 'time', 'timer.v')
	os.write_file(main_source, 'module main\nimport time\nimport drm\nfn main() { time.kernel_timer(); drm.inspect() }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(original, 'excluded.v'), 'module main\nfn excluded() {}\n') or {
		panic(err)
	}
	os.write_file(time_source, 'module time\npub fn kernel_timer() {}\n') or { panic(err) }
	os.write_file(os.join_path(original, 'time', 'excluded.v'), 'module time\npub fn excluded_timer() {}\n') or {
		panic(err)
	}
	drm_source := os.join_path(original, 'drm', 'drm.v')
	os.write_file(drm_source, 'module drm\nimport time\npub fn inspect() { time.kernel_timer() }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(original, 'time', 'timer.h'), 'void kernel_timer(void);\n') or {
		panic(err)
	}
	os.write_file(os.join_path(vroot, 'vlib', 'builtin', 'builtin.v'), 'module builtin\n') or {
		panic(err)
	}
	os.write_file(os.join_path(vroot, 'vlib', 'time', 'time.v'), 'module time\npub fn host_timer() {}\n') or {
		panic(err)
	}
	staged_main := os.join_path(stage, 'main.v')
	staged_time := os.join_path(stage, 'time', 'timer.v')
	os.symlink(main_source, staged_main) or { return }
	os.symlink(time_source, staged_time) or { return }
	mut prefs := pref.new_preferences()
	prefs.vroot = vroot
	prefs.building_v = true
	prefs.target_libc_headers = true
	prefs.target = pref.target_from('vinix', 'amd64') or { panic(err) }
	sources, _ := fastc_resolve_source_files([stage], prefs) or { panic(err) }
	paths := sources.map(it.path)
	assert sources.len == 4, paths.str()
	assert staged_main in paths, paths.str()
	assert staged_time in paths, paths.str()
	assert os.real_path(drm_source) in paths, paths.str()
	assert !paths.any(it.ends_with('excluded.v')), paths.str()
	assert !paths.any(it.ends_with('vlib/time/time.v')), paths.str()
	include := fastc_resolve_c_pseudo_paths('include "timer.h"', vroot, staged_time)
	assert include == 'include "${os.real_path(os.join_path(original, 'time', 'timer.h'))}"', include
	assert fastc_resolve_c_pseudo_paths('include "@DIR/timer.h"', vroot, staged_time) == include
}

fn test_fastc_target_boxing_uses_only_core_headers_and_real_allocator() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_target_boxing_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'stdbool.h'), '#define bool _Bool\n#define true 1\n#define false 0\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'stddef.h'), 'typedef __SIZE_TYPE__ size_t;\n#define NULL ((void*)0)\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'stdint.h'), r'typedef __INT8_TYPE__ int8_t;
typedef __INT16_TYPE__ int16_t;
typedef __INT32_TYPE__ int32_t;
typedef __INT64_TYPE__ int64_t;
typedef __UINT8_TYPE__ uint8_t;
typedef __UINT16_TYPE__ uint16_t;
typedef __UINT32_TYPE__ uint32_t;
typedef __UINT64_TYPE__ uint64_t;
typedef __INTPTR_TYPE__ intptr_t;
typedef __UINTPTR_TYPE__ uintptr_t;
') or { panic(err) }
	os.write_file(os.join_path(root, 'stdio.h'), '') or { panic(err) }
	os.write_file(os.join_path(root, 'stdlib.h'), 'void *malloc(size_t);\nvoid free(void*);\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'string.h'), 'void *memcpy(void*, const void*, size_t);\n') or {
		panic(err)
	}
	source := fastc_target_libc_preamble() + r'
int main(void) {
	int input = 42;
	int *boxed = v_fastc_interface_box(&input, sizeof(input));
	int *owned = v_fastc_heap_copy(&input, sizeof(input));
	input = 0;
	int result = boxed && *boxed == 42 && owned && *owned == 42 ? 0 : 1;
	free(boxed);
	free(owned);
	return result;
}
'
	source_file := os.join_path(root, 'main.c')
	program := os.join_path(root, 'program')
	os.write_file(source_file, source) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-nostdinc', '-I${root}', '-o', program, source_file])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_windows_target_entry_switches_stdio_to_binary_mode() {
	source := 'module main\nfn main() {\n\tprintln(1)\n}\n'
	mut windows_prefs := pref.new_preferences()
	windows_prefs.target = pref.target_from('windows', 'amd64') or { panic(err) }
	windows_c := generate(source, 'binary_stdio.v', windows_prefs) or { panic(err) }
	// An ordinary Windows program must leave the CRT's text mode before it prints, so
	// `println` writes `\n` like the same program built with cgen, not `\r\n`.
	assert windows_c.contains('#ifdef _WIN32\n#include <io.h>\n#include <fcntl.h>\n#endif'), windows_c
	assert windows_c.contains('int wmain(void) {\n\t_setmode(1, _O_BINARY);\n\t_setmode(2, _O_BINARY);\n\tsetvbuf(stdout, NULL, _IONBF, 0);'), windows_c

	// The synthesized entry of a declaration-only program takes the same path.
	declaration_only_c := generate('module main\npub fn answer() int {\n\treturn 42\n}\n',
		'binary_stdio_decl.v', windows_prefs) or { panic(err) }
	assert declaration_only_c.contains('int wmain(void) {\n\t_setmode(1, _O_BINARY);\n\t_setmode(2, _O_BINARY);\n\tsetvbuf(stdout, NULL, _IONBF, 0);\n\treturn 0;'), declaration_only_c

	mut linux_prefs := pref.new_preferences()
	linux_prefs.target = pref.target_from('linux', 'amd64') or { panic(err) }
	linux_c := generate(source, 'binary_stdio.v', linux_prefs) or { panic(err) }
	assert !linux_c.contains('_setmode('), linux_c

	// Selfhost builds (every program that compiles the real builtin) need the same
	// switch: FastC's startup does not run builtin_init, which does it for cgen.
	mut selfhost_prefs := pref.new_preferences()
	selfhost_prefs.target = pref.target_from('windows', 'amd64') or { panic(err) }
	selfhost_prefs.building_v = true
	selfhost_c := generate(source, 'binary_stdio.v', selfhost_prefs) or { panic(err) }
	assert selfhost_c.contains('_setmode(1, _O_BINARY);\n\t_setmode(2, _O_BINARY);\n\tsetvbuf(stdout, NULL, _IONBF, 0);'), selfhost_c
}

fn test_generation_defaults_to_all_host_cores_and_honors_overrides() {
	previous_jobs := os.getenv_opt('VJOBS')
	previous_serial := os.getenv_opt('V3_FASTC_NO_PARALLEL')
	defer {
		if value := previous_jobs { os.setenv('VJOBS', value, true) } else { os.unsetenv('VJOBS') }
		if value := previous_serial {
			os.setenv('V3_FASTC_NO_PARALLEL', value, true)
		} else {
			os.unsetenv('V3_FASTC_NO_PARALLEL')
		}
	}
	os.unsetenv('VJOBS')
	os.unsetenv('V3_FASTC_NO_PARALLEL')
	mut prefs := pref.new_preferences()
	cores := fastc_nr_cpus()
	assert fastc_parallel_worker_limit(prefs) == cores
	assert fastc_parallel_job_count(cores + 4, prefs) == cores
	os.setenv('VJOBS', '3', true)
	assert fastc_parallel_worker_limit(prefs) == 3
	prefs.no_parallel = true
	assert fastc_parallel_worker_limit(prefs) == 1
	prefs.no_parallel = false
	os.setenv('V3_FASTC_NO_PARALLEL', '1', true)
	assert fastc_parallel_worker_limit(prefs) == 1
}

const c_errno_local_source = r'module main
#include <errno.h>

fn main() {
	C.errno = 23
	mut errno := C.errno
	C.errno = 0
	assert errno == 23
	errno += 1
	assert errno == 24
	C.errno = errno
	assert C.errno == 24
	println(errno)
}
'

fn test_fastc_local_errno_does_not_collide_with_c_library_macro() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate(c_errno_local_source, 'errno_local.c.v', prefs) or { panic(err) }
	assert c_source.contains(' __vf_keyword_errno = (errno);'), c_source
	assert c_source.contains('errno=__vf_keyword_errno;'), c_source
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_errno_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.c.v'), c_errno_local_source) or { panic(err) }
	program := os.join_path(root, 'program')
	compiled := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', 'tcc', '-gc', 'none', '-nocache', '-o',
		program, root])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(program, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output == '24\n'
}

const pointer_member_param_source = 'module main

struct Foo {
	a int = 7
}

fn show(p &Foo) int {
	return p.a
}

fn main() {
	x := &Foo{}
	println(show(x))
}
'

// run_pointer_member_fastc_program compiles `source` with the fastc backend, runs it,
// and returns its stdout. A clang `.`/`->` mismatch surfaces as a build failure.
fn run_pointer_member_fastc_program(name string, source string) !string {
	root := os.join_path(os.vtmp_dir(), 'fastc_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), source)!
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	if build.exit_code != 0 {
		return error('fastc build failed: ${build.output}')
	}
	run := cmdexec.run(program, [])
	if run.exit_code != 0 {
		return error('fastc program failed: ${run.output}')
	}
	return run.output
}

const pointer_member_nested_unsafe_source = 'module main

struct Foo {
	a int = 7
	b int = 3
}

fn main() {
	x := &Foo{}
	y := x
	w := unsafe { unsafe { *y }.b + unsafe { *y }.a }
	u := unsafe { unsafe { *y }.b }
	println(w)
	println(u)
}
'

// The nested `unsafe` form is accepted by fastc only; the native checker rejects it, so this
// fixture is fastc-specific input and must not be copied into a native-backend test.
fn test_fastc_nested_unsafe_deref_member_access_groups_each_block() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('nested_unsafe_deref', pointer_member_nested_unsafe_source) or {
		panic(err)
	}
	// Each nested block's dereference is grouped on its own: 3 + 7 and 3.
	assert output.split_into_lines() == ['10', '3']
}

const pointer_index_unsafe_deref_source = 'module main

fn main() {
	arr := [1, 2, 3]
	y := &arr
	v := unsafe { *y }[1]
	w := unsafe { *y }[2] + 10
	println(v)
	println(w)
}
'

fn test_fastc_unsafe_deref_index_access_groups_the_deref() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('unsafe_deref_index', pointer_index_unsafe_deref_source) or {
		panic(err)
	}
	assert output.split_into_lines() == ['2', '13']
}

fn test_fastc_pointer_param_member_access_builds_from_a_single_file() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_param_file_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_param_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '7', run.output
}

const pointer_member_nested_value_source = 'module main

struct Inner {
	a int = 3
}

struct Outer {
	sub Inner
}

fn main() {
	p := &Outer{}
	println(p.sub.a)
}
'

// The receiver `p.sub` is a value struct reached through a pointer local, so the final `.`
// must stay `.`. Typing the receiver from the pointer local alone would emit `->` here.
fn test_fastc_pointer_local_nested_value_member_keeps_dot() {
	$if !macos && !linux {
		return
	}
	// Single-file build: folder-mode builds do not reach this emission path.
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_nested_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_nested_value_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '3', run.output
}

const pointer_member_call_root_source = 'module main

struct Foo {
	a int = 5
}

fn make_foo() &Foo {
	return &Foo{}
}

fn main() {
	p := &Foo{}
	println(make_foo().a)
	println(unsafe { p }.a)
}
'

// The receiver `make_foo()` is a call root that only full receiver inference types as a pointer.
// The `unsafe { p }` receiver is a parenthesized root typed the same way. Both must emit `->`.
// Typing the receiver through the member-access path alone would emit `.` on a pointer.
fn test_fastc_pointer_call_and_unsafe_roots_emit_arrow() {
	$if !macos && !linux {
		return
	}
	// Single-file build: folder-mode builds do not reach this emission path.
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_call_root_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_call_root_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5\n5', run.output
}

fn test_conditional_native_includes_preserve_parallel_units() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_conditional_include_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'value.h'), '#define CONDITIONAL_VALUE 42\n')!
	os.write_file(os.join_path(root, 'helper.c.v'), fastc_conditional_macro_source)!
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { assert helper() == 42 }\n')!
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	prefs.ccompiler = 'tinyc'
	prefs.backend = 'fastc'
	generation := generate_files_with_source_paths([root], prefs)!
	assert generation.units.unit_starts.len > 2
	run_fastc_conditional_include_case('conditional_macro')!
	assert !fastc_conditional_directives_only(['#if 1\nint value;\n#endif\n'])
	assert !fastc_conditional_directives_only(['#if 1\n#define VALUE 42\nint value;\n#endif\n'])
	// Macro-only blocks are shared like the unconditional directives hoisted to the head.
	assert fastc_conditional_directives_only(['#if 1\n#define VALUE 42\n#else\n#undef VALUE\n#endif\n'])
}

// A conditional block that defines an implementation macro before an include keeps one
// owner: a copy in every unit would define the header's functions in each.
fn test_conditional_implementation_include_keeps_one_owner() ! {
	assert !fastc_conditional_directives_only(['#if 1\n#define VALUE_IMPLEMENTATION\n#include "value.h"\n#endif\n'])
	assert fastc_conditional_directives_only(['#if 1\n#include "value.h"\n#endif\n'])
	run_fastc_conditional_include_case('implementation_owner')!
}

fn test_struct_spread_from_result_call_with_named_arguments_and_fallback() ! {
	run_fastc_conditional_include_case('spread_result')!
	if os.find_abs_path_of_executable('clang') != none {
		root := os.join_path(fastc_conditional_include_root, 'clang')
		os.mkdir_all(root)!
		os.write_file(os.join_path(root, 'main.v'), fastc_conditional_spread_source +
			'\nfn main() { check_spread_result() }\n')!
		suffix := $if windows { '.exe' } $else { '' }
		program := os.join_path(root, 'program${suffix}')
		built := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', 'clang', '-nocache', '-o', program,
			root])
		assert built.exit_code == 0, built.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
	}
}

const fastc_conditional_include_root = os.join_path(os.real_path(os.vtmp_dir()),
	'fastc_conditional_include_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_conditional_include_root) or {}
}

fn fastc_conditional_include_program() !string {
	root := fastc_conditional_include_root
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program${suffix}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'value.h'), '#define CONDITIONAL_VALUE 42\n')!
	os.write_file(os.join_path(root, 'conditional_macro.c.v'), fastc_conditional_macro_source)!
	os.write_file(os.join_path(root, 'implementation.h'), 'int conditional_value(void);
#ifdef VALUE_IMPLEMENTATION
int conditional_value(void) { return 42; }
#endif
')!
	os.write_file(os.join_path(root, 'conditional_implementation.c.v'), fastc_conditional_implementation_source)!
	os.write_file(os.join_path(root, 'spread_result.v'), fastc_conditional_spread_source)!
	os.write_file(os.join_path(root, 'main.v'), r'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_CONDITIONAL_INCLUDE_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	name := unsafe { cstring_to_vstring(selected) }
	all_probes := name == "all_probes"
	if name == "conditional_macro" || all_probes {
		if all_probes { println("conditional_macro") }
		assert helper() == 42
		if !all_probes { return }
	}
	if name == "implementation_owner" || all_probes {
		if all_probes { println("implementation_owner") }
		assert implementation_value() == 42
		if !all_probes { return }
	}
	if name != "spread_result" && !all_probes { panic("unknown test case") }
	if all_probes { println("spread_result") }
	check_spread_result()
	if all_probes { println("end") }
}
')!
	// Use multiple workers so that an implementation included by more than one unit fails to link.
	built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-cc', 'tcc', '-nocache', '-o',
		program, root], '', {
		'VJOBS': '4'
	})
	assert built.exit_code == 0, built.output
	return program
}

fn run_fastc_conditional_include_case(name string) ! {
	program := fastc_conditional_include_program()!
	$if macos || linux {
		if os.getenv('VTEST_ONLY_FN') == '' {
			completed := program + '.passed'
			if !os.is_file(completed) {
				run := cmdexec.run_in_merged_with_env(program, [], '', {
					'FASTC_CONDITIONAL_INCLUDE_CASE': 'all_probes'
				})
				assert run.exit_code == 0, run.output
				assert run.output.split_into_lines() == ['conditional_macro', 'implementation_owner',
					'spread_result', 'end'], run.output
				os.write_file(completed, '')!
			}
			return
		}
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_CONDITIONAL_INCLUDE_CASE': name
	})
	assert run.exit_code == 0, run.output
}

const fastc_conditional_macro_source = r'module main
#if defined(__TINYC__)
#include "@DIR/value.h"
#else
#include "@DIR/value.h"
#endif
fn helper() int { return C.CONDITIONAL_VALUE }
'

const fastc_conditional_implementation_source = r'module main
#if 1
#define VALUE_IMPLEMENTATION
#include "@DIR/implementation.h"
#endif
fn C.conditional_value() int
fn implementation_value() int { return C.conditional_value() }
'

const fastc_conditional_spread_source = r'module main
struct Box { value int enabled bool }
@[params]
struct Config { value int }
fn make(config Config) !Box {
	if config.value < 0 { return error("negative") }
	return Box{value: config.value, enabled: true}
}
fn recover() Box {
	return Box{
		...make(value: -1) or { Box{value: 19} }
		enabled: true
	}
}
fn check_spread_result() {
	value := Box{
		...make(value: 7) or { panic(err) }
		enabled: false
	}
	assert value.value == 7
	assert !value.enabled
	assert recover() == Box{value: 19, enabled: true}
}
'

const native_include_path_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_native_owner_keeps_symlinked_and_parent_relative_headers() ! {
	$if !macos {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_native_owner_paths_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'include'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'native_owner_paths' }")!
	header := os.join_path(root, 'native.h')
	// Clang accepts this block; TinyCC must consume the explicit V binding only.
	os.write_file(header, 'static int native_value(void) { return ((int (^)(void))^{ return 42; })(); }\n')!
	os.symlink(header, os.join_path(root, 'alias.h'))!
	for include in ['alias.h', 'include/../native.h'] {
		os.write_file(os.join_path(root, 'main.c.v'), 'module main\n' +
			'#flag darwin -framework Foundation\n' +
			'#include "@VMODROOT/${include}"\n' +
			'fn C.native_value() i32\nfn main() { assert C.native_value() == 42 }\n')!
		program := os.join_path(root, 'program')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program,
			root], '', native_include_path_compiler_env)
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
	}
}

fn test_native_constant_from_another_file_header_keeps_the_module_headers() ! {
	$if !macos {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_native_module_constants_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'native_module_constants' }")!
	os.write_file(os.join_path(root, 'native.h'), '#undef NATIVE_LIMIT\n#define NATIVE_LIMIT 4\nstatic int native_value(void) { return 42; }\n')!
	// A default that applies only without the other header: the program compiles
	// either way, with another value.
	os.write_file(os.join_path(root, 'limits.h'), '#ifndef NATIVE_LIMIT\n#define NATIVE_LIMIT 2\n#endif\n')!
	os.write_file(os.join_path(root, 'main.c.v'), 'module main\n' +
		'#flag darwin -framework Foundation\n' + '#include "@VMODROOT/native.h"\n' +
		'fn C.native_value() i32\n' +
		'fn main() {\n\tassert C.native_value() == 42\n\tassert native_limit() == 4\n}\n')!
	program := os.join_path(root, 'program')
	// The file that reads the constant has a header of its own, but the constant
	// comes from the header that the other file includes for a declared function.
	// An include in a V file does not establish where its constants come from, so
	// the headers of the module stay in the TinyCC program.
	for include in ['<stdio.h>', '"@VMODROOT/limits.h"'] {
		os.write_file(os.join_path(root, 'limits.c.v'), 'module main\n' + '#include ${include}\n' +
			'fn native_limit() int {\n\treturn C.NATIVE_LIMIT\n}\n')!
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program,
			root], '', native_include_path_compiler_env)
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
	}
}

fn test_native_include_paths_resolve_dir_like_the_emitted_directive() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_native_include_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'webgl'))!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'webgl', 'native.c.v')
	os.write_file(source, 'module webgl\n')!
	prefs := pref.new_preferences()
	header := fastc_native_quoted_include_path('include "@DIR/native.h"', source, prefs) or {
		panic('missing quoted include')
	}
	assert header == os.join_path(os.real_path(os.join_path(root, 'webgl')), 'native.h')
	emitted := fastc_resolve_c_pseudo_paths('include "@DIR/native.h"', prefs.vroot, source)
	assert emitted == 'include "${header}"'
}

fn test_fastc_includes_headers_staged_beside_a_symlinked_v_source() ! {
	$if windows {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_staged_include_${os.getpid()}')
	original := os.join_path(root, 'original')
	project := os.join_path(root, 'app')
	staged := os.join_path(project, 'bridge')
	os.mkdir_all(original)!
	os.mkdir_all(staged)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(original, 'bridge.c.v')
	os.write_file(source, 'module bridge\n#include "@DIR/native.h"\n#include "original.h"\npub fn value() int { return C.BRIDGE_VALUE }\n')!
	os.symlink(source, os.join_path(staged, 'bridge.c.v'))!
	os.write_file(os.join_path(staged, 'native.h'), '#define BRIDGE_VALUE 42\n')!
	os.write_file(os.join_path(original, 'original.h'), '')!
	os.write_file(os.join_path(project, 'main.v'), 'module main\nimport bridge\nfn main() { assert bridge.value() == 42 }\n')!
	output := os.join_path(root, 'program.c')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', output, project], '', native_include_path_compiler_env)
	assert build.exit_code == 0, build.output
	generated := os.read_file(output)!
	assert generated.contains('#include "${os.join_path(staged, 'native.h')}"')
	assert generated.contains('#include "${os.join_path(original, 'original.h')}"')
}

fn test_fastc_emits_native_dependencies_before_their_importers() ! {
	prefs := pref.new_preferences()
	mut sources := []FastcSourceFile{}
	inputs := {
		'consumer.c.v': 'module consumer\nimport provider as _\n#include "consumer.h"\n'
		'provider.c.v': 'module provider\n#include "provider.h"\n'
	}
	for path in ['consumer.c.v', 'provider.c.v'] {
		text := inputs[path]
		sources << FastcSourceFile{
			path:   path
			source: text
			header: fastc_scan_source_header(text, path, prefs)!
		}
	}
	// Discovery can present the consumer first. Resolve the V import edge
	// before emitting its include, without inspecting either native header.
	generated, _, _ := generate_source_files(sources, map[string]string{}, prefs)!
	provider := generated.index('#include "provider.h"') or { panic('provider include missing') }
	consumer := generated.index('#include "consumer.h"') or { panic('consumer include missing') }
	assert provider < consumer
}

fn test_fastc_pkgconfig_preserves_the_argument_and_flag_boundaries() ! {
	$if windows {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_pkgconfig_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	tool := os.join_path(root, 'pkg-config')
	os.write_file(tool, '#!/bin/sh\n[ "$#" -eq 2 ] && [ "$1" = "--cflags" ] && [ "$2" = "some library" ] || exit 1\nprintf \'%s\\n\' \'-I"some directory" -DFOO=1\'\n')!
	os.chmod(tool, 0o700)!
	old_path := os.getenv_opt('PATH')
	os.setenv('PATH', root, true)
	defer {
		if value := old_path {
			os.setenv('PATH', value, true)
		} else {
			os.unsetenv('PATH')
		}
	}
	assert fastc_pkgconfig_flags('--cflags "some library"')! == ['-Isome directory', '-DFOO=1']
}

fn test_darwin_canvas_calls_use_the_native_owner() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'canvas_native_${os.getpid()}')
	canvas := os.join_path(root, 'vlib', 'gg', 'canvas')
	os.mkdir_all(canvas) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(canvas, 'text_darwin.c.v')
	os.write_file(source, 'module canvas') or { panic(err) }
	ctx := FastcNativeSourceContext{
		references:        {
			'canvas_release': true
		}
		declaration_paths: {
			'canvas_release': [source]
		}
	}
	decls := fastc_native_bridge_declarations({
		'C.canvas_release': FastcFunctionSignature{}
	}, ctx, root)
	assert 'canvas_release' in decls
}
