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
