module fastc

import os
import v.cmdexec
import v.pref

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
