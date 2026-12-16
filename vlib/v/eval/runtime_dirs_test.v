module eval

import os
import v.flat
import v.parser

fn runtime_dirs_test_register_dirent(mut p parser.Parser) {
	name := $if linux { 'os_structs_dirent_linux.c.v' } $else { 'os_structs_dirent_default.c.v' }
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'os', name))
}

fn runtime_dirs_test_evaluator() !Eval {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	runtime_dirs_test_register_dirent(mut p)
	a := p.parse_text('main.v', 'fn main() {}')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a)!
	return e
}

fn test_eval_directory_streams_and_compiler_wrappers_match_native_execution() {
	$if windows {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_dirs_${os.getpid()}')
	fixture := os.join_path(dir, 'entries')
	empty := os.join_path(dir, 'empty')
	program := os.join_path(dir, 'program')
	os.mkdir_all(fixture) or { panic(err) }
	os.mkdir_all(empty) or { panic(err) }
	os.mkdir_all(program) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(fixture, 'regular.v'), 'module sample\n') or { panic(err) }
	os.write_file(os.join_path(fixture, 'notes.txt'), 'notes') or { panic(err) }
	os.write_file(os.join_path(fixture, 'é.v'), 'module sample\n') or { panic(err) }
	os.mkdir(os.join_path(fixture, 'child')) or { panic(err) }
	os.symlink(os.join_path(fixture, 'regular.v'), os.join_path(fixture, 'link.v')) or { panic(err) }
	os.symlink(os.join_path(fixture, 'absent'), os.join_path(fixture, 'dangling.v')) or { panic(err) }
	code := r'
import os
import v.flat
fn C.readdir(voidptr) &C.dirent
fn main() {
	stream := unsafe { C.opendir(&char(os.args[1].str)) }
	assert !isnil(stream)
	mut entries := []string{}
	for {
		entry := C.readdir(stream)
		if isnil(entry) { break }
		name := unsafe { tos_clone(&u8(&entry.d_name[0])) }
		entries << "${name}:${entry.d_type}"
	}
	assert isnil(C.readdir(stream))
	assert C.closedir(stream) == 0
	entries.sort()
	for entry in entries { println(entry) }
	assert dir_has_v_entry(os.args[1])!
	assert !dir_has_v_entry(os.args[2])!
	mut failed := false
	dir_has_v_entry(os.args[3]) or { failed = true }
	assert failed
	assert isnil(unsafe { C.opendir(&char(os.args[3].str)) })
	assert isnil(unsafe { C.opendir(&char((os.args[1] + "/notes.txt").str)) })
	links := flat.scan_listed_symlinks(os.args[1])
	println(links.known)
	mut names := links.names.keys()
	names.sort()
	println(names.join("|"))
	assert !flat.scan_listed_symlinks(os.args[3]).known
}
'
	source := os.join_path(program, 'main.c.v')
	os.write_file(source, code) or { panic(err) }
	pref_source := os.join_path(os.dir(@VEXE), 'vlib', 'v', 'pref', 'dir_entries.c.v')
	// The helper is private. Keep its actual body unchanged and compile it in
	// the fixture's main module, where the checked fixture can call it directly.
	pref_code := os.read_file(pref_source) or { panic(err) }
	os.write_file(os.join_path(program, 'dir_entries.c.v'), pref_code.replace('module pref', 'module main')) or {
		panic(err)
	}
	missing := os.join_path(dir, 'missing')
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', program,
		fixture, empty, missing])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.set_script_args([source, fixture, empty, missing])
	mut p := parser.Parser.new(&e.prefs)
	runtime_dirs_test_register_dirent(mut p)
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'os', 'os.c.v'))
	p.parse_file(pref_source)
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'v', 'flat', 'source_paths.v'))
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'v', 'flat', 'source_paths.c.v'))
	a := p.parse_text(source, 'import v.pref\n' + code + '\nfn dir_has_v_entry(dir string) !bool { return pref.dir_has_v_entry(dir) }')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout().contains('regular.v:')
	assert e.stdout().contains('child:')
	assert e.stdout().contains('link.v:')
	assert e.runtime_os_dirs.len == 0
}

fn test_eval_directory_handles_and_name_storage_stay_owned_and_bounded() {
	$if windows {
		return
	}
	mut e := runtime_dirs_test_evaluator() or { panic(err) }
	defer { e.close_runtime_os_dirs() }
	path := e.string_reference(os.vtmp_dir())
	opened := e.maybe_call_runtime_dirs_builtin('opendir', [Value(path)]) or { panic(err) }
	handle := opened.value as ReferenceValue
	assert !is_nil_reference(handle)
	assert e.runtime_os_dirs.len == 1
	mut foreign := create()
	foreign.string_reference(os.vtmp_dir())
	forged := foreign.memory_allocate(1) or { panic(err) }
	assert forged.allocation.address == handle.allocation.address
	mut rejected := false
	e.maybe_call_runtime_dirs_builtin('readdir', [Value(forged)]) or {
		assert err.msg().contains('not owned by this evaluator')
		rejected = true
	}
	assert rejected
	read := e.maybe_call_runtime_dirs_builtin('readdir', [Value(handle)]) or { panic(err) }
	entry := read.value as ReferenceValue
	assert !is_nil_reference(entry)
	record := e.reference_read(entry) or { panic(err) }
	assert record is StructValue
	if record is StructValue {
		name := record.fields['d_name'] or { panic('missing name') }
		assert name is ArrayValue
		if name is ArrayValue {
			assert name.is_fixed
			assert name.array_len() == 256
		}
	}
	rejected = false
	e.reference_byte(entry, entry.allocation.size) or { rejected = true }
	assert rejected
	closed := e.maybe_call_runtime_dirs_builtin('closedir', [Value(handle)]) or { panic(err) }
	assert closed.value == Value(i64(0))
	assert e.runtime_os_dirs.len == 0
	assert handle.allocation.freed
	assert entry.allocation.freed
	for name in ['readdir', 'closedir'] {
		rejected = false
		e.maybe_call_runtime_dirs_builtin(name, [Value(handle)]) or {
			assert err.msg().contains('invalid or closed directory stream')
			rejected = true
		}
		assert rejected
	}
	rejected = false
	e.reference_read(entry) or { rejected = true }
	assert rejected
}

fn test_eval_directory_streams_close_on_failure_and_reset() {
	$if windows {
		return
	}
	mut e := create()
	e.set_script_args(['probe', os.vtmp_dir()])
	mut rejected := false
	e.run_text('
import os
fn main() {
	stream := unsafe { C.opendir(&char(os.args[1].str)) }
	assert !isnil(stream)
	assert false, "directory cleanup probe"
}
') or {
		assert err.msg().contains('directory cleanup probe')
		rejected = true
	}
	assert rejected
	assert e.runtime_os_dirs.len == 0
	path := e.string_reference(os.vtmp_dir())
	opened := e.maybe_call_runtime_dirs_builtin('opendir', [Value(path)]) or { panic(err) }
	handle := opened.value as ReferenceValue
	assert e.runtime_os_dirs.len == 1
	e.run_text('fn main() {}') or { panic(err) }
	assert e.runtime_os_dirs.len == 0
	assert handle.allocation.freed
}

fn test_eval_directory_adapter_rejects_comptime() {
	mut e := create()
	e.comptime_mode = true
	e.maybe_call_runtime_dirs_builtin('opendir', [Value(ReferenceValue{ type_name: flat.source_type_charptr })]) or {
		assert err.msg().contains('not available at compile time')
		return
	}
	assert false
}
