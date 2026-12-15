module eval

import os
import runtime
import time
import v.flat
import v.parser
import v.pref

fn test_eval_native_fixed_string_array_updates_retain_bounded_views() {
	source := '
struct TextCache {
mut:
	values [32]string
}
fn put_text(mut values [32]string, slot int, text string) {
	values[slot] = text
}
fn main() {
	unsafe {
		mut cache := &TextCache(vcalloc(int(sizeof(TextCache))))
		put_text(mut cache.values, 0, "anchor")
		alias := &cache.values[0]
		for i in 0 .. 64 {
			text := if i % 2 == 0 { "alpha" } else { "omega" }
			put_text(mut cache.values, 31, text)
			assert *alias == "anchor"
			assert cache.values[15] == ""
			assert cache.values[31] == text
		}
		// Independent header writes must invalidate cached strings and their arrays.
		length := &int(&u8(alias) + sizeof(voidptr))
		*length = 2
		assert cache.values[0] == "an"
		(&u8(alias))[sizeof(voidptr)] = 1
		assert *alias == "a"
		assert cache.values[31] == "omega"
		put_text(mut cache.values, 0, "restored")
		assert *alias == "restored"
		assert cache.values[15] == ""
		println("fixed string cache and overlaps passed")
		free(cache)
	}
}
'
	dir := os.join_path(os.vtmp_dir(), 'eval_native_string_cache_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-no-prealloc', '-cc', @CCOMPILER, '-gc', 'none',
		'run', path])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.run_text(source) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout() == 'fixed string cache and overlaps passed\n'
	mut borrowed_views := 0
	for allocation in e.memory.allocations { borrowed_views += allocation.string_views.len }
	// Repeated typed updates must not deserialize the entire native array and
	// retain a fresh borrowed string view for every untouched slot on each call.
	assert borrowed_views <= 16, 'retained ${borrowed_views} borrowed views after bounded updates'
	assert e.memory.strings.len <= 32, 'retained ${e.memory.strings.len} string identities after bounded updates'
}

fn test_eval_nil_empty_string_reads_do_not_create_cached_views() {
	mut e := create()
	pointer := ReferenceValue{ type_name: flat.source_type_byteptr }
	initial := e.memory.strings.len
	for _ in 0 .. 128 {
		value := e.reference_string(pointer, 0) or { panic(err) }
		assert value.len == 0
		assert is_nil_reference(e.string_reference(value))
	}
	assert e.memory.strings.len == initial
	assert e.memory.allocations.len == 0
	assert e.memory.managed_strings.len == 0
}

fn vsh_eval_vlib_sources(module_name string, module_source string, app_name string, app_source string) (string, string) {
	vroot := os.real_path(os.dir(os.dir(os.dir(os.dir(@FILE)))))
	mut prefs := pref.new_preferences()
	prefs.vroot = vroot
	mut p := parser.Parser.new(prefs)
	p.parse_text(os.join_path(vroot, 'vlib', module_name, 'synthetic_c_init.c.v'), module_source)
	a := p.parse_text(app_name, app_source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut e := new(prefs)
	e.capture_output = true
	e.run_files(a) or { return e.stdout(), err.msg() }
	return e.stdout(), ''
}

fn test_run_text_parses_in_memory_without_temp_files() {
	nonexistent_tmp := os.join_path(os.vtmp_dir(), 'eval_mem_nonexistent_${os.getpid()}', 'missing')
	mut prev_env := map[string]?string{}
	for key in ['TMPDIR', 'TEMP', 'TMP'] {
		prev_env[key] = os.getenv_opt(key)
		os.setenv(key, nonexistent_tmp, true)
	}
	defer {
		for key, val in prev_env {
			if prev := val {
				os.setenv(key, prev, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	mut e := create()
	e.run_text('fn main() {\n\tprintln(2 + 40)\n}\n') or { panic(err) }
	assert e.stdout() == '42\n'
	file_nodes := e.a.nodes.filter(it.kind == .file)
	assert file_nodes.len > 0
	assert file_nodes.all(it.value == '<eval>.v'), 'run_text must parse in memory as <eval>.v, got `${file_nodes.map(it.value)}`'
}

fn test_eval_empty_vsh_allowed_and_empty_v_rejected() {
	prefs := pref.new_preferences()
	mut p_vsh := parser.Parser.new(prefs)
	a_vsh := p_vsh.parse_text('empty.vsh', '')
	mut e_vsh := new(prefs)
	e_vsh.capture_output = true
	e_vsh.run_files(a_vsh) or { panic(err) }
	assert e_vsh.stdout() == ''

	// Extensionless scripts set `has_vsh_source` (e.g. via `-raw-vsh-tmp-prefix`).
	mut p_extless := parser.Parser.new(prefs)
	mut a_extless := p_extless.parse_text('empty_script', '')
	a_extless.has_vsh_source = true
	mut e_extless := new(prefs)
	e_extless.capture_output = true
	e_extless.run_files(a_extless) or { panic(err) }
	assert e_extless.stdout() == ''

	mut p_v := parser.Parser.new(prefs)
	a_v := p_v.parse_text('empty.v', '')
	mut e_v := new(prefs)
	e_v.capture_output = true
	mut failed := false
	e_v.run_files(a_v) or {
		failed = true
		assert err.msg().contains('missing main.main entry point'), err.msg()
		[]Value{}
	}
	assert failed, 'empty .v file without main must still fail'
}

fn test_eval_vsh_dispatches_bare_os_calls_and_respects_local_and_selective_imports() {
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	a := p.parse_text('bare.vsh', "println(join_path('alpha', 'beta'))\n")
	mut e := new(prefs)
	e.capture_output = true
	e.run_files(a) or { panic(err) }
	assert e.stdout() == '${os.join_path('alpha', 'beta')}\n'

	// Local declaration shadows implicit os fallback.
	mut p_shadow := parser.Parser.new(prefs)
	a_shadow := p_shadow.parse_text('shadow.vsh',
		"fn join_path(a string, b string) string { return a + ':' + b }\nprintln(join_path('alpha', 'beta'))\n")
	mut e_shadow := new(prefs)
	e_shadow.capture_output = true
	e_shadow.run_files(a_shadow) or { panic(err) }
	assert e_shadow.stdout() == 'alpha:beta\n'

	// Explicit selective import takes precedence over implicit os fallback.
	mut p_sel := parser.Parser.new(prefs)
	p_sel.parse_text('probe.v',
		"module probe\npub fn join_path(a string, b string) string { return a + ':' + b }\n")
	a_sel := p_sel.parse_text('selective.vsh',
		"import probe { join_path }\nprintln(join_path('a', 'b'))\n")
	mut e_sel := new(prefs)
	e_sel.capture_output = true
	e_sel.run_files(a_sel) or { panic(err) }
	assert e_sel.stdout() == 'a:b\n'

	// Bare call to a V-defined os function (not in the os builtin shim list) uses
	// os parameter types for enum shorthand and mut writeback.
	out, msg := vsh_eval_vlib_sources('os',
		'module os\npub enum SyntheticMode {\n\tok = 7\n}\npub fn synthetic_v_os_helper(m SyntheticMode, mut acc int) int {\n\tacc += int(m)\n\treturn acc\n}\n',
		'bare_v_os.vsh',
		'mut n := 3\nres := synthetic_v_os_helper(.ok, mut n)\nprintln(res)\nprintln(n)\n')
	assert msg == '', msg
	assert out == '10\n10\n', out
}

fn test_eval_optional_enum_zero_values_remain_none() {
	for typ in ['Kind', 'Alias', 'Nested'] {
		mut e := create()
		e.run_text('enum Kind { first = 7 }
type Alias = Kind
type Nested = Alias
struct Box { kind ?${typ} }
fn main() {
	println(Box{}.kind == none)
	println(Box{kind: .first}.kind == none)
}
') or {
			panic(err)
		}
		assert e.stdout() == 'true\nfalse\n', typ
	}

	out, msg := vsh_eval_vlib_sources('probe',
		'module probe\npub enum Kind {\n\tunknown = C._IOLBF\n\tknown = 7\n}\n',
		'optional_enum.v',
		'import probe\ntype Mode = probe.Kind\nstruct Box { kind ?Mode }\nfn main() {\n\tprintln(Box{}.kind == none)\n\tprintln(Box{kind: .known}.kind == none)\n}\n')
	assert msg == '', msg
	assert out == 'true\nfalse\n', out
}

fn test_eval_defers_vlib_c_initializers_without_fabricating_values() {
	vroot := os.real_path(os.dir(os.dir(os.dir(os.dir(@FILE)))))
	mut prefs := pref.new_preferences()
	prefs.vroot = vroot
	c_vlib_path := os.join_path(vroot, 'vlib', 'os', 'synthetic_c_init.c.v')
	c_vlib_src := 'module os\npub enum SyntheticC {\n\ta = C.MISSING_CONST\n\tb\n\tc = 7\n}\nfn helper_with_param(leaked_param int) int {\n\treturn C.missing_fn(leaked_param)\n}\n__global synthetic_c_global = helper_with_param(99)\nfn init() {\n\tC.missing_init()\n}\n'

	mut p := parser.Parser.new(prefs)
	p.parse_text(c_vlib_path, c_vlib_src)
	a := p.parse_text('app.v', 'import os\nfn main() {\n\tprintln(int(os.SyntheticC.c))\n}\n')
	mut e := new(prefs)
	e.capture_output = true
	e.run_files(a) or { panic(err) }
	assert e.stdout() == '7\n'
	assert e.call_stack.len == 0, 'deferred vlib C init must unwind call_stack, got ${e.call_stack}'
	assert e.scopes.len == 0, 'deferred vlib C init must unwind scopes, got ${e.scopes.len}'

	// Parameters from a failed vlib C global helper must not leak into user scope.
	mut p_leak := parser.Parser.new(prefs)
	p_leak.parse_text(c_vlib_path, c_vlib_src)
	a_leak := p_leak.parse_text('leak.v', 'import os\nfn main() {\n\tprintln(leaked_param)\n}\n')
	mut e_leak := new(prefs)
	e_leak.capture_output = true
	mut leak_failed := false
	e_leak.run_files(a_leak) or {
		leak_failed = true
		assert err.msg().contains('unknown variable `leaked_param`'), err.msg()
		assert !err.msg().contains('synthetic_c_global'), err.msg()
		[]Value{}
	}
	assert leak_failed, 'failed vlib C helper parameters must not leak into user scopes'

	// Reading deferred C-backed enum variants must fail with a specific error across
	// qualified reads, bare reads without int(), const collisions, shorthand args,
	// option/alias expected types, struct defaults, and match targets.
	enum_mod_src := 'module probe\npub enum Kind {\n\tunknown = C._IOLBF\n\tfollower\n\tknown = 7\n}\n'
	bad_cases := {
		'qualified_unknown':  'import probe\nfn main() { println(int(probe.Kind.unknown)) }\n'
		'qualified_follower': 'import probe\nfn main() { println(int(probe.Kind.follower)) }\n'
		'unwrapped_unknown':  'import probe\nfn main() { x := probe.Kind.unknown\n\t_ = x }\n'
		'const_clash':        'import probe\nconst unknown = 9\nfn main() { println(probe.Kind.unknown) }\n'
		'shorthand_arg':      'import probe\nfn show(k probe.Kind) { println(int(k)) }\nfn main() { show(.unknown) }\n'
		'option_arg':         'import probe\nfn show(k ?probe.Kind) { _ = k }\nfn main() { show(.unknown) }\n'
		'alias_arg':          'import probe\ntype Alias = probe.Kind\nfn show(k Alias) { println(int(k)) }\nfn main() { show(.unknown) }\n'
		'struct_implicit':    'import probe\nstruct Box { kind probe.Kind }\nfn main() { println(int(Box{}.kind)) }\n'
		'struct_shorthand':   'import probe\nstruct Box { kind probe.Kind = .unknown }\nfn main() { println(int(Box{}.kind)) }\n'
		'struct_qualified':   'import probe\nstruct Box { kind probe.Kind = probe.Kind.unknown }\nfn main() { println(int(Box{}.kind)) }\n'
		'match_var':          "import probe\nfn main() { k := probe.Kind.known\n\tmatch k { .unknown { println('w') } else { println('k') } } }\n"
		'match_call_stmt':    "import probe\nfn kind() probe.Kind { return .known }\nfn main() { match kind() { .unknown { println('w') } else { println('k') } } }\n"
		'match_call_expr':    "import probe\nfn kind() probe.Kind { return .known }\nfn main() { println(match kind() { .unknown { 'w' } else { 'k' } }) }\n"
	}
	for case_name, app_src in bad_cases {
		out, msg := vsh_eval_vlib_sources('probe', enum_mod_src, '${case_name}.v', app_src)
		expected_field := if case_name == 'qualified_follower' {
			'probe.Kind.follower'
		} else {
			'probe.Kind.unknown'
		}
		assert msg.contains(expected_field), '${case_name}: expected `${expected_field}`, got out=`${out}` err=`${msg}`'
		assert msg.contains('not supported'), '${case_name}: ${msg}'
	}

	// Explicit field overrides and nested aliases to known members stay usable.
	for override_body in [
		'println(int(Box{kind: .known}.kind))',
		'println(int(Box{.known}.kind))',
	] {
		out, msg := vsh_eval_vlib_sources('probe', enum_mod_src, 'override.v',
			'import probe\nstruct Box { kind probe.Kind = .unknown }\nfn main() { ${override_body} }\n')
		assert msg == '', msg
		assert out == '7\n', out
	}
	alias_out, alias_msg := vsh_eval_vlib_sources('probe', enum_mod_src, 'nested_alias.v',
		"import probe\ntype Alias = probe.Kind\ntype Nested = Alias\nfn kind() Nested { return .known }\nfn main() {\n\tprintln(int(kind()))\n\tmatch kind() {\n\t\t.known { println('known') }\n\t\telse { println('wrong') }\n\t}\n}\n")
	assert alias_msg == '', alias_msg
	assert alias_out == '7\nknown\n', alias_out

	// Deferred enum member named `name` must not return the type-name string.
	name_out, name_msg := vsh_eval_vlib_sources('probe',
		'module probe\npub enum Kind { name = C._IOLBF\n\tknown = 7 }\n', 'enum_name.v',
		'import probe\nfn main() { println(probe.Kind.name) }\n')
	assert name_msg.contains('probe.Kind.name'), 'got out=`${name_out}` err=`${name_msg}`'

	// Transitive C-backed enum and const initializers remain deferred without breaking known members.
	trans_enum_out, trans_enum_msg := vsh_eval_vlib_sources('probe',
		'module probe\npub enum First { unknown = C._IOLBF }\npub enum Second { unknown = int(First.unknown)\n\tknown = 7 }\n',
		'trans_enum.v', 'import probe\nfn main() { println(int(probe.Second.known)) }\n')
	assert trans_enum_msg == '', trans_enum_msg
	assert trans_enum_out == '7\n', trans_enum_out

	trans_const_out, trans_const_msg := vsh_eval_vlib_sources('probe',
		'module probe\nconst c_flag = C._IOLBF\npub enum FromConst { unknown = c_flag\n\tknown = 7 }\n__global c_global = c_flag\n',
		'trans_const.v', 'import probe\nfn main() { println(int(probe.FromConst.known)) }\n')
	assert trans_const_msg == '', trans_const_msg
	assert trans_const_out == '7\n', trans_const_out

	// Deferred globals (direct, qualified, compound-assigned, or from interrupted fn init())
	// must fail instead of falling through to unrelated constants or partial state.
	for case_name, pair in {
		'unqualified_global': [
			'module probe\nfn make() int { return C._IOLBF }\n__global state = make()\npub fn get() int { return state }\n',
			'import probe\nconst state = 77\nfn main() { println(probe.get()) }\n',
		]
		'qualified_global':   [
			'module probe\n__global state = C._IOLBF\npub fn get() int { return probe.state }\n',
			'import probe\nconst state = 77\nfn main() { println(probe.get()) }\n',
		]
		'compound_global':    [
			'module probe\n__global state = C._IOLBF\npub fn bump() { state += 1 }\n',
			'import probe\nfn main() { probe.bump() }\n',
		]
		'partial_init':       [
			'module probe\n__global state = 1\nfn init() {\n\tstate = 5\n\tC.abs(-9)\n\tstate = 9\n}\npub fn get() int { return state }\n',
			'import probe\nfn main() { println(probe.get()) }\n',
		]
	} {
		out, msg := vsh_eval_vlib_sources('probe', pair[0], '${case_name}.v', pair[1])
		assert msg.contains('C-backed global `probe.state`'), '${case_name}: got out=`${out}` err=`${msg}`'
	}

	// Locals shadowing a deferred global and explicit reassignment still work.
	reinit_out, reinit_msg := vsh_eval_vlib_sources('probe',
		'module probe\n__global state = 1\nfn init() { C.abs(-9) }\npub fn local() int {\n\tstate := 41\n\treturn state\n}\npub fn reset() { state = 9 }\npub fn get() int { return state }\n',
		'reinit_global.v',
		'import probe\nfn main() {\n\tprintln(probe.local())\n\tprobe.reset()\n\tprintln(probe.get())\n}\n')
	assert reinit_msg == '', reinit_msg
	assert reinit_out == '41\n9\n', reinit_out

	// Non-C failures inside vlib .c.v globals and fn init() must still propagate.
	for kind, bad_vlib_src in {
		'global_panic': "module os\nfn boom() int {\n\tpanic('vlib_non_c_global')\n\treturn 0\n}\n__global broken_global = boom()\n"
		'init_panic':   "module os\nfn init() {\n\tpanic('vlib_non_c_init')\n}\n"
	} {
		out, msg := vsh_eval_vlib_sources('os', bad_vlib_src, '${kind}.v',
			'import os\nfn main() {}\n')
		assert msg.contains('vlib_non_c_'), '${kind}: got out=`${out}` err=`${msg}`'
	}

	// Non-os vlib .c.v modules with C-backed fn init() are also deferred cleanly.
	rand_out, rand_msg := vsh_eval_vlib_sources('rand',
		'module rand\nfn init() {\n\tC.missing_rand_init()\n}\npub fn val() int { return 42 }\n',
		'use_rand.v', 'import rand\nfn main() {\n\tprintln(rand.val())\n}\n')
	assert rand_msg == '', rand_msg
	assert rand_out == '42\n', rand_out

	// A non-vlib .c.v module (even under a directory named `vlib` without builtin/builtin.v)
	// must still run its fn init() and fail on bad C enums.
	fake_vlib := os.join_path(os.vtmp_dir(), 'eval_fake_vlib_${os.getpid()}', 'vlib')
	mut prefs_fake := pref.new_preferences()
	prefs_fake.vroot = vroot
	prefs_fake.module_search_paths = [fake_vlib]
	local_c_path := os.join_path(fake_vlib, 'localmod', 'localmod.c.v')
	mut p_local := parser.Parser.new(prefs_fake)
	p_local.parse_text(local_c_path,
		"module localmod\nfn init() {\n\tprintln('local-init')\n}\npub fn val() int { return 9 }\n")
	a_local := p_local.parse_text('use_local.v',
		'import localmod\nfn main() {\n\tprintln(localmod.val())\n}\n')
	mut e_local := new(prefs_fake)
	e_local.capture_output = true
	e_local.run_files(a_local) or { panic(err) }
	assert e_local.stdout() == 'local-init\n9\n'

	mut p_local_bad := parser.Parser.new(prefs_fake)
	p_local_bad.parse_text(local_c_path,
		'module localmod\npub enum BadLocal {\n\ta = C.MISSING_LOCAL\n}\n')
	a_local_bad := p_local_bad.parse_text('use_local_bad.v', 'import localmod\nfn main() {}\n')
	mut e_local_bad := new(prefs_fake)
	e_local_bad.capture_output = true
	mut local_bad_failed := false
	e_local_bad.run_files(a_local_bad) or {
		local_bad_failed = true
		assert err.msg().contains('unsupported native constant `C.MISSING_LOCAL`'), err.msg()
		[]Value{}
	}
	assert local_bad_failed, 'non-vlib .c.v enum error must not be deferred'
}

fn test_eval_host_files_preserve_results_and_metadata() {
	dir := os.join_path(os.vtmp_dir(), 'eval_host_files_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer { os.rmdir_all(dir) or {} }
	mut e := create()
	e.set_script_args(['probe', dir])
	e.run_text('import os
fn main() {
	dir := os.args[1]
	os.mkdir_all(dir) or { panic("mkdir failed") }
	path := os.join_path(dir, "sample.v")
	os.write_file(path, "alpha\\nbeta\\n") or { panic("write failed") }
	text := os.read_file(path) or { panic("read failed") }
	assert text == "alpha\\nbeta\\n"
	lines := os.read_lines(path) or { panic("lines failed") }
	assert lines == ["alpha", "beta"]
	bytes := os.read_bytes(path) or { panic("bytes failed") }
	assert bytes.len == 11
	assert bytes[0] == u8(97)
	assert sizeof(bytes[0]) == 1
	os.write_file_array(path, bytes) or { panic("write bytes failed") }
	assert (os.read_bytes(path) or { []u8{} }) == bytes
	entries := os.ls(dir) or { panic("ls failed") }
	assert entries == ["sample.v"]
	stat := os.stat(path) or { panic("stat failed") }
	lstat := os.lstat(path) or { panic("lstat failed") }
	assert stat.size == u64(11)
	assert stat.inode == lstat.inode
	assert stat.dev == lstat.dev
	assert int(stat.get_filetype()) == 1
	assert stat.get_mode().owner.read
	assert stat.mtime == os.file_last_mod_unix(path)
	assert os.file_size(path) == stat.size
	assert os.is_file(path)
	assert os.file_ext(path) == ".v"
	assert os.file_name(path) == "sample.v"
	assert os.base(path) == "sample.v"
	assert os.is_abs_path(os.abs_path(path))
	assert os.page_size() >= 4096
	assert os.real_path(path) == os.norm_path(os.join_path(os.real_path(dir), ".", "sample.v"))
	new_path := os.join_path(dir, "renamed.v")
	os.rename(path, new_path) or { panic("rename failed") }
	assert !os.exists(path)
	os.write_lines(new_path, ["one", "two"]) or { panic("write_lines failed") }
	assert (os.read_lines(new_path) or { []string{} }) == ["one", "two"]
	copy_path := os.join_path(dir, "copy.v")
	os.cp(new_path, copy_path) or { panic("copy failed") }
	mut protected := false
	os.cp(new_path, copy_path, fail_if_exists: true) or { protected = true }
	assert protected
	protected = false
	os.mv(new_path, copy_path, overwrite: false) or { protected = true }
	assert protected
	os.chmod(copy_path, 0o600) or { panic("chmod failed") }
	os.mv(copy_path, new_path) or { panic("move failed") }
	assert !os.exists(copy_path)
	os.rm(new_path) or { panic("rm failed") }
	os.rmdir(dir) or { panic("rmdir failed") }
	println("files")
}
') or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == 'files\n'
	assert !os.exists(dir)
}

fn test_eval_host_file_errors_take_or_branches() {
	dir := os.join_path(os.vtmp_dir(), 'eval_host_missing_${os.getpid()}')
	os.rmdir_all(dir) or {}
	mut e := create()
	e.set_script_args(['probe', dir])
	e.run_text('import os
fn load(path string) !string {
	return os.read_file(path)!
}
fn main() {
	path := os.args[1]
	assert (load(path) or { "fallback" }) == "fallback"
	assert (os.ls(path) or { ["missing"] }) == ["missing"]
	mut failed := false
	os.write_file(os.join_path(path, "child"), "data") or { failed = true }
	assert failed
	println("errors")
}
') or { panic(err) }
	assert e.stdout() == 'errors\n'
	result := e.maybe_call_runtime_os_builtin('stat', [Value(dir)]) or { panic(err) }
	assert result.found
	wrapped := result.value as StructValue
	assert (wrapped.fields['is_error'] or { void_value() }) == Value(true)
	host_error := (wrapped.fields['err'] or { panic('missing error') }) as StructValue
	assert e.value_string(host_error.fields['msg'] or { Value('') }).len > 0
	assert e.value_as_int(host_error.fields['code'] or { Value(i64(0)) }) or { i64(0) } != 0
}

fn test_eval_host_environment_preserves_missing_and_empty_values() {
	name := 'V_EVAL_HOST_ENV_${os.getpid()}'
	before := os.getenv_opt(name)
	defer {
		if value := before { os.setenv(name, value, true) } else { os.unsetenv(name) }
	}
	// The bridge reports what the host does. On Windows, `os.setenv` stores through the CRT,
	// where `_wputenv("NAME=")` removes the variable instead of keeping an empty value.
	empty_value := $if windows { 'missing' } $else { '' }
	os.setenv(name, '', true)
	assert (os.getenv_opt(name) or { 'missing' }) == empty_value
	os.unsetenv(name)
	mut e := create()
	e.set_script_args(['probe', name, empty_value])
	e.run_text('import os
fn main() {
	name := os.args[1]
	assert (os.getenv_opt(name) or { "missing" }) == "missing"
	assert os.setenv(name, "", true) == 0
	assert (os.getenv_opt(name) or { "missing" }) == os.args[2]
	assert os.setenv(name, "first", true) == 0
	assert os.setenv(name, "second", false) == 0
	assert os.getenv(name) == "first"
	environment := os.environ()
	assert environment[name] == "first"
	assert os.unsetenv(name) == 0
	assert (os.getenv_opt(name) or { "missing" }) == "missing"
	println("environment")
}
') or { panic(err) }
	assert e.stdout() == 'environment\n'
}

fn test_eval_host_working_directory_and_root_queries() {
	dir := os.join_path(os.vtmp_dir(), 'eval_host_cwd_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	cwd := os.getwd()
	defer {
		os.chdir(cwd) or {}
		os.rmdir_all(dir) or {}
	}
	mut e := create()
	e.set_script_args(['probe', dir, os.executable(), os.home_dir(), os.cache_dir(), os.vtmp_dir()])
	e.run_text('import os
fn main() {
	os.chdir(os.args[1]) or { panic("chdir failed") }
	assert os.getwd() == os.real_path(os.args[1])
	assert os.executable() == os.args[2]
	assert os.home_dir() == os.args[3]
	assert os.cache_dir() == os.args[4]
	assert os.vtmp_dir() == os.args[5]
	println("paths")
}
') or { panic(err) }
	assert e.stdout() == 'paths\n'
}

fn test_eval_host_adapters_remain_unavailable_to_comptime() {
	mut e := create()
	e.comptime_mode = true
	e.maybe_call_runtime_os_builtin('getwd', []) or {
		assert err.msg() == 'vmeta: host operation `os.getwd` is not available at compile time'
		return
	}
	assert false
}

fn test_eval_host_file_handles_preserve_position_and_closed_identity() {
	path := os.join_path(os.vtmp_dir(), 'eval_host_handle_${os.getpid()}.txt')
	defer { os.rm(path) or {} }
	mut e := create()
	e.set_script_args(['probe', path])
	e.run_text('import os
fn main() {
	path := os.args[1]
	mut file := os.create(path) or { panic("create failed") }
	assert file.is_opened
	assert (file.write_string("first") or { -1 }) == 5
	assert (file.writeln(" line") or { -1 }) == 6
	assert (file.tell() or { i64(-1) }) == 11
	file.flush()
	assert (os.read_file(path) or { "" }) == "first line\\n"
	mut alias := file
	file.close()
	assert !file.is_opened
	mut append := os.open_append(path) or { panic("append failed") }
	assert (alias.write_string("bad") or { -1 }) == -1
	assert (append.write([u8(65), 0, 66]) or { -1 }) == 3
	append.close()
	mut input := os.open(path) or { panic("open failed") }
	assert input.read_bytes_at(3, 11) == [u8(65), 0, 66]
	assert input.read_bytes(5) == "first".bytes()
	input.close()
	mut sequential := os.open(path) or { panic("reopen failed") }
	mut buffer := []u8{len: 20}
	assert (sequential.read(mut buffer) or { -1 }) == 14
	assert buffer[..5] == "first".bytes()
	read := sequential.read(mut buffer) or {
		assert err is os.Eof
		0
	}
	assert read == 0
	sequential.close()
	println("handles")
}
') or { panic(err) }
	assert e.stdout() == 'handles\n'
	mut expected := 'first line\n'.bytes()
	expected << [u8(65), 0, 66]
	assert os.read_bytes(path) or { []u8{} } == expected
}

fn test_eval_host_file_cleanup_closes_unreturned_handles() {
	path := os.join_path(os.vtmp_dir(), 'eval_host_cleanup_${os.getpid()}.txt')
	defer { os.rm(path) or {} }
	mut e := create()
	opened := e.maybe_call_runtime_os_builtin('create', [Value(path)]) or { panic(err) }
	assert opened.found
	assert e.runtime_os_files.len == 1
	e.close_runtime_os_files()
	assert e.runtime_os_files.len == 0
}

fn test_eval_host_file_buffers_and_vectored_output_use_managed_pointers() {
	path := os.join_path(os.vtmp_dir(), 'eval_host_buffers_${os.getpid()}.txt')
	defer { os.rm(path) or {} }
	mut e := create()
	e.set_script_args(['probe', path])
	e.run_text('import os
struct C.iovec {
	iov_base voidptr
	iov_len uint
}
fn C.writev(int, &C.iovec, int) int
fn main() {
	mut file := os.create(os.args[1]) or { panic("create failed") }
	first := "prefix:"
	unsafe { file.write_full_buffer(first.str, uint(first.len)) or { panic("buffer write failed") } }
	file.flush()
	left := "abc"
	right := "def"
	vectors := [C.iovec{ iov_base: left.str, iov_len: uint(left.len) },
		C.iovec{ iov_base: right.str, iov_len: uint(right.len) }]
	assert unsafe { C.writev(file.fd, &vectors[0], 2) } == 6
	assert unsafe { C.writev(-1, &vectors[0], 2) } == -1
	assert C.errno == C.EBADF
	file.close()
	assert (os.read_file(os.args[1]) or { "" }) == "prefix:abcdef"
	println("buffers")
}
') or { panic(err) }
	assert e.stdout() == 'buffers\n'
}

fn test_eval_host_file_read_uses_registered_mutable_parameter_signature() {
	dir := os.join_path(os.vtmp_dir(), 'eval_host_read_signature_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'input.txt')
	os.write_file(path, 'abcdefghij') or { panic(err) }
	source := os.join_path(dir, 'read.v')
	os.write_file(source, 'import os
struct Buffer { mut: data []u8 }
fn main() {
	mut input := os.open(os.args[1]) or { panic(err) }
	mut backing := []u8{len: 8, init: u8(90)}
	alias := unsafe { backing[..] }
	pointer := unsafe { &backing[1] }
	mut view := unsafe { backing[1..6] }
	assert (input.read(mut view) or { panic(err) }) == 5
	assert backing == [u8(90), 97, 98, 99, 100, 101, 90, 90]
	assert alias[1] == u8(97)
	assert unsafe { *pointer } == u8(97)
	mut buffer := Buffer{data: []u8{len: 8, init: u8(88)}}
	field_alias := unsafe { buffer.data[..] }
	assert (input.read(mut buffer.data) or { panic(err) }) == 5
	assert buffer.data == [u8(102), 103, 104, 105, 106, 88, 88, 88]
	assert field_alias[0] == u8(102)
	assert (input.read(mut buffer.data) or { 0 }) == 0
	assert buffer.data[0] == u8(102)
	input.close()
	mut again := os.open(os.args[1]) or { panic(err) }
	unsafe {
		storage := malloc(12)
		vmemset(storage, 81, 12)
		mut native := []u8(array{data: storage, len: 12, cap: 12, element_size: 1})
		assert (again.read(mut native) or { panic(err) }) == 10
		assert native[0] == u8(97)
		assert native[9] == u8(106)
		assert native[10] == u8(81)
		assert (&u8(storage))[0] == u8(97)
		free(storage)
	}
	again.close()
	println("read")
}
') or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', source,
		path])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.set_script_args([source, path])
	mut p := parser.Parser.new(&e.prefs)
	// Loading the actual declaration gives read its mut []u8 parameter, so the
	// evaluator passes a managed reference instead of an untyped array value.
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'os', 'file.c.v'))
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'os', 'os.c.v'))
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout() == 'read\n'
}

fn test_eval_runtime_time_preserves_calendar_and_fractional_timestamps() {
	mut e := create()
	e.run_text('import time
fn main() {
	t := time.unix_nanosecond(1_700_000_000, 123_456_789)
	assert t.year == 2023
	assert t.month == 11
	assert t.day == 14
	assert t.hour == 22
	assert t.minute == 13
	assert t.second == 20
	assert t.nanosecond == 123_456_789
	assert t.unix() == i64(1_700_000_000)
	assert t.unix_milli() == i64(1_700_000_000_123)
	assert t.unix_micro() == i64(1_700_000_000_123_456)
	assert t.unix_nano() == i64(1_700_000_000_123_456_789)
	assert t.is_utc()
	assert t.str() == "2023-11-14 22:13:20"
	assert t.format_ss_milli() == "2023-11-14 22:13:20.123"
	assert t.add(2 * time.second).unix() == i64(1_700_000_002)
	assert t.add_seconds(-2).unix() == i64(1_699_999_998)
	assert t.add_days(1).day == 15
	assert time.unix_nano(1_700_000_000_123_456_789).nanosecond == 123_456_789
	assert time.unix_micro(1_700_000_000_123_456).nanosecond == 123_456_000
	assert time.unix_milli(1_700_000_000_123).nanosecond == 123_000_000
	assert time.unix(0).year == 1970
	assert time.unix(0).unix() == i64(0)
	println("timestamps")
}
') or { panic(err) }
	assert e.stdout() == 'timestamps\n'
}

fn test_eval_runtime_clocks_and_duration_units() {
	mut e := create()
	e.run_text('import time
fn main() {
	before := time.sys_mono_now()
	now := time.now()
	after := time.sys_mono_now()
	assert after >= before
	assert now.year >= 1970
	assert time.utc().is_utc()
	assert time.since(time.unix(0)).seconds() > 0
	assert time.until(time.unix(0)).nanoseconds() < 0
	assert time.second.nanoseconds() == i64(1_000_000_000)
	assert time.second.microseconds() == i64(1_000_000)
	assert time.second.milliseconds() == i64(1_000)
	assert time.second.seconds() == 1.0
	assert time.minute.minutes() == 1.0
	assert time.hour.hours() == 1.0
	assert time.millisecond.str() == "1.000ms"
	assert time.microsecond.str() == "1.000us"
	time.sleep(0)
	println("clocks")
}
') or { panic(err) }
	assert e.stdout() == 'clocks\n'
}

fn test_eval_runtime_used_memory_query() {
	if amount := runtime.used_memory() {
		assert amount > 0
		mut e := create()
		e.run_text('import runtime
fn main() {
	used := runtime.used_memory() or { panic(err) }
	assert used > 0
	assert sizeof(used) == sizeof(u64)
}
') or { panic(err) }
	}
}

fn test_eval_runtime_stopwatch_pause_stop_restart_and_pointer_receivers() {
	mut e := create()
	e.run_text('import time
fn main() {
	mut sw := time.new_stopwatch(auto_start: false)
	assert sw.elapsed().nanoseconds() == i64(0)
	mut pointer := &sw
	pointer.start()
	assert sw.start > 0
	sw.stop()
	stopped := sw.elapsed().nanoseconds()
	assert stopped >= 0
	assert sw.elapsed().nanoseconds() == stopped
	sw.pause()
	assert sw.start == u64(0)
	assert sw.elapsed().nanoseconds() == stopped
	sw.start()
	sw.stop()
	assert sw.elapsed().nanoseconds() >= stopped
	pointer.restart()
	assert sw.start > 0
	assert sw.end == u64(0)
	sw.pause()
	assert sw.elapsed().nanoseconds() >= 0
	println("stopwatch")
}
') or { panic(err) }
	assert e.stdout() == 'stopwatch\n'
}

fn test_eval_runtime_cpu_and_memory_queries_match_host() {
	previous := os.getenv_opt('VJOBS')
	defer {
		if value := previous { os.setenv('VJOBS', value, true) } else { os.unsetenv('VJOBS') }
	}
	os.setenv('VJOBS', '3', true)
	mut e := create()
	e.run_text('import runtime
fn main() {
	assert runtime.nr_jobs() == 3
	println(runtime.nr_cpus())
	println(runtime.is_64bit())
	println(runtime.is_little_endian())
	println(runtime.total_memory() or { uint(0) })
}
') or { panic(err) }
	amount := runtime.total_memory() or { uint(0) }
	assert e.stdout() == '${runtime.nr_cpus()}\n${runtime.is_64bit()}\n${runtime.is_little_endian()}\n${amount}\n'
}

fn test_eval_runtime_time_round_trips_local_and_utc_values() {
	mut e := create()
	for value in [time.now(), time.utc(), time.unix(0), time.unix(-1)] {
		wrapped := e.runtime_time_value(value)
		restored := e.runtime_time_from_value(wrapped) or { panic(err) }
		assert restored.unix() == value.unix()
		assert restored.nanosecond == value.nanosecond
		assert restored.is_local == value.is_local
		assert restored.year == value.year
		assert restored.month == value.month
		assert restored.day == value.day
	}
}

fn test_eval_runtime_clock_queries_are_rejected_at_compile_time() {
	mut e := create()
	e.comptime_mode = true
	e.maybe_call_runtime_time_builtin('time', 'now', []) or {
		assert err.msg() == 'vmeta: host operation `time.now` is not available at compile time'
		return
	}
	assert false
}
