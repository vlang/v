import arrays.parallel
import os
import v.cmdexec
import v.tempname

const ownership_build_modes = [[]string{}, ['-no-parallel']]

fn ownership_output(prefix string, mode []string) string {
	return prefix + if mode.len == 0 { '_parallel' } else { '_serial' }
}

const ownership_cleanup_dir = os.join_path(os.vtmp_dir(), 'ownership_cleanup_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(ownership_cleanup_dir) or {}
}

// Build each GC mode on first use so either test can run independently.
fn ownership_cleanup_binaries(gc_mode string) ![]string {
	prefix := os.join_path(ownership_cleanup_dir, gc_mode)
	suffix := $if windows { '.exe' } $else { '' }
	outputs := ownership_build_modes.map(ownership_output(prefix, it) + suffix)
	if outputs.all(os.is_file(it)) {
		return outputs
	}
	root := os.join_path(ownership_cleanup_dir, 'src_${gc_mode}')
	os.mkdir_all(root)!
	write_ownership_cleanup_sources(root, gc_mode)!
	flags := if gc_mode == 'vgc' { ['-keepc'] } else { []string{} }
	mut commands := [][]string{}
	for i, mode in ownership_build_modes {
		commands << ['-nocache', '-ownership', '-d', 'ownership', '-autofree', '-gc', gc_mode,
			'-no-prealloc', ...flags, ...mode, '-o', outputs[i], root]
	}
	// Keep the retained C files with the binaries until both tests finish.
	results := parallel.amap(commands, fn (args []string) os.Result {
		return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
			'VTMP': ownership_cleanup_dir
		})
	}, workers: 2)
	for result in results {
		assert result.exit_code == 0, result.output
	}
	return outputs
}

fn write_ownership_cleanup_sources(root string, gc_mode string) ! {
	mut fixture := "type Value = int | string

fn clear_map[F](field &F) {
	mut target := unsafe { field }
	target.clear()
}

fn free_map[F](field &F) {
	mut target := unsafe { field }
	// The caller relinquishes the backing storage through this pointer.
	unsafe { target.free() }
}

fn check_string_clear() {
	mut items := map[string]Value{}
	items['key'] = Value('value')
	clear_map(&items)
	print('clear string map ')
	println(items.len)
}

fn check_string_free() {
	mut items := map[string]Value{}
	items['key'] = Value('value')
	free_map(&items)
	print('free string map ')
	println(items.len)
}
"
	os.write_file(os.join_path(root, 'key_lifetime.v'), "fn check_string_key_lifetime() {
	mut values := map[string]int{}
	for i in 0 .. 64 {
		key := 'stored-key-\${i}'
		values[key] = i + 1
	}
	for i in 0 .. 64 {
		assert values['stored-key-\${i}'] == i + 1
	}
	keys := values.keys()
	values.clear()
	assert values.len == 0
	assert keys.len == 64
	for key in keys {
		assert key.starts_with('stored-key-')
	}
	for i in 0 .. 64 {
		values['next-key-\${i}'] = i + 1
	}
	for i in 0 .. 64 {
		assert values['next-key-\${i}'] == i + 1
	}
	unsafe { values.free() }
	assert values.len == 0
	println('ok')
}
")!
	mut calls := ['\tcheck_string_clear()', '\tcheck_string_free()']
	if gc_mode == 'none' {
		fixture += "
fn check_int_clear() {
	mut items := map[int]Value{}
	items[1] = Value('value')
	clear_map(&items)
	print('clear integer map ')
	println(items.len)
}
"
		calls << '\tcheck_int_clear()'
	}
	calls << '\tcheck_string_key_lifetime()'
	os.write_file(os.join_path(root, 'maps.v'), fixture + '\nfn check_maps() {\n${calls.join('\n')}\n}\n')!
	runtime_source := os.read_file(@VEXEROOT + '/vlib/v/compiler_tests/testdata/ownership_match_scope_runtime.vv')!
	mut scope := runtime_source.replace_once('fn main()', 'fn check_match_scope()')
	if gc_mode == 'vgc' {
		scope += '\n' + ownership_match_scope_compile_only
	}
	os.write_file(os.join_path(root, 'scope.v'), scope)!
	os.write_file(os.join_path(root, 'main.v'), "fn main() {
	match arguments()[1] {
		'maps' { check_maps() }
		'scope' { check_match_scope() }
		else { panic('unknown fixture') }
	}
}
")!
}

fn test_ownership_map_clear_and_string_key_lifetime() {
	for gc_mode in ['vgc', 'none'] {
		mut expected := ['clear string map 0', 'free string map 0']
		if gc_mode == 'none' {
			expected << 'clear integer map 0'
		}
		expected << 'ok'
		for output in ownership_cleanup_binaries(gc_mode)! {
			run := os.exec([output, 'maps'])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space().split_into_lines() == expected, run.output
		}
	}
}

const ownership_match_scope_compile_only = "fn parse(s string) string {
	for {
		if s.len > 0 {
			match s[0] {
				`a` {}
				else {}
			}
			if s.len > 1 {
				continue
			}
			value := s[0..1]
			println(value)
			continue
		}
		break
	}
	return s
}

@[markused]
fn compile_only_match_scope() {
	println(parse('abc'))
}
"

fn test_ownership_match_scope_runtime_with_simple_and_staged_subjects() {
	for gc_mode in ['none', 'vgc'] {
		for i, output in ownership_cleanup_binaries(gc_mode)! {
			mode := ownership_build_modes[i]
			if gc_mode == 'vgc' {
				c_prefix := os.file_name(output) + '.'
				retained := os.ls(ownership_cleanup_dir)!.filter(it.starts_with(c_prefix) && it.ends_with('.tmp.c'))
				assert retained.len == 1, 'expected one retained C file for ${output}, got ${retained}'
				generated := os.read_file(os.join_path(ownership_cleanup_dir, retained[0]))!
				assert generated.contains('compile_only_match_scope(void) {'), '${mode}: compile-only function missing'
				assert generated.contains('parse(string s) {'), '${mode}: parse function missing'
			}
			run := os.exec([output, 'scope'])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == 'ok', run.output
		}
	}
}

fn test_propagation_defers_preserve_lexical_destructor_order() {
	root := os.join_path(os.vtmp_dir(), 'ownership_propagation_scope_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@DIR, 'testdata', 'ownership_propagation_scope.vv'), source)!
	expected := 'body 5\ndrop 5\nbody 1\ndrop 1\ntake 2\ndrop 2\nbody 3\ndrop 3\nresult-defer\nresult-defer\nresult-failed\nbody 4\ndrop 4\noption-defer\noption-defer\noption-failed\npanic-defer'
	for mode in ['-autofree', '-ownership'] {
		result := cmdexec.run_with_timeout(@VEXE, [mode, '-gc', 'none', '-no-parallel', '-o',
			os.join_path(root, mode.trim_left('-')), 'run', source], 180_000)
		assert result.exit_code == 0, '${mode}: ${result.output}'
		assert result.output.trim_space() == expected, '${mode}: ${result.output}'
	}
}

// Inspect generated cleanup independently of the existing aliased-Option C layout limitation.
fn test_aliased_option_propagation_keeps_cleanup_after_local_declaration() {
	root := os.join_path(os.vtmp_dir(), 'ownership_alias_propagation_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, r"module main
type Maybe = ?int
struct Resource implements Drop { id int }
fn (mut r Resource) drop() { println('drop ${r.id}') }
fn (mut r Resource) free() { r.drop() }
fn maybe() ?int { return 1 }
fn alias_option_path(ok bool) Maybe {
 defer { unsafe { println('alias-option-defer') } }
 _ := maybe()?
 if ok { local := Resource{id: 7}; println(local.id) }
 return 1
}
fn main() { _ := alias_option_path(true) or { 0 } }
")!
	output := os.join_path(root, 'main.c')
	for mode in ['-autofree', '-ownership'] {
		result := cmdexec.run(@VEXE, [mode, '-gc', 'none', '-no-parallel', '-o', output, source])
		assert result.exit_code == 0, result.output
		code := os.read_file(output)!
		definitions := code.split_into_lines().filter(it.contains('alias_option_path(') && it.trim_space().ends_with('{'))
		assert definitions.len == 1, '${definitions}'
		start := code.index(definitions[0]) or { panic('missing alias function') }
		end := code[start..].index('\n}\n') or { panic('missing function end') }
		body := code[start..start + end]
		declaration := body.index(' local =') or { panic('missing local declaration') }
		cleanup := body.index('&local') or {
			body.index('&(local)') or { panic('missing local cleanup') }
		}
		assert cleanup > declaration, body
	}
}

fn test_ownership_flags_select_target_branches_and_files() {
	root := os.join_path(os.temp_dir(), 'ownership_target_define_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main

import sync.arc

fn main() {
	$if ownership ? {
		assert selected_mode() == "ownership"
		value := arc.new(7)
		cloned := value.clone()
		assert *cloned.get() == 7
		assert value.strong_count() == 2
		println("ok")
	} $else {
		$compile_error("ownership flag did not define the target option")
	}
}
')!
	os.write_file(os.join_path(root, 'selected_d_ownership.v'), 'module main
fn selected_mode() string { return "ownership" }
')!
	os.write_file(os.join_path(root, 'selected_notd_ownership.v'), 'module main
$compile_error("ownership flag selected the non-ownership file")
')!
	mut commands := [][]string{}
	for i, flag in ['-ownership', '--ownership', '-autofree'] {
		for mode in ownership_build_modes {
			output := ownership_output(os.join_path(root, 'app_${i}'), mode)
			commands << [@VEXE, '-no-memory-limit', '-nocache', '-cc', 'clang', flag, ...mode,
				'-o', output, 'run', root]
		}
	}
	results := parallel.amap(commands, fn (command []string) os.Result {
		return os.exec(command)
	}, workers: 3)
	for i, out in results {
		assert out.exit_code == 0, '${commands[i]}: ${out.output}'
		assert out.output.trim_space() == 'ok', out.output
	}
}

fn test_toml_decode_with_ownership() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_ownership_toml_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v3_ownership_toml.v')
	os.write_file(source, r'
module main

import toml

struct CommonStruct {
	field string
}

fn main() {
	doc := toml.parse_text("field = \"some\"\nparent.child = \"nested\"\n[section]\nkey = \"yes\"")!
	decoded := doc.decode[CommonStruct]()!
	assert decoded.field == "some"
	assert doc.value("parent.child").string() == "nested"
	assert doc.value("section.key").string() == "yes"
}
')!
	for mode in ['-no-parallel', '', '-autofree -no-parallel', '-autofree'] {
		out := cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-ownership', '-d', 'ownership',
			...(os.split_args(mode) or { panic(err) }), 'run', source], '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
		assert out.exit_code == 0, out.output
	}
}

fn test_generic_ownership_implicit_reference_coercions() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_generic_coercion_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v_generic_coercion_input.v')
	output := os.join_path(root, 'v_generic_coercion_program')
	os.write_file(source, "interface Matcher {
\tfind() int
}

struct MatcherRef {}

fn (MatcherRef) find() int {
\treturn 1
}

struct Searcher {}

struct Path {
\tvalue string
}

fn (mut searcher Searcher) search(matcher &Matcher, path &Path) int {
\treturn matcher.find() + path.value.len
}

struct ColorSpec {
\tvalue int
}

struct Colors {
\tmatched ColorSpec
}

fn (colors &Colors) matched() &ColorSpec {
\treturn &colors.matched
}

fn set_color(spec ColorSpec) int {
\treturn spec.value
}

fn run[T](mut path Path, colors &Colors) int {
\tmut searcher := Searcher{}
\tmatcher := MatcherRef{}
\treturn searcher.search(matcher, &path) + set_color(colors.matched())
}

fn main() {
\tmut path := Path{value: 'abc'}
\tcolors := Colors{
\t\tmatched: ColorSpec{value: 2}
\t}
\tassert run[int](mut path, &colors) == 6
\tprintln('ok')
}
") or {
		panic(err)
	}
	compile :=
		cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-nocache',
			'-no-parallel', '-o', output, source], '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
	assert compile.exit_code == 0, compile.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}
