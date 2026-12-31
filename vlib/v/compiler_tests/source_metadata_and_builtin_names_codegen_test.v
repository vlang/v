import os
import v.cmdexec
import v.tempname

fn test_debug_flags_select_v_or_c_source_positions() {
	root := os.join_path(os.vtmp_dir(), 'debug_lines_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[noinline]
fn boom(x int) int {
 return 10 / x
}
fn main() {
 println(boom(2))
}
')!
	path := os.real_path(source).replace('\\', '/').replace('"', '\\"')
	modes := ['-g', '-g -no-parallel', '-cg', '']
	mut jobs := []thread os.Result{}
	mut outputs := []string{}
	for i, flags in modes {
		output := os.join_path(root, 'main_${i}.c')
		outputs << output
		args := os.split_args(flags) or { panic(err) }
		jobs << spawn os.exec([@VEXE, ...args, '-o', output, source])
	}
	for i, result in jobs.wait() {
		flags := modes[i]
		assert result.exit_code == 0, result.output
		generated := os.read_file(outputs[i])!
		if flags.starts_with('-g') {
			assert generated.contains('#line 2 "${path}"\n'), 'missing V function line directive for ${flags}'
			assert generated.contains('#line 3 "${path}"\n'), 'missing V statement line directive for ${flags}'
			assert generated.contains('#line 1 "<generated>"\n')
		} else {
			assert !generated.contains('#line ')
		}
	}
}

fn test_c_debug_build_keeps_the_source_named_by_debug_information() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_source_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("debug source") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	result := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source])
	assert result.exit_code == 0, result.output
	// The driver names the retained directory after the final executable file.
	dir_prefix := '.${os.base(executable)}.v3cc.'
	dirs := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert dirs.len == 1, dirs.str()
	generated := os.read_file(os.join_path(root, dirs[0], 'src.c'))!
	assert generated.contains('debug source')
	assert !generated.contains('#line ')
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'debug source'
}

fn test_macos_clang_debug_symbols_follow_the_final_binary() {
	$if !macos {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	dwarfdump := os.find_abs_path_of_executable('dwarfdump') or { return }
	_ := os.find_abs_path_of_executable('dsymutil') or { return }
	root := os.join_path(os.vtmp_dir(), 'debug_symbols_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'debug_position.v')
	os.write_file(source, '@[noinline]
fn debug_position() int {
 return 42
}
fn main() {
 println(debug_position())
}
')!
	modes := ['-g', '-cg']
	executables := modes.map(os.join_path(root, 'program_${it.all_after('-')}'))
	mut jobs := []thread os.Result{}
	for i, flags in modes {
		jobs << spawn os.exec([@VEXE, flags, '-gc', 'none', '-nocache', '-cc', clang, '-o',
			executables[i], source])
	}
	for i, build in jobs.wait() {
		flags := modes[i]
		executable := executables[i]
		assert build.exit_code == 0, build.output
		bundle := executable + '.dSYM'
		assert os.is_dir(bundle), 'missing debug symbols beside ${executable}'
		symbols := os.exec(['${dwarfdump}', '--debug-info', '--name=debug_position', '${bundle}'])
		assert symbols.exit_code == 0, symbols.output
		if flags == '-g' {
			assert symbols.output.contains(os.real_path(source)), symbols.output
		} else {
			assert symbols.output.contains('src.c'), symbols.output
			assert !symbols.output.contains('debug_position.v'), symbols.output
		}
	}
}

fn test_at_mod_codegen_in_named_module() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'v_at_mod_${tempname.unique_token()}')
	os.mkdir(tmp_dir)!
	defer { os.rmdir_all(tmp_dir) or {} }

	module_test_src := os.join_path(tmp_dir, 'v_at_mod_module_test.v')
	module_test_bin := os.join_path(tmp_dir, 'v_at_mod_module_test')
	os.write_file(module_test_src,
		"module sample\n\nfn test_at_mod() {\n\tassert @MOD == 'sample'\n}\n")!
	module_test_result := os.exec([@VEXE, module_test_src, '-o', module_test_bin])
	assert module_test_result.exit_code == 0, module_test_result.output
}

fn test_main_pseudo_vars_and_imported_embed() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'v_main_pseudo_embed_${tempname.unique_token()}')
	assets := os.join_path(tmp_dir, 'assets')
	os.mkdir_all(assets)!
	defer { os.rmdir_all(tmp_dir) or {} }
	os.write_file(os.join_path(tmp_dir, 'v.mod'), 'Module { name: "imported_embed" }\n')!
	os.write_file(os.join_path(assets, 'payload.txt'), 'hello')!
	os.write_file(os.join_path(tmp_dir, 'v_file_line_main.v'),
		"fn file_line() {\n\tgot := @FILE_LINE\n\texpected := 'v_file_line_main.v:' + @LINE.str()\n\tprintln(got)\n\tprintln(expected)\n}\n")!
	os.write_file(os.join_path(tmp_dir, 'variables.v'), "fn variables() {
	assert @MOD == 'main'
	\$if '@OS' == @OS {
		println('wrong')
	} \$else {
		println('ok')
	}
}
")!
	os.write_file(os.join_path(assets, 'assets.v'), "module assets\n\npub fn message() string {\n\tdata := \$embed_file('payload.txt')\n\treturn data.to_string()\n}\n")!
	os.write_file(os.join_path(tmp_dir, 'imported_embed.v'), "import assets\n\nfn imported_embed() {\n\tassert assets.message() == 'hello'\n}\n")!
	os.write_file(os.join_path(tmp_dir, 'main.v'), "module main

fn main() {
	match arguments()[1] {
		'variables' { variables() }
		'file_line' { file_line() }
		'imported_embed' { imported_embed() }
		else { panic('unknown fixture') }
	}
}
")!
	bin := os.join_path(tmp_dir, 'program')
	compile := os.exec([@VEXE, '-nocache', '-o', bin, tmp_dir])
	assert compile.exit_code == 0, compile.output
	for fixture, expected in {
		'variables':      'ok\n'
		'file_line':      'v_file_line_main.v:2\nv_file_line_main.v:3\n'
		'imported_embed': ''
	} {
		run := os.exec([bin, fixture])
		assert run.exit_code == 0, '${fixture}: ${run.output}'
		assert run.output == expected, '${fixture}: ${run.output}'
	}
}

// Both the literal asset path and @FILE resolve beside the source file.
fn test_embed_file_resolves_paths_from_relative_subdir() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'v_embed_file_at_file_codegen_${tempname.unique_token()}')
	os.mkdir_all(os.join_path(tmp_dir, 'sub'))!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	os.write_file(os.join_path(tmp_dir, 'sub', 'payload.txt'), 'hello')!
	src := os.join_path(tmp_dir, 'sub', 'main.v')
	bin := os.join_path(tmp_dir, 'main')
	os.write_file(src, "fn main() {
	payload := \$embed_file('payload.txt')
	assert payload.len == 5
	assert payload.to_string() == 'hello'

	data := \$embed_file(@FILE)
	assert data.len > 0
	assert data.to_string().contains('relative @FILE embed marker')
}

// relative @FILE embed marker
")!
	result := cmdexec.run_in(@VEXE, ['sub/main.v', '-o', bin], tmp_dir)
	assert result.exit_code == 0, result.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
}

// test_prod_embed_file_keeps_bytes_after_source_removed validates that -prod
// embeds do not reload the asset at runtime.
fn test_prod_embed_file_keeps_bytes_after_source_removed() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'v_prod_embed_file_codegen_${tempname.unique_token()}')
	os.mkdir(tmp_dir)!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	payload := os.join_path(tmp_dir, 'payload.txt')
	os.write_file(payload, 'original payload')!
	src := os.join_path(tmp_dir, 'main.v')
	bin := os.join_path(tmp_dir, 'main')
	// Production programs omit assertions, so check the embedded bytes in the test.
	os.write_file(src,
		"fn main() {\n\tdata := \$embed_file('payload.txt')\n\tprint(data.to_string())\n}\n")!
	result := os.exec([@VEXE, '-prod', '-no-prod-options', src, '-o', bin])
	assert result.exit_code == 0, result.output
	os.rm(payload)!
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output == 'original payload', run.output
}

// The runtime's own `array` struct is typed into C under that name, and a local that
// takes the name for itself hides the type from the rest of the function it is in, and the generated code still spells the type: slicing a field of
// a parameter called `array` builds an `(array[]){...}` compound literal, and inside
// that function `array` no longer names a type.
//
//   error: expected expression
//     return array__clone(&((array[]){array_slice(array.values, 0, array.cols)})[0]);

fn local_shadow_fixture_dir(name string) string {
	root := os.join_path(os.vtmp_dir(), 'v_local_shadow_${name}_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	return root
}

struct LocalShadowCase {
	name     string
	source   string
	expected []string
}

const runtime_names_dir = local_shadow_fixture_dir('runtime')

fn testsuite_end() {
	os.rmdir_all(runtime_names_dir) or {}
}

// Either test can build the program first. Keep its C for the imported constant checks.
fn runtime_names_binary() !string {
	root := runtime_names_dir
	exe := os.join_path(root, 'prog') + $if windows { '.exe' } $else { '' }
	if os.is_file(exe) {
		return exe
	}
	mut imports := ['import strconv']
	mut calls := ["\t\t'builtin_const' { check_builtin_const() }"]
	for case in local_shadow_cases {
		dir := os.join_path(root, case.name)
		os.mkdir_all(dir)!
		imports << 'import ${case.name}'
		calls << "\t\t'${case.name}' { ${case.name}.exercise() }"
		source := 'module ${case.name}\n\n' + case.source
		os.write_file(os.join_path(dir, 'case.v'), source.replace_once('\nfn main()',
			'\npub fn exercise()'))!
	}
	main_v := os.join_path(root, 'main.v')
	os.write_file(main_v, "module main

${imports.join('\n')}

fn check_builtin_const() {
	n, err := strconv.common_parse_uint2('18446744073709551615', 10, 64)
	assert err == 0
	assert n == max_u64
	println('ok')
}

fn main() {
	match arguments()[1] {
${calls.join('\n')}
		else { panic('unknown fixture') }
	}
}
")!
	compile := os.exec([@VEXE, '-nocache', main_v, '-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	return exe
}

fn test_local_runtime_names() {
	exe := runtime_names_binary()!
	for case in local_shadow_cases {
		run := os.exec([exe, case.name])
		assert run.exit_code == 0, '${case.name}: ${run.output}'
		lines := run.output.trim_space().split('\n').map(it.trim_space())
		assert lines == case.expected, '${case.name}: expected ${case.expected}\n${run.output}'
	}
}

const local_shadow_cases = [
	LocalShadowCase{'slice_parameter', 'struct Arg {
	values []int
	cols   int
}

fn slice_of(array Arg) []int {
	return array.values[0..array.cols].clone()
}

fn main() {
	a := Arg{ values: [1, 2, 3], cols: 2 }
	println(slice_of(a))
}
', ['[1, 2]']},
	// Wherever such a local is introduced, the name it is declared under has to be the
	// name the body will go on using. An if guard, an if guard over several values, a
	// multi-return declaration and a smartcast each introduce one, and each of them once
	// wrote the declaration through the plain name while the body read the renamed one.
	LocalShadowCase{'bindings', 'struct Box {
	n int
}

type Shape = Box | int

fn maybe() ?Box {
	return Box{ n: 5 }
}

fn maybe_pair() ?(int, int) {
	return 3, 4
}

fn pair() (int, int) {
	return 1, 2
}

fn from_guard() int {
	if array := maybe() {
		return array.n
	}
	return -1
}

fn from_guard_pair() int {
	if array, other := maybe_pair() {
		return array + other
	}
	return -1
}

fn from_multi_return() int {
	array, other := pair()
	return array + other
}

fn from_smartcast(array Shape) int {
	if array is Box {
		return array.n
	}
	return -1
}

fn main() {
	println(from_guard())
	println(from_guard_pair())
	println(from_multi_return())
	println(from_smartcast(Shape(Box{ n: 9 })))
}
', ['5', '7', '3', '9']},
	// A deferred closure reads the local through a slot declared at the top of the
	// function, and that slot is the local: it has to carry the same name every read of
	// it uses, or the reads inside the closure name something that was never declared.
	LocalShadowCase{'deferred_binding', 'fn with_defer() {
	array := 1
	defer(fn) {
		println(array)
	}
	println("body")
}

fn main() {
	with_defer()
}
', ['body', '1']},
	// The renamed name is taken out of the namespace reserved for generated symbols
	// rather than built by adding a suffix. A suffix would bring a function that has both
	// `array` and a name spelled like the renamed one under a single name: as parameters
	// that is two parameters called the same thing, and as locals the outer one quietly
	// becomes the inner one.
	LocalShadowCase{'name_collision', 'struct Arg {
	values []int
}

fn both_params(array Arg, array__local int) int {
	return array.values.len + array__local
}

fn both_locals() int {
	array__local := 10
	array := 1
	return array + array__local
}

fn main() {
	println(both_params(Arg{ values: [1, 2, 3] }, 7))
	println(both_locals())
}
', ['10', '11']},
	// A mutable parameter already holds an address, so taking one of it is the parameter
	// itself, and passing it on is written as the parameter's own name. That name is the
	// renamed one, the same as every other read of it.
	LocalShadowCase{'mut_parameter', 'struct Box {
mut:
	n int
}

fn (mut b Box) bump() {
	b.n++
}

type Shape = Box | int

fn sort_them(mut array []int) {
	array.sort()
}

fn fill(mut array map[string]int) {
	array["a"] = 1
}

fn take_sum(mut s Shape) {
	if mut s is Box {
		s.bump()
	}
}

fn pass_on(mut array Shape) {
	take_sum(mut array)
}

fn bump_it(mut array Box) {
	array.bump()
}

fn main() {
	mut a := [3, 1, 2]
	sort_them(mut a)
	println(a)
	mut m := map[string]int{}
	fill(mut m)
	println(m["a"])
	mut sh := Shape(Box{ n: 1 })
	pass_on(mut sh)
	if sh is Box {
		println(sh.n)
	}
	mut b := Box{ n: 5 }
	bump_it(mut b)
	println(b.n)
}
', ['[1, 2, 3]', '1', '2', '6']},
	// A shared local is passed as its wrapper storage, including when it is forwarded
	// as a shared argument or used as a shared receiver. That storage keeps the same
	// renamed identifier as the declaration when the source name shadows a C type.
	LocalShadowCase{'shared_local', 'struct State {
mut:
	n int
}

fn read(shared state State) int {
	rlock state {
		return state.n
	}
}

fn (shared state State) read_method() int {
	rlock state {
		return state.n
	}
}

fn forward_local_arg() int {
	shared array := State{ n: 9 }
	return read(shared array)
}

fn forward_local_receiver() int {
	shared array := State{ n: 11 }
	return array.read_method()
}

fn main() {
	println(forward_local_arg())
	println(forward_local_receiver())
}
', ['9', '11']},
]

// Main-module object wrappers declare their parameters through the normal function
// parameter path. Their call into the object-local implementation must use the same
// renamed parameter spelling.
fn test_an_object_file_wrapper_forwards_a_renamed_parameter() {
	root := local_shadow_fixture_dir('object')
	defer { os.rmdir_all(root) or {} }
	main_v := os.join_path(root, 'main.v')
	os.write_file(main_v, 'module main

pub fn answer(array int) int {
	return array + 1
}

fn main() {
	println(answer(1))
}
') or {
		panic(err)
	}
	object_path := os.join_path(root, 'answer.o')
	compile := os.exec([@VEXE, '-nocache', '-cc', 'cc', '-o', object_path, '${main_v}'])
	assert compile.exit_code == 0, compile.output
	assert os.is_file(object_path)
}

fn test_builtin_const_ref_from_imported_module_is_qualified() {
	bin := runtime_names_binary()!
	run := os.exec([bin, 'builtin_const'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'

	c_code := os.read_file(bin + '.c')!
	assert c_code.contains('#define builtin__max_u64'), c_code
	// Only the imported parser should satisfy these checks in the shared C output.
	definitions := c_code.split_into_lines().filter(it.contains(' strconv__common_parse_uint2(') && it.ends_with(') {'))
	assert definitions.len == 1, definitions.str()
	body := c_code.all_after(definitions[0]).all_before('\n}')
	assert body.contains('= (u64)(builtin__max_u64);'), body
	assert body.contains('= (u64)((u64)(base));'), body
	assert body.contains('v_panic(_S("division by zero"))'), body
	// `if bit_size == 64 { max_u64 } else { ... }` is a scalar select, emitted as a conditional.
	assert body.contains('? builtin__max_u64 :'), body
	assert !c_code.contains('(max_u64 /'), c_code
	assert !c_code.contains('= max_u64;'), c_code
}
