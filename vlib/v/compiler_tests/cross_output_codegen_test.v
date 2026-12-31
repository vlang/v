import os
import v.cmdexec

const vexe = @VEXE

fn testsuite_begin() {
	// The MSVC that a Windows job selects through VFLAGS cannot target Linux, and
	// this file generates Linux C; let those builds use the default compiler.
	if os.getenv('VFLAGS').contains('msvc') {
		os.unsetenv('VFLAGS')
	}
}

fn cross_generate(name string, source string) string {
	return cross_generate_with('-os cross', name, source)
}

fn cross_generate_with(flags string, name string, source string) string {
	dir := os.join_path(os.vtmp_dir(), 'v_cross_output_${name}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'm.v')
	os.write_file(src, source) or { panic(err) }
	out := os.join_path(dir, 'out.c')
	res := os.exec([vexe, ...(os.split_args(flags) or { panic(err) }), '-o', '${out}', '${src}'])
	assert res.exit_code == 0, res.output
	return os.read_file(out) or { panic(err) }
}

fn cross_generate_variants(name string, source string, variants []string) []string {
	dir := os.join_path(os.vtmp_dir(), 'v_cross_output_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'm.v')
	os.write_file(src, source) or { panic(err) }
	mut jobs := []thread os.Result{}
	mut outputs := []string{}
	for i, flags in variants {
		out := os.join_path(dir, 'out_${i}.c')
		outputs << out
		args := os.split_args(flags) or { panic(err) }
		jobs << spawn os.exec([vexe, ...args, '-o', out, src])
	}
	results := jobs.wait()
	mut snapshots := []string{}
	for i, result in results {
		assert result.exit_code == 0, '${variants[i]}: ${result.output}'
		snapshots << os.read_file(outputs[i]) or { panic(err) }
	}
	return snapshots
}

fn test_cross_output_resolves_top_level_declarations_for_the_host() {
	// A declaration cannot be wrapped in `#if` by the C backend, which collects
	// nested functions, types, constants and globals directly. Keeping both
	// branches emitted both definitions unguarded and the first one silently won,
	// so a top-level `$if` holding declarations stays resolved for the host.
	c_code := cross_generate('top_level', "module main\n\n\$if windows {\n\tfn platform_marker() string {\n\t\treturn 'marker_windows'\n\t}\n} \$else {\n\tfn platform_marker() string {\n\t\treturn 'marker_nix'\n\t}\n}\n\nfn main() {\n\tprintln(platform_marker())\n}\n")
	$if windows {
		assert c_code.contains('marker_windows'), 'the host branch is missing'
		assert !c_code.contains('marker_nix'), 'the branch not taken leaked into the output'
	} $else {
		assert c_code.contains('marker_nix'), 'the host branch is missing'
		assert !c_code.contains('marker_windows'), 'the branch not taken leaked into the output'
	}
}

fn test_cross_output_validates_calls_against_the_selected_target_declarations() {
	source := 'module main\n\n\$if windows {\n\tfn windows_value() int { return 7 }\n} \$else {\n\tfn posix_value() int { return 42 }\n}\n\nfn main() {\n\t\$if windows {\n\t\tprintln(windows_value())\n\t} \$else {\n\t\tprintln(posix_value())\n\t}\n}\n'
	variants := ['-no-retry-compilation -cross -os linux',
		'-no-retry-compilation -cross -os windows -cc msvc']
	for _, c_code in cross_generate_variants('selected_calls', source, variants) {
		assert c_code.contains('windows_value('), 'the preserved Windows branch is missing'
		assert c_code.contains('posix_value('), 'the preserved POSIX branch is missing'
		assert c_code.contains('#if defined(_WIN32)'), 'the preserved calls are not guarded'
	}
}

fn test_cross_output_keeps_checker_errors_for_the_selected_target() {
	dir := os.join_path(os.vtmp_dir(), 'v_cross_diagnostics_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'm.v')
	os.write_file(src, 'fn main() {\n\t\$if windows {\n\t\tmissing_windows_value()\n\t} \$else {\n\t\tmissing_posix_value()\n\t}\n}\n')!
	targets := ['linux', 'windows']
	mut jobs := []thread os.Result{}
	for target in targets {
		out := os.join_path(dir, '${target}.c')
		jobs << spawn os.exec([vexe, '-no-retry-compilation', '-building-v', '-cross', '-os', target,
			'-o', out, src])
	}
	results := jobs.wait()
	for i, result in results {
		target := targets[i]
		assert result.exit_code != 0, result.output
		selected := if target == 'windows' {
			'missing_windows_value'
		} else {
			'missing_posix_value'
		}
		inactive := if target == 'windows' {
			'missing_posix_value'
		} else {
			'missing_windows_value'
		}
		assert result.output.contains('unknown function: ${selected}'), result.output
		assert !result.output.contains('unknown function: ${inactive}'), result.output
	}
}

fn test_cross_output_keeps_untyped_multi_return_declarations_in_inactive_branches() {
	// The checker skips the arm of a `$if` that does not match the target, so a
	// multi return call there has no type. Portable cross output still emits the
	// arm inside #if/#else, and codegen must not reject it as an odd declaration.
	source := 'module main\n\n\$if !macos {\n\tfn C.multi() (int, int)\n}\n\nfn value() int {\n\t\$if macos {\n\t\treturn 1\n\t} \$else {\n\t\t_, code := C.multi()\n\t\treturn code\n\t}\n}\n\nfn main() {\n\tprintln(value())\n}\n'
	c_code := cross_generate_with('-no-retry-compilation -cross -os macos -arch amd64',
		'inactive_multi_return', source)
	assert c_code.contains('value'), c_code
}

const naked_comptime_arms_source = 'module main

@[_naked]
fn naked_value() i32 {
	\$if amd64 {
		asm volatile amd64 {
			mov eax, 42
			ret
		}
	} \$else \$if arm64 {
		asm volatile arm64 {
			mov w0, #42
			ret
		}
	}
}

fn main() {
	println(naked_value())
}
'

fn test_naked_function_with_comptime_arms_has_no_nested_c_blocks() {
	// Clang rejects every non-asm statement in a naked function, including the
	// braces of a block around the asm of a `$if` arm.
	snapshots := cross_generate_variants('naked_arms', naked_comptime_arms_source, [
		'-os macos -arch arm64 -gc none',
		'-no-retry-compilation -cross -os macos -arch amd64 -gc none',
		'-no-retry-compilation -cross -os macos -arch arm64 -gc none',
	])
	native_body := function_body(snapshots[0], 'i32 naked_value(void) {')
	assert native_body.contains('mov w0, #42'), native_body
	assert !native_body.contains('%eax'), native_body
	assert !native_body.contains('{') && !native_body.contains('}'), native_body
	for c_code in snapshots[1..] {
		body := function_body(c_code, 'i32 naked_value(void) {')
		assert body.contains('#if defined(__V_amd64)'), body
		assert body.contains('mov w0, #42'), body
		assert body.contains('mov \$42, %eax'), body
		assert !body.contains('{') && !body.contains('}'), body
	}
}

fn test_naked_function_with_comptime_arms_runs_on_macos() {
	$if !macos {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_naked_arms_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'm.v')
	os.write_file(src, naked_comptime_arms_source)!
	exe := os.join_path(dir, 'naked')
	res := os.exec([vexe, '-no-retry-compilation', '-gc', 'none', '-cc', 'clang', '-o', exe, src])
	assert res.exit_code == 0, res.output
	run := os.exec([exe])
	assert run.exit_code == 0 && run.output.trim_space() == '42', run.output
}

fn test_cross_output_generates_the_macos_vlibc_runtime() {
	// The runtime holds asm for both architectures. Each arm is guarded, so the
	// arm of the other architecture is neither checked for the selected target
	// nor emitted without a preprocessor condition.
	source := 'module main\n\nimport os\nimport time\n\nfn main() {\n\tprintln(os.getpid() > 0 && time.ticks() > 0)\n}\n'
	for arch in ['amd64', 'arm64'] {
		flags := '-no-retry-compilation -cross -os macos -arch ${arch}'
		variants := ['${flags} -d vlibc', '${flags} -d syscalls']
		for i, c_code in cross_generate_variants('macos_runtime_${arch}', source, variants) {
			assert c_code.contains('#if defined(__V_amd64)'), variants[i]
		}
	}
}

fn test_cross_output_refuses_macos_arm64_freestanding() {
	dir := os.join_path(os.vtmp_dir(), 'v_cross_macos_arm64_freestanding_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'm.v')
	source := "fn main() {\n\tprintln('bare')\n}\n"
	os.write_file(src, source)!
	out := os.join_path(dir, 'out.c')
	// macos_bare's standalone runtime has no arm64 version of its startup.
	for extra in [[]string{}, ['-shared']] {
		refused := os.exec([vexe, '-no-retry-compilation', '-cross', '-os', 'macos', '-arch', 'arm64',
			'-freestanding', ...extra, '-o', out, src])
		assert refused.exit_code == 1, '${extra}: ${refused.output}'
		assert refused.output.contains('portable C output (`-cross`, `-os cross`) does not support -freestanding for a macos arm64 target'), '${extra}: ${refused.output}'
		assert !refused.output.contains('asm amd64'), '${extra}: ${refused.output}'
		assert !os.exists(out), '${extra}'
	}
	// The refusal covers neither the C source of the target itself nor amd64.
	variants := ['-no-retry-compilation -os macos -arch arm64 -freestanding',
		'-no-retry-compilation -cross -os macos -arch amd64 -freestanding']
	for i, c_code in cross_generate_variants('macos_bare', source, variants) {
		assert c_code.len > 0, variants[i]
	}
}

fn test_native_macos_arm64_freestanding_builds_with_the_c_backend() {
	$if !macos || !arm64 {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_native_macos_arm64_freestanding_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'm.v')
	os.write_file(src, "fn main() {\n\tcounts := {\n\t\t'bare': 3\n\t}\n\tprintln(counts)\n}\n")!
	command := [vexe, '-no-retry-compilation', '-b', 'c', '-cc', 'cc', '-freestanding']
	binary := os.join_path(dir, 'm')
	built := os.exec([...command, '-o', binary, src])
	assert built.exit_code == 0, built.output
	ran := os.exec([binary])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == "{'bare': 3}"
	variants := [['-shared', '-o', os.join_path(dir, 'shared.dylib')],
		['-o', os.join_path(dir, 'm.o')], ['-check']]
	mut jobs := []thread os.Result{}
	for args in variants {
		jobs << spawn os.exec([...command, ...args, src])
	}
	for i, result in jobs.wait() {
		assert result.exit_code == 0, '${variants[i]}: ${result.output}'
	}
}

fn test_cross_output_compiles_generic_method_values_in_preserved_branches() {
	// Generate for a different compiler so the runtime branch is inactive while
	// V checks the source, then compile and execute that branch as portable C.
	bundled_tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	// os.exec reports incompatible binaries as failures on Windows too.
	use_tcc := os.user_os() != 'macos' && os.is_file(bundled_tcc)
		&& os.is_executable(bundled_tcc)
		&& os.exec([bundled_tcc, '-v']).exit_code == 0
	cc := if use_tcc {
		bundled_tcc
	} else {
		system_cc := os.find_abs_path_of_executable('cc') or {
			eprintln('skipping portable C method-value runtime test: no usable native C compiler (cc not found)')
			return
		}
		probe := os.exec([system_cc, '--version'])
		if probe.exit_code != 0 {
			eprintln('skipping portable C method-value runtime test: cc --version failed (exit ${probe.exit_code})\n${probe.output}')
			return
		}
		system_cc
	}
	generation_cc := if use_tcc { 'gcc' } else { 'tcc' }
	runtime_condition := if use_tcc { 'tinyc' } else { '!tinyc' }
	source := '
struct Box[T] {
	item T
}

fn (b Box[T]) get() T {
	return b.item
}

struct Helper {}

fn (h Helper) first[T](items []T) T {
	return items[0]
}

fn read_value[T](item T) T {
	\$if ${runtime_condition} {
		b := Box[T]{item: item}
		get := b.get
		return get()
	} \$else {
		return item
	}
}

fn main() {
	\$if ${runtime_condition} {
		b := Box[int]{item: 42}
		get := b.get
		println(get())
		pointer := &Box[u32]{item: 43}
		pp := &pointer
		get_pp := pp.get
		println(get_pp())
	} \$else {
		println("wrong then branch")
	}
	\$if !(${runtime_condition}) {
		println("wrong else branch")
	} \$else {
		b := Box[string]{item: "portable"}
		get := b.get
		println(get())
		pointer := &Box[u64]{item: 44}
		pp := &pointer
		ppp := &pp
		get_ppp := ppp.get
		println(get_ppp())
		\$if ${runtime_condition} {
			h := Helper{}
			first := h.first[int]
			println(first([7, 8]))
		}
	}
	println(read_value("generic"))
}
'
	// This fixture links C directly to test preserved generic method values.
	// Ordinary V builds supply the native signal helper separately.
	c_code := cross_generate_with('-no-retry-compilation -d no_segfault_handler -cross -cc ${generation_cc} -gc none',
		'method_values', source)
	dir := os.join_path(os.vtmp_dir(), 'v_cross_method_values_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	c_path := os.join_path(dir, 'out.c')
	os.write_file(c_path, c_code)!
	exe := os.join_path(dir, 'out' + $if windows { '.exe' } $else { '' })
	mut args := ['-w', '-o', exe, c_path]
	$if windows {
		args << ['-municode', '-lws2_32', '-lole32', '-ldbghelp']
	} $else {
		if use_tcc {
			tcc_lib := os.join_path(os.dir(bundled_tcc), 'lib')
			tcc_nested := os.join_path_single(tcc_lib, 'tcc')
			tcc_base := if os.is_dir(tcc_nested) { tcc_nested } else { tcc_lib }
			args << ['-B${tcc_base}', '-I${os.join_path_single(tcc_base, 'include')}', '-L${tcc_lib}']
		}
		args << ['-lm', '-lpthread']
	}
	compiled := cmdexec.run(cc, args)
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n').trim_space() == '42\n43\nportable\n44\n7\ngeneric', run.output
}

fn test_cross_output_compiles_the_closure_runtime_map_helpers() {
	// `closure_runtime_state` constructs `Closure{}`, whose map fields cgen initializes
	// with map runtime calls that no source call names. A program that only prints a
	// literal skips ordinary runtime detection, so those helpers were removed as unused
	// and the portable C did not compile.
	c_code := cross_generate_with('-os cross -gc none', 'closure_state_map_runtime',
		"module main\n\nfn main() {\n\tprintln('Hello, World!')\n}\n")
	assert c_code.contains('closure__closure_runtime_state'), 'the closure runtime state is missing'
	bundled_tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	use_tcc := os.user_os() != 'macos' && os.is_file(bundled_tcc)
		&& os.is_executable(bundled_tcc) && os.exec([bundled_tcc, '-v']).exit_code == 0
	cc := if use_tcc {
		bundled_tcc
	} else {
		os.find_abs_path_of_executable('cc') or {
			eprintln('skipping portable C closure runtime test: no usable native C compiler (cc not found)')
			return
		}
	}
	dir := os.join_path(os.vtmp_dir(), 'v_cross_closure_map_runtime_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	c_path := os.join_path(dir, 'out.c')
	os.write_file(c_path, c_code)!
	compiled := cmdexec.run(cc, ['-w', '-c', c_path, '-o', os.join_path(dir, 'out.o')])
	assert compiled.exit_code == 0, compiled.output
}

fn test_cross_output_suppresses_inactive_deferred_warnings() {
	source := '
fn fallible() !int {
	return 42
}

fn main() {
	\$if tinyc {
		fallible()
	} \$else {
		println(fallible() or { 0 })
	}
}
'
	// Reuse the warning fixture both here and in the separate active TCC check.
	inactive := source.replace_once('fn main() {\n', 'fn main() {\n\tinactive_type()\n') +
		'fn inactive_type() {
	\$if tinyc {
		value := MissingTargetType{}
		println(value)
	} \$else {
		println("ok")
	}
}
'
	c_code := cross_generate_with('-no-retry-compilation -W -cross -cc gcc -gc none',
		'inactive_variants', inactive)
	assert c_code.contains('\n\t\tfallible();\n')
	body := function_body(c_code, 'void inactive_type(void) {')
	assert body.contains('MissingTargetType'), body
	dir := os.join_path(os.vtmp_dir(), 'v_cross_active_warning_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'm.v')
	os.write_file(src, source)!
	active := cmdexec.run(vexe, ['-no-retry-compilation', '-W', '-cross', '-cc', 'tcc', '-gc',
		'none', '-o', os.join_path(dir, 'out.c'), src])
	assert active.exit_code != 0, active.output
	assert active.output.contains('fallible() returns `!int`'), active.output
}

fn test_cross_output_keeps_directives_of_every_branch_behind_guards() {
	// Directives are the one thing the backend *can* guard, so both branches have
	// to survive: the snapshot is compiled on a machine the generator never saw.
	c_code := cross_generate('directives', "module main\n\n\$if windows {\n\t#include <winsock2.h>\n} \$else {\n\t#include <sys/select.h>\n}\n\nfn main() {\n\tprintln('ok')\n}\n")
	assert c_code.contains('#include <winsock2.h>'), c_code.all_before('typedef')
	assert c_code.contains('#include <sys/select.h>'), c_code.all_before('typedef')
	assert c_code.contains('#if defined(_WIN32)'), 'the windows include is not guarded'
	assert c_code.contains('#if !(defined(_WIN32))'), 'the non-windows include is not guarded'
}

fn test_cross_output_leaves_the_pointer_width_to_the_c_compiler() {
	// `int` is a typedef that the C compiler's target sizes, so the output is not
	// refused on a target of another width, and its `$if x64`/`$if x32` branches
	// agree with that typedef.
	c_code := cross_generate('width', "module main\n\nfn main() {\n\tprintln('ok')\n}\n")
	assert !c_code.contains('#error "this C was generated by `v -os cross`')
	assert c_code.contains('#if __V_INT_BITS == 64\ntypedef i64 __v_int;\n')
	assert c_code.contains('#else\ntypedef i32 __v_int;\n')
}

fn test_cross_reports_its_custom_defines_in_the_generated_header() {
	// `gen_vc_ci.yml` greps a freshly generated snapshot for exactly these lines
	// to confirm it was built with `-cross`.
	c_code := cross_generate_with('-cross', 'defines', "module main\n\nfn main() {\n\tprintln('ok')\n}\n")
	assert c_code.contains('Turned ON custom defines: no_backtrace,cross'), c_code.all_before('typedef')
	assert c_code.contains('#define CUSTOM_DEFINE_cross')
	assert c_code.contains('#define CUSTOM_DEFINE_no_backtrace')
}

fn test_cross_output_keeps_an_explicit_boehm_gc() {
	// The C is compiled later, on the target, so an explicit `-gc boehm` must
	// reach it. It was dropped, and the C built without any collector. The flags
	// of every branch are kept, so OpenBSD's `$first_existing` libgc paths must
	// not stop the generation either. See #31421.
	explicit_flags := ['-os cross -gc boehm', '-cross -gc boehm', '-os windows -gc boehm']
	for i, c_code in cross_generate_variants('gc', runtime_program, explicit_flags) {
		flags := explicit_flags[i]
		assert c_code.contains('\n#define CUSTOM_DEFINE_gcboehm\n'), '${flags}: ${c_code.all_before('typedef')}'
		assert c_code.contains('\n#define CUSTOM_DEFINE_gcboehm_full\n'), flags
	}
	// The default still builds without libgc.
	default_flags := ['-os cross', '-cross']
	for i, c_code in cross_generate_variants('gc_default', runtime_program, default_flags) {
		flags := default_flags[i]
		assert !c_code.contains('\n#define CUSTOM_DEFINE_gcboehm_full\n'), flags
	}
}

fn test_cross_executable_refuses_explicit_boehm_gc() {
	dir := os.join_path(os.vtmp_dir(), 'v_cross_gc_refuse_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'm.v')
	os.write_file(src, runtime_program) or { panic(err) }
	out := os.join_path(dir, 'out')
	target_os := if os.user_os() == 'windows' { 'linux' } else { 'windows' }
	result := os.exec([vexe, '-gc', 'boehm', '-os', target_os, '-o', out, src])
	assert result.exit_code != 0, result.output
	assert result.output.contains('error: `-gc boehm` cannot keep the Boehm GC when cross-compiling ${target_os}/'), result.output
	assert result.output.contains('-gc none'), result.output
}

fn test_cross_executable_warns_when_boehm_is_default() {
	dir := os.join_path(os.vtmp_dir(), 'v_cross_gc_warn_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'm.v')
	os.write_file(src, runtime_program) or { panic(err) }
	out := os.join_path(dir, 'out')
	foreign_os := if os.user_os() == 'freebsd' { 'openbsd' } else { 'freebsd' }
	result := os.exec([vexe, '-os', foreign_os, '-o', out, src])
	assert result.exit_code != 0, result.output
	assert result.output.contains('warning: cross-compiling ${foreign_os}/'), result.output
	assert result.output.contains('without a garbage collector'), result.output
}

fn test_cross_gc_diagnostic_is_only_for_executables_of_valid_targets() {
	dir := os.join_path(os.vtmp_dir(), 'v_cross_gc_scope_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'm.v')
	os.write_file(src, runtime_program) or { panic(err) }
	out := os.join_path(dir, 'out')
	target_os := if os.user_os() == 'windows' { 'linux' } else { 'windows' }
	// `-o -` writes C to stdout: an explicit mode reaches it, as for `-o out.c`.
	explicit_job := spawn os.exec([vexe, '-gc', 'boehm', '-os', target_os, '-o', '-', src])
	implicit := os.exec([vexe, '-os', target_os, '-o', '-', src])
	explicit := explicit_job.wait()
	assert explicit.exit_code == 0, explicit.output
	assert explicit.output.contains('\n#define CUSTOM_DEFINE_gcboehm\n')
	assert !explicit.output.contains('cannot keep the Boehm GC')
	assert implicit.exit_code == 0, implicit.output
	assert !implicit.output.contains('without a garbage collector')
	assert !implicit.output.contains('\n#define CUSTOM_DEFINE_gcboehm_full\n')
	// An unknown target is reported as such.
	bogus := os.exec([vexe, '-gc', 'boehm', '-os', 'bogus', '-o', out, src])
	assert bogus.exit_code != 0, bogus.output
	assert bogus.output.contains('unsupported target OS `bogus`'), bogus.output
	assert !bogus.output.contains('cannot keep the Boehm GC'), bogus.output
	// The missing C compiler stops these builds after the collector is selected.
	// A native freestanding build has no collector by default either.
	missing_cc := os.join_path(dir, 'missing_cc')
	mut jobs := []thread os.Result{}
	for flag in ['-freestanding', '-w'] {
		output := os.join_path(dir, 'out${flag}')
		jobs << spawn os.exec([vexe, flag, '-cc', missing_cc, '-os', target_os, '-arch', 'arm64',
			'-o', output, src])
	}
	results := jobs.wait()
	for result in results {
		assert !result.output.contains('without a garbage collector'), result.output
	}
}

fn test_macos_to_linux_keeps_boehm_without_an_explicit_architecture() {
	$if !macos {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_cross_gc_linux_${os.getpid()}')
	os.rmdir_all(dir) or {}
	// An incomplete sysroot stops the build after the collector is selected, without a
	// download or a run of the C compiler.
	os.mkdir_all(os.join_path(dir, 'linuxroot')) or { panic(err) }
	src := os.join_path(dir, 'm.v')
	os.write_file(src, runtime_program) or { panic(err) }
	old_vmodules := os.getenv_opt('VMODULES')
	os.setenv('VMODULES', dir, true)
	defer {
		if value := old_vmodules {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
		os.rmdir_all(dir) or {}
	}
	mut jobs := []thread os.Result{}
	for i, flags in [[]string{}, ['-gc', 'boehm']] {
		out := os.join_path(dir, 'out_${i}')
		jobs << spawn os.exec([vexe, ...flags, '-os', 'linux', '-o', out, src])
	}
	results := jobs.wait()
	for result in results {
		assert result.output.contains('sysroot'), result.output
		assert !result.output.contains('cannot keep the Boehm GC'), result.output
		assert !result.output.contains('without a garbage collector'), result.output
	}
	// The bundled collector is selected for the implicit amd64 target. C source without an
	// explicit mode still has no collector.
	snapshots := cross_generate_variants('gc_linux', runtime_program, [
		'-os linux -gc boehm',
		'-os linux',
	])
	assert snapshots[0].contains('\n#define CUSTOM_DEFINE_use_bundled_libgc\n')
	assert !snapshots[1].contains('\n#define CUSTOM_DEFINE_gcboehm_full\n')
}

fn test_cross_output_keeps_a_target_only_first_existing_link_input() {
	// An active `$first_existing` whose path exists only on the target must not stop the
	// generation or be dropped: it is the module's link input, and a headerless binding of
	// a module that links a C library gets a prototype from it. Without one, the target C
	// compiler sees an implicit declaration.
	source := "module main\n\n#flag \$first_existing('/nonexistent-v3-target/lib/libvfoo.a')\n\nfn C.vfoo_answer() int\n\nfn main() {\n\tprintln(C.vfoo_answer())\n}\n"
	variants := ['-os cross', '-cross']
	for i, c_code in cross_generate_variants('target_link', source, variants) {
		flags := variants[i]
		assert c_code.contains('\nint vfoo_answer(void);\n'), flags
	}
}

fn test_cross_is_a_modifier_that_keeps_an_explicit_target() {
	// `v -cross -os windows -cc msvc` builds the Windows snapshot: `-cross` must
	// not be swallowed by, or swallow, the `-os` that follows it.
	c_code := cross_generate_with('-cross -os windows -cc msvc', 'windows', "module main\n\nfn main() {\n\tprintln('ok')\n}\n")
	assert c_code.contains('Turned ON custom defines: no_backtrace,cross'), 'cross mode was lost'
	assert c_code.contains('#define CUSTOM_DEFINE_cross')
	// The target still selected Windows.
	assert c_code.contains('_WIN32'), 'the explicit -os windows target was lost'

	// makev.bat builds vc/v_win.c with TinyCC, which lacks the MSVC headers.
	// The target C preprocessor must select them. See #29146.
	guard_error := msvc_only_header_guard_error(c_code)
	assert guard_error == '', guard_error
}

// runtime_program prints a value, not a literal, so its C has the full V runtime.
const runtime_program = "module main\n\nfn main() {\n\tmessage := 'ok'\n\tprintln(message)\n}\n"

fn test_cross_output_leaves_the_atomic_helpers_to_the_windows_tcc_header() {
	// The generated C may run through TCC even if it was generated for another
	// compiler. V's WinAPI atomic header is
	// emitted behind `_WIN32 && (__TINYC__ || MSVC)` and defines `atomic_fetch_add_byte` and
	// friends as function-like macros, so the backend's own `static inline`
	// definitions have to sit behind the negation of that same guard. Without it
	// the macro expanded over the definition and tcc rejected `vc/v_win.c` with
	// `redefinition of 'ManualInterlockedExchangeAdd8'`.
	// A program that prints only literals gets minimal C without the V runtime,
	// so the helpers are checked in a program that needs it.
	variants := ['-cross -os windows -cc msvc', '-os cross', '-os windows -cc gcc']
	for i, c_code in cross_generate_variants('atomics', runtime_program, variants) {
		flags := variants[i]
		guard := '#if !(defined(_WIN32) && (defined(__TINYC__) || (defined(_MSC_VER) && !defined(__clang__))))'
		definition := 'static inline byte atomic_fetch_add_byte('
		at := c_code.index(definition) or {
			assert false, '${flags}: the atomic helpers are missing from the snapshot'
			return
		}
		opened := c_code[..at].clone().last_index(guard) or {
			assert false, '${flags}: the atomic helpers are not guarded against the Windows TCC header'
			return
		}
		// The guard has to still be open where the helper is defined.
		between := c_code[opened..at].clone()
		assert between.count('#endif') < between.count('#if'), '${flags}: the guard closed before the atomic helpers'
	}
}

fn test_windows_msvc_output_balances_atomic_header_guards() {
	c_code := cross_generate_with('-os windows -cc msvc', 'windows_msvc_atomics', runtime_program)
	assert c_code.contains('static inline byte atomic_fetch_add_byte(')
	mut depth := 0
	for line in c_code.split_into_lines() {
		directive := line.trim_space()
		if directive.starts_with('#if') {
			depth++
		} else if directive.starts_with('#endif') {
			depth--
			assert depth >= 0, 'unmatched #endif in generated MSVC C'
		}
	}
	assert depth == 0, '${depth} unterminated #if directives in generated MSVC C'
}

fn test_cross_linux_portability() {
	c_code := cross_generate_with('-cross -os linux', 'linux_portable', "module main

import sync
import crypto.rand
import v.diagserver
import time
import v.cmdexec

fn portable_semaphore() {
	mut sem := sync.new_semaphore()
	sem.post()
	sem.wait()
	println(sem.try_wait())
	println(sem.timed_wait(1))
	sem.destroy()
}

fn portable_diagserver() {
	mut request := diagserver.serve()
	if request.diagnose_in_grandchild() {
		return
	}
}

fn portable_clock() {
	println(time.sys_mono_now())
	println(time.now())
	println(time.utc())
}

fn portable_cmdexec_poll() {
	println(cmdexec.run('true', []string{}).exit_code)
}

fn main() {
	assert rand.bytes(1)!.len == 1
	portable_semaphore()
	portable_diagserver()
	portable_clock()
	portable_cmdexec_poll()
}
")
	// Require each fixture's own call sites even when a sibling also uses a dependency.
	for name, calls in {
		'portable_semaphore':    ['sync__new_semaphore()', 'sync__Semaphore__post(',
			'sync__Semaphore__wait(', 'sync__Semaphore__try_wait(', 'sync__Semaphore__timed_wait(',
			'sync__Semaphore__destroy(']
		'portable_diagserver':   ['diagserver__serve()', 'diagserver__Request__diagnose_in_grandchild(']
		'portable_clock':        ['time__sys_mono_now()', 'time__now()', 'time__utc()']
		'portable_cmdexec_poll': ['cmdexec__run(']
	} {
		body := function_body(c_code, 'void ${name}(void) {')
		for call in calls {
			assert body.contains(call), '${name}: missing ${call}'
		}
	}
	entry := function_body(c_code, 'int main(int argc, char** argv) {')
	assert entry.contains('crypto__rand__bytes(1)'), entry

	assert_portable_semaphore_guards(c_code)
	assert_portable_entropy_guards(c_code)
	assert_portable_diagserver_guards(c_code)
	assert_portable_apple_clock(c_code)
	assert_portable_poll_header(c_code)
}

fn assert_portable_semaphore_guards(c_code string) {
	// A snapshot generated on Linux is compiled on macOS to bootstrap v1, and the
	// `sync` file it bakes in is the POSIX one. Apple has no `sem_timedwait` symbol
	// at all, and the rest of its unnamed POSIX semaphore API is a stub: `sem_init`
	// fails with ENOSYS and every later call on that `sem_t` fails with EBADF. So
	// each of these calls has to stay behind a guard that is false on Apple, or the
	// snapshot either fails to compile there, or panics with `Bad file descriptor`
	// on the first semaphore it waits on.
	for call in ['sem_init(', 'sem_post(', 'sem_wait(', 'sem_trywait(', 'sem_timedwait(', 'sem_destroy('] {
		assert c_code.contains(call), '`${call}` is missing from the snapshot'
		mut searched := c_code
		for {
			at := searched.index(call) or { break }
			before := searched[..at].clone()
			opened := before.last_index('#if ') or {
				assert false, 'a ${call} call is not behind any preprocessor guard'
				return
			}
			condition := before[opened..].all_before('\n')
			assert condition.contains('__APPLE__'), 'a ${call} call is guarded by `${condition}`, which is also true on Apple'
			searched = searched[at + call.len..].clone()
		}
	}
}

fn assert_portable_entropy_guards(c_code string) {
	// The portable snapshot is generated on Linux, so it bakes in rand_linux.c.v.
	// It is then compiled on macOS or OpenBSD to bootstrap v1, where SYS_getrandom
	// does not exist. Keep both implementations in the snapshot and let the target
	// C preprocessor select getentropy on those hosts.
	body := function_body(c_code, '__v_int internal__getrandom(__v_int bytes_needed, void* buffer) {')
	getentropy_at := body.index('getentropy(') or {
		assert false, 'the Apple entropy implementation is missing from the snapshot: ${body}'
		return
	}
	// The Linux implementation calls a helper, which reads from the libc
	// getrandom, or from the syscall with a libc that has none.
	linux_at := body.index('v_crypto_getrandom(') or {
		assert false, 'the Linux entropy implementation is missing from the snapshot: ${body}'
		return
	}
	assert getentropy_at < linux_at, 'the Apple entropy branch should precede the Linux fallback: ${body}'
	before_getentropy := body[..getentropy_at]
	guard_at := before_getentropy.last_index('#if ') or {
		assert false, 'getentropy is not behind an Apple preprocessor guard: ${body}'
		return
	}
	condition := before_getentropy[guard_at..].all_before('\n')
	assert condition.contains('__APPLE__'), 'getentropy is guarded by `${condition}`, which does not select Apple'
	assert condition.contains('__OpenBSD__'), 'getentropy is guarded by `${condition}`, which does not select OpenBSD'
	assert body[getentropy_at..linux_at].contains('#else'), 'the Linux helper is not in the fallback branch: ${body}'
	// The Linux-only helper remains in its own header. V must preserve the
	// include rather than opening the header to inline its implementation.
	helper := os.join_path(@VEXEROOT, 'vlib', 'crypto', 'rand', 'internal', 'getrandom_linux.h').replace('\\', '/')
	assert c_code.contains('#include "${helper}"'), c_code
	assert !c_code.contains('static inline long v_crypto_getrandom(void* buf, size_t n) {')
}

fn assert_portable_diagserver_guards(c_code string) {
	// The snapshot bakes in diagserver_nix.c.v too, and is compiled on macOS,
	// which has neither memfd_create nor prctl. Each of these calls has to stay
	// behind a guard that holds on Linux alone, or the snapshot does not compile
	// there.
	for call in ['SYS_memfd_create', 'prctl('] {
		assert c_code.contains(call), '`${call}` is missing from the snapshot'
		mut from := 0
		for {
			at := c_code.index_after(call, from) or { break }
			guards := enclosing_guards_at(c_code, at)
			assert guards.any(!it.starts_with('!') && it.contains('defined(__linux__)')
				&& !it.contains('!defined(__linux__)')), 'a `${call}` call is guarded by ${guards}, which also hold outside Linux'
			from = at + call.len
		}
	}
}

fn assert_portable_apple_clock(c_code string) {
	// `time` splits per platform too, so a snapshot generated on Linux bakes the
	// stand-ins from time_linux.c.v, while the preprocessor still takes the
	// `__APPLE__` branch of the shared code when it is compiled on macOS. Those
	// stand-ins used to return zero, which left the bootstrapped compiler with a
	// clock that never advanced: `v` divided by its own elapsed parse time and
	// died with `division by zero`. They have to answer with real POSIX time.
	mono := function_body(c_code, 'u64 time__sys_mono_now_darwin(void) {')
	assert mono.contains('clock_gettime'), 'the snapshot cannot read a monotonic clock on Apple: ${mono}'
	now := function_body(c_code, 'time__Time time__darwin_now(void) {')
	assert now.contains('time__linux_now()'), 'the snapshot cannot read the local time on Apple: ${now}'
	utc := function_body(c_code, 'time__Time time__darwin_utc(void) {')
	assert utc.contains('time__linux_utc()'), 'the snapshot cannot read UTC on Apple: ${utc}'
}

fn assert_portable_poll_header(c_code string) {
	// The portable snapshot is generated on glibc Linux and later compiled on musl
	// too. musl warns about <sys/poll.h>, which fails consumers building with
	// `-Werror`, while the linuxroot sysroot ships only <sys/poll.h>. A `$if musl ?`
	// check is folded for the generating host, so the target C preprocessor has to
	// pick the header from the libc it actually compiles against.
	// @VMODROOT expands to a native root (with backslashes on Windows), while
	// the remaining path in the V source uses forward slashes. Check that exact
	// emitted path rather than changing how the source directive is spelled.
	header := @VEXEROOT + '/vlib/v/cmdexec/cmdexec_poll.h'
	assert c_code.contains('#include "${header}"'), c_code
	assert !c_code.contains('static inline short v_cmdexec_poll_revents('), c_code
}

fn test_glibc_hello_world_declares_the_array_constructors_it_calls() {
	// A literal-output program skips markused's runtime seeds, while the glibc
	// backtrace it reaches through `panic` passes an argument array to `addr2line`.
	c_code := cross_generate_with('-os linux -glibc', 'glibc_hello', "fn main() {\n\tprintln('Hello World!')\n}\n")
	for ctor in ['new_array_from_c_array', 'new_array_from_c_array_noscan'] {
		if c_code.contains('(${ctor}(') {
			assert c_code.contains('\narray ${ctor}('), '`${ctor}` is called but never declared'
		}
	}
}

// msvc_only_header_guard_error checks every include, accepting only explicit positive
// MSVC directives in its active branches. Other condition spellings fail conservatively.
fn msvc_only_header_guard_error(c_code string) string {
	for header in ['#include <intrin.h>', '#include <dbghelp.h>'] {
		mut start := 0
		mut found := false
		for {
			at := c_code.index_after(header, start) or { break }
			found = true
			guards := enclosing_guards_at(c_code, at)
			if !guards.any(it in ['#if defined(_MSC_VER)', '#ifdef _MSC_VER', '#elif defined(_MSC_VER)']) {
				return '${header} at byte ${at} is not behind a positive MSVC-only guard: ${guards}'
			}
			start = at + header.len
		}
		if !found {
			return '${header} is missing from the Windows snapshot: the MSVC intrinsics and the dbghelp backtraces need it'
		}
	}
	return ''
}

fn test_msvc_only_header_guard_assertion_rejects_unguarded_and_negative_branches() {
	headers := '#include <intrin.h>\n#include <dbghelp.h>\n'
	guarded := '#if defined(_MSC_VER)\n${headers}#endif\n'
	for c_code in [
		'${guarded}#include <intrin.h>\n',
		'${guarded}#include <dbghelp.h>\n',
		'#ifdef _WIN32\n${guarded}${headers}#endif\n',
		'#ifndef _MSC_VER\n${headers}#endif\n',
		'#if !defined(_MSC_VER)\n${headers}#endif\n',
		'#if defined(_MSC_VER)\n#else\n${headers}#endif\n',
		'#if defined(_MSC_VER)\n#elif 1\n${headers}#endif\n',
		'#if 0\n#elif defined(_MSC_VER)\n#else\n${headers}#endif\n',
		'#if defined(_MSC_VER) || defined(__TINYC__)\n${headers}#endif\n',
		'#if defined(_MSC_VER)\n#endif\n${headers}',
		'#if defined(_MSC_VER)\n#include <intrin.h>\n#endif\n',
		'#if defined(_MSC_VER)\n#include <dbghelp.h>\n#endif\n',
	] {
		assert msvc_only_header_guard_error(c_code) != '', 'accepted unsafe or incomplete includes:\n${c_code}'
	}
}

fn test_msvc_only_header_guard_assertion_accepts_active_positive_branches() {
	headers := '#include <intrin.h>\n#include <dbghelp.h>\n'
	for c_code in [
		'#if defined(_MSC_VER)\n${headers}${headers}#endif\n',
		'#ifdef _WIN32\n#ifdef _MSC_VER\n${headers}#endif\n#endif\n',
		'#if 0\n#elif defined(_MSC_VER)\n${headers}#endif\n',
		'#if defined(_MSC_VER)\n#if 0\n#else\n${headers}#endif\n#endif\n',
	] {
		guard_error := msvc_only_header_guard_error(c_code)
		assert guard_error == '', '${guard_error}\n${c_code}'
	}
}

fn test_cross_windows_snapshot_is_c_compiler_independent() {
	// A snapshot's header set is a promise about the C compiler that will compile
	// it, and that compiler is picked at build time, not generation time: the same
	// `vc/v_win.c` gets built by tcc, clang and gcc (makev.bat), and the bundled
	// tcc is the one CI uses first. So `-cc` must not change which headers the
	// snapshot includes - only the C preprocessor may. See #29146, where
	// `if g.ccompiler == 'msvc'` made the msvc spelling the only buildable one.
	dir := os.join_path(os.vtmp_dir(), 'v_cross_windows_snapshot_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'm.v')
	os.write_file(src, 'module main

import crypto.rand

fn message() string { return "snapshot literal" }

fn main() {
	mut buffer := []u8{len: 1}
	crypto.rand.read(mut buffer) or {}
	println(message())
}
')!
	compilers := ['msvc', 'gcc', 'clang', 'tcc']
	outputs := compilers.map(os.join_path(dir, '${it}.c'))
	mut jobs := []thread os.Result{}
	for i, ccompiler in compilers {
		jobs << spawn os.exec([vexe, '-nocache', '-cross', '-os', 'windows', '-cc', ccompiler,
			'-o', outputs[i], src])
	}
	results := jobs.wait()
	// Compare in compiler order so MSVC remains the reference.
	mut reference := []string{}
	for i, result in results {
		ccompiler := compilers[i]
		assert result.exit_code == 0, result.output
		c_code := os.read_file(outputs[i])!
		windows_index := c_code.index('#include <windows.h>') or {
			assert false, '-cc ${ccompiler}: the Windows base header is missing'
			return
		}
		bcrypt_index := c_code.index('#include <bcrypt.h>') or {
			assert false, '-cc ${ccompiler}: the BCrypt header is missing'
			return
		}
		assert windows_index < bcrypt_index, '-cc ${ccompiler}: ${c_code.all_before('typedef signed char i8;')}'
		guard_error := msvc_only_header_guard_error(c_code)
		assert guard_error == '', '-cc ${ccompiler}: ${guard_error}'
		assert c_code.contains('#define _SL(id, s, n) static const string id = {(u8*)s, n, 1}')
		definitions := c_code.split_into_lines().filter(it.starts_with('_SL(_s'))
		assert definitions.len > 0, '-cc ${ccompiler}: missing literal table'
		assert definitions.any(it.ends_with(', "snapshot literal", 16);')), '-cc ${ccompiler}: missing snapshot literal'
		for definition in definitions {
			assert !definition.contains(' = _S('), '-cc ${ccompiler}: ${definition}'
		}
		includes := c_code.split_into_lines().filter(it.trim_space().starts_with('#include'))
			.map(it.trim_space())
		if reference.len == 0 {
			reference = includes.clone()
			continue
		}
		only_here := includes.filter(it !in reference)
		only_there := reference.filter(it !in includes)
		assert only_here.len == 0 && only_there.len == 0, '-cc ${ccompiler} emits ${only_here} but the msvc spelling emits ${only_there} instead'
	}
}

// enclosing_guards_at returns the active branch directives at `at`, outermost first.
// An `#elif` replaces the preceding branch and an `#else` negates it. Earlier sibling
// conditions are omitted: only an explicit positive directive proves MSVC-only use.
fn enclosing_guards_at(c_code string, at int) []string {
	mut stack := []string{}
	mut in_else := []bool{}
	for line in c_code[..at].split_into_lines() {
		directive := line.trim_space()
		if directive.starts_with('#if') {
			stack << directive.all_before('\n')
			in_else << false
		} else if directive.starts_with('#elif') && stack.len > 0 {
			stack[stack.len - 1] = directive
			in_else[in_else.len - 1] = false
		} else if directive.starts_with('#else') && in_else.len > 0 {
			in_else[in_else.len - 1] = true
		} else if directive.starts_with('#endif') && stack.len > 0 {
			stack.delete_last()
			in_else.delete_last()
		}
	}
	mut guards := []string{}
	for i, condition in stack {
		guards << if in_else[i] { '!(${condition})' } else { condition }
	}
	return guards
}

fn test_top_level_asm_is_emitted_with_its_reference() {
	c_code := cross_generate_with('-os linux -arch amd64 -gc none', 'top_level_asm', 'module main\n\nfn main() {\n\tmut value := int(0)\n\tasm amd64 {\n\t\tmov value, [rip + word_sequence]\n\t\t; =r (value)\n\t}\n\tassert value == 0x480f3527\n}\n\nasm amd64 {\n\t.global word_sequence\n\tword_sequence:\n\t.long 0x480f3527\n}\n')
	assert c_code.contains('".global word_sequence\\n\\t"'), 'the top-level asm block is missing'
	assert c_code.contains('"word_sequence:\\n\\t"'), 'the top-level asm label is missing'
	assert c_code.contains('"mov word_sequence(%%rip), %[value]\\n\\t"'), 'the reference to the asm label is missing'
}

// function_body returns the source of the C function that `signature` opens.
fn function_body(c_code string, signature string) string {
	at := c_code.index(signature) or {
		assert false, '`${signature}` is missing from the snapshot'
		return ''
	}
	rest := c_code[at + signature.len..]
	return rest.all_before('\n}')
}
