import arrays.parallel
import os
import v.tempname
import time
import json2
import v.cmdexec

const ierror_free_payload_source = 'struct CustomErr {
	Error
	detail string
}

fn (e CustomErr) msg() string {
	return e.detail
}

fn note_cleanup() {
	eprintln("custom cleanup")
}

@[unsafe]
fn (mut e CustomErr) free() {
	note_cleanup()
	unsafe { e.detail.free() }
}

struct WrappedErr {
	CustomErr
}

struct EmptyErrorHolder {
	err IError
}

fn fail_custom() !int {
	return IError(&CustomErr{
		detail: "owned detail".clone()
	})
}

fn main() {
	eprintln("BEGIN pointer")
	_ := fail_custom() or {
		unsafe {
			err.free()
			err.free()
		}
		0
	}
	eprintln("END pointer")
	eprintln("BEGIN value")
	value := IError(CustomErr{detail: "boxed detail".clone()})
	unsafe { value.free() }
	eprintln("END value")
	eprintln("BEGIN promoted")
	promoted := IError(&WrappedErr{CustomErr{detail: "embedded detail".clone()}})
	unsafe { promoted.free() }
	eprintln("END promoted")
	eprintln("BEGIN message")
	message := error("allocated message".clone())
	unsafe { message.free() }
	eprintln("END message")
	eprintln("BEGIN plain")
	plain := IError(Error{})
	unsafe { plain.free() }
	eprintln("END plain")
	eprintln("BEGIN sentinels")
	sentinel := error_sentinel
	unsafe { sentinel.free() }
	assert sentinel.msg() == "error"
	empty := EmptyErrorHolder{}.err
	unsafe { empty.free() }
	eprintln("END sentinels")
	eprintln("BEGIN none")
	none_error := IError(none)
	unsafe { none_error.free() }
	eprintln("END none")
}
'

fn test_ierror_free_calls_concrete_cleanup_before_freeing_the_object() {
	root := os.join_path(os.vtmp_dir(), 'ierror_free_payload_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, ierror_free_payload_source)!
	modes := [[]string{}, ['-nocache'], ['-nocache', '-no-parallel']]
	binaries := ['main', 'uncached', 'uncached_serial'].map(os.join_path(root, it))
	compile := fn [source, modes, binaries] (i int) os.Result {
		mode := modes[i]
		return os.exec([@VEXE, '-b', 'c', '-gc', 'none', '-d', 'trace_free', '-no-retry-compilation',
			...mode, '-o', binaries[i], source])
	}
	// Run the first cached build before repeating it alongside the independent uncached builds.
	check_ierror_free_payload(compile(0), binaries[0], modes[0])
	builds := parallel.amap([0, 1, 2], compile, workers: 3)
	for i, build in builds {
		check_ierror_free_payload(build, binaries[i], modes[i])
	}
}

fn check_ierror_free_payload(compile os.Result, binary string, mode []string) {
	assert compile.exit_code == 0, '${mode}: ${compile.output}'
	result := os.exec([binary])
	assert result.exit_code == 0, '${mode}: ${result.output}'
	assert result.output.count('custom cleanup') == 3, '${mode}: ${result.output}'
	for region, expected in {
		'pointer':   2
		'value':     2
		'promoted':  2
		'message':   2
		'plain':     1
		'sentinels': 0
		'none':      1
	} {
		trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
		assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
	}
}

fn test_macos_signal_backend_selection_and_instrumentation_boundary() ! {
	root := os.join_path(os.vtmp_dir(), 'macos_v_signal_selection_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os\nfn main() { os.signal_ignore(.pipe) }\n')!
	roles := ['raw', 'arm64', 'hosted']
	outputs := roles.map(os.join_path(root, '${it}.c'))
	mut jobs := []thread os.Result{}
	for i, role in roles {
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-os', 'macos', '-arch',
			if role == 'arm64' { 'arm64' } else { 'amd64' }]
		if role != 'hosted' { command << '-freestanding' }
		if role == 'raw' { command << ['-profile', '-trace-calls'] }
		command << ['-o', outputs[i], source]
		jobs << spawn os.exec(command)
	}
	for i, build in jobs.wait() {
		role := roles[i]
		assert build.exit_code == 0, '${role}: ${build.output}'
		code := os.read_file(outputs[i])!
		assert code.contains('bare_macos_signal(') == (role == 'raw'), role
		mut found_mask := false
		for line in code.split_into_lines() {
			if line.contains(' os__signal_ignore_internal(') && line.ends_with(' {') {
				found_mask = true
				body := code.all_after(line).all_before('\n}')
				assert body.contains('v_macos_kernel_bsd_call6(') == (role == 'raw'), body
				assert body.contains('sigprocmask(') == (role != 'raw'), body
			}
		}
		assert found_mask, role
		if role == 'raw' {
			mut found := false
			for line in code.split_into_lines() {
				if !line.starts_with('\t') && line.contains(' bare_macos_signal(')
					&& line.ends_with(' {') {
					found = true
					body := code.all_after(line).all_before('\n}\n')
					assert !body.contains('_PROF_FN_START'), body
					assert !body.contains('trace_calls__on_call'), body
					assert !body.contains('_vinit'), body
				}
			}
			assert found
		}
	}
}

fn test_macos_signal_policy_and_c_abi_without_darwin_kernel() ! {
	$if !amd64 {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'macos_v_signal_policy_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	policy := os.join_path(@VEXEROOT, 'vlib/builtin/macos_bare/signal_d_freestanding.c.v')
	os.write_file(os.join_path(root, 'signal.c.v'),
		os.read_file(policy)!.replace_once('module builtin', 'module main'))!
	fixture := os.join_path(@VEXEROOT, 'vlib/builtin/testdata/macos_signal')
	os.cp(os.join_path(fixture, 'mock.c.v'), os.join_path(root, 'main.c.v'))!
	for production in [false, true] {
		object := os.join_path(root, 'policy.o')
		// Match V's hosted feature selection: strict glibc C otherwise redirects
		// signal to __sysv_signal instead of exercising this exported symbol.
		compile_c := os.exec([clang, '-std=c11', '-D_GNU_SOURCE', '-Wall', '-Wextra', '-Werror',
			if production { '-O2' } else { '-O0' }, '-DVMAC_SIGNAL_POLICY_MOCK', '-c',
			os.join_path(fixture, 'policy.c'), '-o', object])
		assert compile_c.exit_code == 0, compile_c.output
		binary := os.join_path(root, if production { 'prod' } else { 'debug' })
		mut command := [@VEXE, '-no-retry-compilation', '-gc', 'none', '-cc', clang, '-o', binary]
		if production { command << '-prod' }
		command << root
		build := os.exec(command)
		assert build.exit_code == 0, build.output
		run := os.exec([binary])
		assert run.exit_code == 0 && run.output.trim_space() == 'V Darwin signal policy and C ABI ok', run.output
	}
}

fn test_macos_raw_signal_delivery_returns_through_validated_trampoline() ! {
	$if !macos || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'macos_v_signal_native_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(@VEXEROOT, 'vlib/builtin/testdata/macos_signal/native/main.c.v')
	for production in [false, true] {
		binary := os.join_path(root, if production { 'prod' } else { 'debug' })
		mut command := [@VEXE, '-no-retry-compilation', '-freestanding', '-gc', 'none', '-cc',
			'clang', '-o', binary]
		if production { command << '-prod' }
		command << source
		build := os.exec(command)
		assert build.exit_code == 0, build.output
		for inherited_ignore in [false, true] {
			mut process := os.new_process(if inherited_ignore { '/bin/sh' } else { binary })
			if inherited_ignore {
				process.set_args(['-c', 'trap "" USR1; exec "$@"', 'sh', binary])
			}
			process.set_redirect_stdio()
			process.run()
			watch := time.new_stopwatch()
			for process.is_alive() && watch.elapsed() < 10 * time.second {
				time.sleep(time.millisecond)
			}
			expired := process.is_alive()
			if expired { process.signal_kill() }
			process.wait()
			output := process.stdout_slurp() + process.stderr_slurp()
			code := process.code
			process.close()
			assert !expired && code == 0, 'expired=${expired}, code=${code}, inherited_ignore=${inherited_ignore}: ${output}'
			assert output.trim_space() == 'V Darwin signal delivery and C ABI ok', output
		}
		loads := os.exec(['otool', '-l', binary])
		assert loads.exit_code == 0, loads.output
		for forbidden in ['LC_LOAD_DYLINKER', 'LC_LOAD_DYLIB', 'LC_LOAD_WEAK_DYLIB', 'LC_REEXPORT_DYLIB',
			'LC_LOAD_UPWARD_DYLIB', 'LC_LAZY_LOAD_DYLIB'] {
			assert !loads.output.contains('cmd ${forbidden}'), loads.output
		}
		undefined := os.exec(['nm', '-u', binary])
		assert undefined.exit_code == 0 && undefined.output.trim_space() == '', undefined.output
	}
}

const inline_asm_vexe = @VEXE
const inline_asm_tests_dir = os.dir(@FILE)
const inline_asm_v_dir = os.dir(inline_asm_tests_dir)
const inline_asm_vlib_dir = os.dir(inline_asm_v_dir)
const inline_asm_v_source = os.join_path(inline_asm_v_dir, 'v.v')

fn inline_asm_tmp_path(name string) string {
	return os.join_path(os.vtmp_dir(), 'v3_inline_asm_${name}_${os.getpid()}')
}

// The bare driver can check WASM source without building optional backends.
fn inline_asm_wasm_checker(workspace string) string {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.getenv('VFLAGS') == '' && os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(inline_asm_v_source) {
		return os.real_path(shared)
	}
	v_bin := os.join_path(workspace, 'compiler') + $if windows { '.exe' } $else { '' }
	build :=
		os.exec([inline_asm_vexe, '-gc', 'none', '-path',
			'${inline_asm_vlib_dir}' + '|@vlib|@vmodules', '-o', v_bin, inline_asm_v_source])
	assert build.exit_code == 0, build.output
	return v_bin
}

fn run_inline_asm_c(args []string) os.Result {
	return cmdexec.run_in_merged_with_env(inline_asm_vexe, args, '', {
		'VFLAGS': ''
	})
}

fn inline_asm_runtime_source() string {
	$if arm64 {
		return '__global x = u64(100)

fn global_x() u64 {
	return x
}

fn update_local() u64 {
	mut n := u64(7)
	asm arm64 {
		add n, n, 1
		; +r (n)
	}
	return n
}

struct AsmOperand {
	mut:
	index int
	ptr   &AsmNestedOperand
}

struct AsmNestedOperand {
	mut:
	index int
}

fn selector_operand() int {
	mut nested := AsmNestedOperand{index: 11}
	mut value := AsmOperand{index: 9, ptr: &nested}
	mut values := [5, 6]
	asm volatile arm64 {
		; +r (value.index) +r (values[0]) +r (value.ptr.index)
	}
	return value.index + values[0] + value.ptr.index
}

fn main() {
	asm amd64 {
		; ; ; memory
	}
	a := 10
	mut b := 0
	asm arm64 {
		/* comment section markers ; ; must be ignored */
		mov x0, a
		mov b, x0
		; +r (b)
		; r (a)
		; x0
	}
	mut loops := 0
	asm arm64 {
		mov x0, 3
		loop_start:
		add loops, loops, 2
		sub x0, x0, 1
		cmp x0, 0
		b.gt loop_start
		; +r (loops)
		; ; x0
	}
	value := 5
	ptr := &value
	asm volatile arm64 {
		mov w0, 7
		str w0, [ptr]
		; ; r (ptr)
		; w0
		  memory
	}
	mut character := u64(0)
	asm arm64 {
		mov character, `A`
		; =r (character)
	}
	println(update_local())
	println(b)
	println(loops)
	println(value)
	println(character)
	println(selector_operand())
	println(global_x())
}
'
	} $else $if amd64 {
		return '__global x = u64(100)

fn global_x() u64 {
	return x
}

fn update_local() u64 {
	mut n := u64(7)
	asm amd64 {
		add n, 1
		; +r (n)
	}
	return n
}

struct AsmOperand {
	mut:
	index int
	ptr   &AsmNestedOperand
}

struct AsmNestedOperand {
	mut:
	index int
}

fn selector_operand() int {
	mut nested := AsmNestedOperand{index: 11}
	mut value := AsmOperand{index: 9, ptr: &nested}
	mut values := [5, 6]
	asm volatile amd64 {
		; +r (value.index) +r (values[0]) +r (value.ptr.index)
	}
	return value.index + values[0] + value.ptr.index
}

fn main() {
	asm arm64 {
		; ; ; memory
	}
	asm amd64 {
		jmp after_inline_bytes
		.byte 0x27, 0x35, 0x0f, 0x48
		after_inline_bytes:
	}
	a := 10
	mut b := 0
	asm amd64 {
		/* comment section markers ; ; must be ignored */
		mov rax, a
		mov b, rax
		; +r (b)
		; r (a)
		; rax
	}
	mut loops := 0
	asm amd64 {
		mov rcx, 3
		loop_start:
		add loops, 2
		loop loop_start
		; +r (loops)
		; ; rcx
	}
	value := 5
	ptr := &value
	asm volatile amd64 {
		movq [ptr], 7
		; ; r (ptr)
		; memory
	}
	mut character := u64(0)
	asm amd64 {
		mov character, `A`
		; =r (character)
	}
	values := [u64(11), 22]!
	base := unsafe { &values[0] }
	index := u64(8)
	mut indexed := u64(0)
	asm amd64 {
		movq indexed, [base + index + 0]
		; =r (indexed)
		; r (base) r (index)
	}
	println(update_local())
	println(b)
	println(loops)
	println(value)
	println(character)
	println(indexed)
	println(selector_operand())
	println(global_x())
}
'
	} $else {
		return ''
	}
}

fn test_inline_asm_c_lowering_preserves_named_operands_and_runs() {
	source := inline_asm_runtime_source()
	if source.len == 0 {
		return
	}
	source_path := '${inline_asm_tmp_path('program')}.v'
	c_path := '${inline_asm_tmp_path('program')}.c'
	defer {
		os.rm(source_path) or {}
		os.rm(c_path) or {}
	}
	os.write_file(source_path, source) or { panic(err) }
	generate := run_inline_asm_c(['-enable-globals', '-cc', 'clang', '-o', c_path, source_path])
	assert generate.exit_code == 0, generate.output
	assert !generate.output.contains('inline assembly is not supported'), generate.output
	c_source := os.read_file(c_path) or { panic(err) }
	assert c_source.contains('__asm__ ('), c_source
	assert c_source.contains('[b] "+r" (b)'), c_source
	assert c_source.contains('[a] "r" (a)'), c_source
	// Was `[x] "+r" (x__local)`: the operand held a local named after the global
	// `x`, so cgen had to suffix it apart. Such a local is rejected now, so the
	// operand is checked plain -- what it still pins down is that an asm operand
	// binds the local it names.
	assert c_source.contains('[n] "+r" (n)'), c_source
	assert c_source.contains('"+r" (value.v_index)'), c_source
	assert c_source.contains('array_get(values, 0)'), c_source
	assert c_source.contains('"+r" (value.ptr->v_index)'), c_source
	$if arm64 {
		assert c_source.contains('"mov x0, %[a]\\n\\t"'), c_source
		assert c_source.contains('"str w0, [%[ptr]]\\n\\t"'), c_source
		assert c_source.contains('"mov %[character], \'A\'\\n\\t"'), c_source
	} $else $if amd64 {
		assert c_source.contains('"mov %[a], %%rax\\n\\t"'), c_source
		assert c_source.contains('"movq \$7, (%[ptr])\\n\\t"'), c_source
		assert c_source.contains('"mov \$\'A\', %[character]\\n\\t"'), 'x86 characters must be immediate operands'
		assert c_source.contains('"movq 0(%[base], %[index], 1), %[indexed]\\n\\t"'), c_source
		assert c_source.contains('".byte 0x27, 0x35, 0x0f, 0x48\\n\\t"'), c_source
		assert !c_source.contains('.byte \\\$0x27'), c_source
	}
	mut compilers := []string{}
	if clang := os.find_abs_path_of_executable('clang') {
		mut compatible := true
		$if windows {
			// Extended asm uses V's MinGW ABI, rather than clang-cl's MSVC ABI.
			target := os.exec([clang, '-dumpmachine'])
			compatible = target.exit_code == 0 && !target.output.contains('windows-msvc')
		}
		if compatible {
			compilers << 'clang'
		}
	}
	if _ := os.find_abs_path_of_executable('gcc') {
		compilers << 'gcc'
	}
	assert compilers.len > 0, 'inline asm requires GCC or a compatible Clang'
	defer {
		for compiler in compilers {
			bin_path := inline_asm_tmp_path('program_${compiler}')
			os.rm(bin_path + $if windows { '.exe' } $else { '' }) or {}
		}
	}
	builds := parallel.amap(compilers, fn [source_path] (compiler string) os.Result {
		bin_path := inline_asm_tmp_path('program_${compiler}')
		return run_inline_asm_c(['-enable-globals', '-cc', compiler, '-o', bin_path, source_path])
	}, workers: 2)
	for i, compile in builds {
		bin_path := inline_asm_tmp_path('program_${compilers[i]}')
		assert compile.exit_code == 0, compile.output
		run := os.exec([bin_path])
		assert run.exit_code == 0, run.output
		$if arm64 {
			assert run.output.trim_space() == '8\n10\n6\n7\n65\n25\n100'
		} $else $if amd64 {
			assert run.output.trim_space() == '8\n10\n6\n7\n65\n22\n25\n100'
		}
	}
}

fn test_i386_inline_asm_and_arch_aliases_reach_c_lowering() {
	arches := ['i386', 'i486', 'i586', 'i686', 'x86', 'x86_32', 'ia-32', 'ia32']
	mut source := 'fn check_i386_att() {
	asm i386 {
		mov eax, ebx
		.byte 0x27, 0x35
	}
}
'
	mut calls := ['\tcheck_i386_att()']
	for i, arch in arches {
		source += '
fn check_x86_alias_${i}() {
	asm ${arch} intel {
		mov eax, ebx
	}
}
'
		calls << '\tcheck_x86_alias_${i}()'
	}
	source += '\nfn main() {\n${calls.join('\n')}\n}\n'
	generate, c_source := generate_inline_asm_c_for_arch('i386_alias_program', source, 'i386')
	assert generate.exit_code == 0, generate.output
	assert !generate.output.contains('inline assembly is not supported'), generate.output
	att := inline_asm_function_body(c_source, 'check_i386_att')
	assert att.contains('"mov %ebx, %eax\\n\\t"'), att
	assert att.contains('".byte 0x27, 0x35\\n\\t"'), att
	assert !att.contains('.byte \\\$0x27'), att
	for i, arch in arches {
		body := inline_asm_function_body(c_source, 'check_x86_alias_${i}')
		assert body.contains('"mov eax, ebx\\n\\t"'), '${arch}: ${body}'
	}
}

fn test_amd64_asm_goto_lowers_labels_and_keeps_register_operands() {
	diagnostics := check_inline_asm_lowering_cases('amd64_goto_program', [
		InlineAsmLoweringCase{
			name:     'goto_segment'
			source:   '
	asm goto amd64 {
		mov rax, gs:[16]
		jne over
		; ; ; ; over
	}
	over:
'
			expected: ['__asm__ goto (', '"mov %%gs:(16), %%rax\\n\\t"', '"jne %l[__v_user_goto_0]\\n\\t"',
				': __v_user_goto_0']
		},
		InlineAsmLoweringCase{
			name:      'goto_register'
			source:    '
	asm goto amd64 {
		mov rax, rax
		jmp rax
		; ; ; ; rax
	}
	rax:
'
			expected:  ['"mov %%rax, %%rax\\n\\t"', '"jmp *%%rax\\n\\t"']
			forbidden: ['%l[']
		},
		InlineAsmLoweringCase{
			name:     'goto_loop'
			source:   '
	asm goto amd64 {
		loop done
		; ; ; ; done
	}
	done:
'
			expected: ['"loop %l[__v_user_goto_0]\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'goto_local_label'
			source:   '
	asm goto amd64 {
		retry: jne done
		; ; ; ; done
	}
	done:
'
			expected: ['"retry: jne %l[__v_user_goto_0]\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'goto_uppercase'
			source:   '
	asm goto amd64 {
		retry: JNE done
		; ; ; ; done
	}
	done:
'
			expected: ['"retry: JNE %l[__v_user_goto_0]\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'goto_raw'
			source:   '
	asm goto amd64 raw {
		"jmp %l[done]\\n\\t"
		; ; ; ; done
	}
	done:
'
			expected: ['"jmp %l[__v_user_goto_0]\\n\\t"', ': __v_user_goto_0']
		},
	])
	assert !diagnostics.contains('label `over` defined and not used'), diagnostics
}

fn test_riscv_asm_goto_lowers_direct_branch_targets() {
	arches := ['rv64', 'riscv64']
	mut source := ''
	mut calls := []string{}
	for arch in arches {
		source += 'fn check_${arch}_branches() {
	asm goto ${arch} {
		beq zero, zero, done
		bne a0, a1, done
		bgt a0, a1, done
		bgtz a0, done
		j done
		jal zero, done
		call t0, done
		tail done, t0
		jump done, t0
		c.j done
		c.beqz a0, done
		c.bnez a0, done
		retry: BEQ zero, zero, done
		; ; ; ; done
	}
	done:
}
'
		calls << '\tcheck_${arch}_branches()'
	}
	source += '
fn check_non_branch_operands() {
	asm goto rv64 {
		bext a0, a0, a0
		jalr a0
		jr a0
		c.jr a0
		; ; ; ; a0
	}
	a0:
}

'
	source += 'fn main() {\n${calls.join('\n')}\n\tcheck_non_branch_operands()\n}\n'
	generate, c_source := generate_inline_asm_c_for_arch('goto_riscv_program', source, 'riscv64')
	assert generate.exit_code == 0, generate.output
	for arch in arches {
		body := inline_asm_function_body(c_source, 'check_${arch}_branches')
		assert body.contains('__asm__ goto ('), body
		for instruction in [
			'beq zero, zero, %l[__v_user_goto_0]',
			'bne a0, a1, %l[__v_user_goto_0]',
			'bgt a0, a1, %l[__v_user_goto_0]',
			'bgtz a0, %l[__v_user_goto_0]',
			'j %l[__v_user_goto_0]',
			'jal zero, %l[__v_user_goto_0]',
			'call t0, %l[__v_user_goto_0]',
			'tail %l[__v_user_goto_0], t0',
			'jump %l[__v_user_goto_0], t0',
			'c.j %l[__v_user_goto_0]',
			'c.beqz a0, %l[__v_user_goto_0]',
			'c.bnez a0, %l[__v_user_goto_0]',
			'retry: BEQ zero, zero, %l[__v_user_goto_0]',
		] {
			assert body.contains('"${instruction}\\n\\t"'), body
		}
		assert body.contains(': __v_user_goto_0'), body
	}
	operands := inline_asm_function_body(c_source, 'check_non_branch_operands')
	assert operands.contains('"bext a0, a0, a0\\n\\t"'), operands
	assert operands.contains('"jalr a0\\n\\t"'), operands
	assert operands.contains('"jr a0\\n\\t"'), operands
	assert operands.contains('"c.jr a0\\n\\t"'), operands
	assert !operands.contains('%l['), operands
}

fn test_asm_goto_rejects_invalid_lock_scope_targets() {
	check_inline_asm_rejections('goto_lock_rejections', [
		InlineAsmRejection{
			name:     'goto_lock_scope'
			source:   'struct Counter {
mut:
	value int
}

fn main() {
	shared counter := Counter{}
	lock counter {
		asm goto amd64 {
			jmp done
			; ; ; ; done
		}
	}
	done:
}
'
			expected: ['different `lock`/`rlock` scope']
		},
		InlineAsmRejection{
			name:     'goto_rlock_scope'
			source:   'struct Counter {
mut:
	value int
}

fn main() {
	shared counter := Counter{}
	rlock counter {
		asm goto amd64 {
			jmp done
			; ; ; ; done
		}
	}
	done:
}
'
			expected: ['different `lock`/`rlock` scope']
		},
		InlineAsmRejection{
			name:     'goto_lock_scope_closure'
			source:   'struct Counter {
mut:
	value int
}

fn main() {
	shared counter := Counter{}
	f := fn [shared counter] () {
		lock counter {
			asm goto amd64 {
				jmp done
				; ; ; ; done
			}
		}
		done:
	}
	f()
}
'
			expected: ['different `lock`/`rlock` scope']
		},
		InlineAsmRejection{
			name:     'goto_undeclared_label'
			source:   'struct Counter {
mut:
	value int
}

fn main() {
	shared counter := Counter{}
	lock counter {
		asm goto amd64 {
			jmp done
			; ; ; ; done
		}
	}
}
'
			expected: ['`asm goto` cannot jump to label `done`']
		},
	])!
}

fn test_asm_goto_within_lock_scope_is_allowed() {
	generate, c_source := generate_inline_asm_c('goto_within_lock_scope_program', 'struct Counter {
mut:
	value int
}

fn main() {
	shared counter := Counter{}
	lock counter {
		asm goto amd64 {
			jmp done
			; ; ; ; done
		}
		done:
	}
}
')
	assert generate.exit_code == 0, generate.output
	assert c_source.contains('jmp %l[__v_user_goto_0]'), c_source
	assert !c_source.contains('#error asm goto'), c_source
}

fn test_asm_goto_across_objectless_lock_is_allowed() {
	generate, c_source := generate_inline_asm_c('goto_objectless_lock_program', 'fn main() {
	lock {
		asm goto amd64 {
			jmp done
			; ; ; ; done
		}
	}
	done:
}
')
	assert generate.exit_code == 0, generate.output
	assert c_source.contains('jmp %l[__v_user_goto_0]'), c_source
	assert !c_source.contains('#error asm goto'), c_source
}

fn generate_inline_asm_c(name string, source string) (os.Result, string) {
	return generate_inline_asm_c_for_arch(name, source, 'amd64')
}

fn generate_inline_asm_c_for_arch(name string, source string, arch string) (os.Result, string) {
	source_path := '${inline_asm_tmp_path(name)}.v'
	c_path := '${inline_asm_tmp_path(name)}.c'
	defer {
		os.rm(source_path) or {}
		os.rm(c_path) or {}
	}
	os.write_file(source_path, source) or { panic(err) }
	result := run_inline_asm_c(['-os', 'linux', '-arch', '${arch}', '-cc', 'clang', '-o', c_path,
		source_path])
	c_source := os.read_file(c_path) or { '' }
	return result, c_source
}

fn inline_asm_function_body(c_source string, name string) string {
	signature := 'void ${name}(void) {\n'
	assert c_source.contains(signature), name
	return c_source.all_after(signature).all_before('\n}')
}

struct InlineAsmLoweringCase {
	name      string
	source    string
	expected  []string
	forbidden []string
}

fn check_inline_asm_lowering_cases(name string, cases []InlineAsmLoweringCase) string {
	mut source := ''
	mut calls := []string{cap: cases.len}
	for case in cases {
		source += 'fn check_${case.name}() {${case.source}}\n\n'
		calls << '\tcheck_${case.name}()'
	}
	source += 'fn main() {\n${calls.join('\n')}\n}\n'
	generate, c_source := generate_inline_asm_c(name, source)
	assert generate.exit_code == 0, generate.output
	for case in cases {
		body := inline_asm_function_body(c_source, 'check_${case.name}')
		for fragment in case.expected {
			assert body.contains(fragment), '${case.name}: expected ${fragment}\n${body}'
		}
		for fragment in case.forbidden {
			assert !body.contains(fragment), '${case.name}: unexpected ${fragment}\n${body}'
		}
	}
	return generate.output
}

fn test_amd64_asm_lowers_operands_labels_and_syntax() {
	check_inline_asm_lowering_cases('amd64_operands_program', [
		InlineAsmLoweringCase{
			name:      'raw_template'
			source:    '
	mut value := i32(40)
	increment := i32(2)
	asm amd64 raw {
		"addl %[increment], %[value]\\n\\t"
		; [value] "+r" (value)
		; [increment] "r" (increment)
		; cc
	}
	println(value)
'
			expected:  ['"addl %[increment], %[value]\\n\\t"', '[value] "+r" (value)',
				'[increment] "r" (increment)', '"cc"']
			forbidden: ['.intel_syntax']
		},
		InlineAsmLoweringCase{
			name:     'intel_operands'
			source:   '
	mut value := 40
	increment := 2
	asm amd64 intel {
		add value, increment
		; (value)
		; (increment)
		; cc
	}
	println(value)
'
			expected: ['".intel_syntax noprefix\\n\\t"', '"add %V[value], %V[increment]\\n\\t"',
				'".att_syntax prefix\\n\\t"', '[value] "+r" (value)', '[increment] "r" (increment)']
		},
		InlineAsmLoweringCase{
			name:     'three_operand_imul'
			source:   '
	lhs := 6
	mut result := 0
	asm amd64 {
		imul result, lhs, 7
		; =r (result)
		; r (lhs)
		; cc
	}
	println(result)
'
			expected: ['"imul \$7, %[lhs], %[result]\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'intel_memory'
			source:   '
	asm amd64 intel {
		mov eax, dword ptr [rbx]
		vaddss xmm0, xmm1, xmm2, {rn-sae}
		fadd st, st(1)
	}
'
			expected: ['"mov eax, dword ptr [rbx]\\n\\t"', '"vaddss xmm0, xmm1, xmm2, {rn-sae}\\n\\t"',
				'"fadd st, st(1)\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'intel_decorators'
			source:   '
	input := u64(0)
	asm amd64 intel {
		vpxord zmm0{k1}{z}, zmm0, zmm0
		; ; r (input)
	}
'
			expected: ['"vpxord zmm0%{k1%}%{z%}, zmm0, zmm0\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'raw_avx512'
			source:   '
	asm amd64 raw {
		"vpxord %%zmm0, %%zmm0, %%zmm0%{%%k1%}%{z%}\\n\\t"
		; ; ; zmm0
		  k1
		  bnd0
		  bnd3
		  redzone
	}
'
			expected: ['"vpxord %%zmm0, %%zmm0, %%zmm0%{%%k1%}%{z%}\\n\\t"', '"zmm0"', '"k1"',
				'"bnd0"', '"bnd3"', '"redzone"']
		},
		InlineAsmLoweringCase{
			name:     'segment_address'
			source:   '
	mut value := u64(0)
	asm amd64 {
		mov value, fs:[value]
		; +r (value)
	}
'
			expected: ['"mov %%fs:(%[value]), %[value]\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'numeric_labels'
			source:   '
	asm amd64 {
		1:
		nop
		jmp b1
		jne f2
		2:
	}
'
			expected: ['"jmp 1b\\n\\t"', '"jne 2f\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'header_comment'
			source:   '
	asm amd64 /* raw */ {
		mov rax, rbx
	}
'
			expected: ['"mov %rbx, %rax\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'intel_amx'
			source:   '
	asm amd64 intel {
		tilezero tmm0
	}
'
			expected: ['"tilezero tmm0\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'intel_x86_64_alias'
			source:   '
	asm x86_64 intel {
		mov rAx, rBx
		lea rax, [rax + riz]
		lea eax, [eax + eiz]
	}
'
			expected: ['"mov rAx, rBx\\n\\t"', '"lea rax, [rax + riz]\\n\\t"',
				'"lea eax, [eax + eiz]\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'dotted_labels'
			source:   '
	asm amd64 {
		.L0: nop
		jmp .L0
		loop: ldr rax
	}
'
			expected: ['"jmp .L0\\n\\t"', '".L0: nop\\n\\t"', '"loop: ldr %rax\\n\\t"']
		},
		InlineAsmLoweringCase{
			name:     'architecture_guard'
			source:   '
	\$if arm64 {
		asm arm64 {
			nop
		}
	} \$else {
		asm amd64 {
			nop
		}
	}
'
			expected: ['"nop\\n\\t"']
		},
	])
}

fn test_x86_port_io_uses_32_bit_register_for_platform_int() {
	generate, c_source := generate_inline_asm_c('platform_int_port_io', 'fn read_port(port u16) int {
	mut result := 0
	asm amd64 {
		in result, port
		; =a (result)
		; Nd (port)
	}
	return result
}

fn main() {
	_ = read_port(0)
}
')
	assert generate.exit_code == 0, generate.output
	assert c_source.contains('"in %[port], %k[result]\\n\\t"'), c_source
}

struct InlineAsmRejection {
	name     string
	source   string
	expected []string
}

struct InlineAsmDiagnostic {
	file     string
	severity string
	message  string
}

fn test_amd64_inline_asm_rejects_invalid_operands_and_registers() {
	cases := [
		InlineAsmRejection{
			name:     'memory_constraint'
			source:   'fn main() {
	value := 1
	asm amd64 intel {
		mov eax, value
		; ; m (value)
	}
}
'
			expected: ['constraint `m` is not supported for operands in structured `intel` assembly']
		},
		InlineAsmRejection{
			name:     'immutable_bare_output'
			source:   'fn main() {
	value := u64(1)
	asm amd64 intel {
		inc value
		;  (value)
	}
}
'
			expected: ['`value` is immutable, declare it with `mut` to make it mutable']
		},
		InlineAsmRejection{
			name:     'immutable_read_write_output'
			source:   'fn main() {
	value := u64(1)
	asm amd64 intel {
		inc value
		; +r (value)
	}
}
'
			expected: ['`value` is immutable, declare it with `mut` to make it mutable']
		},
		InlineAsmRejection{
			name:     'non_lvalue_output'
			source:   'fn main() {
	asm amd64 intel {
		nop
		; (u64(1))
	}
}
'
			expected: ['inline assembly output must be an lvalue']
		},
		InlineAsmRejection{
			name:     'constraint_sections'
			source:   'fn main() {
	mut output := u64(0)
	a := u64(1)
	b := u64(2)
	c := u64(3)
	asm amd64 intel {
		nop
		; r (output)
		; =r (a) +r (b) &r (c)
	}
}
'
			expected: [
				'output constraint `r` must start with `=` or `+`',
				'input constraint `=r` cannot use output modifiers',
				'input constraint `+r` cannot use output modifiers',
				'input constraint `&r` cannot use output modifiers',
			]
		},
		InlineAsmRejection{
			name:     'narrow_register'
			source:   'fn main() {
	value := u32(7)
	asm amd64 intel {
		mov eax, value
		; ; r (value)
	}
}
'
			expected: ['hard register `eax` is 32-bit, but named operands in structured `intel` assembly expand to 64-bit registers']
		},
		InlineAsmRejection{
			name:     'default_enum_narrow_register'
			source:   'enum Kind {
	one
}

fn main() {
	value := Kind.one
	asm amd64 intel {
		mov eax, value
		; ; r (value)
	}
}
'
			expected: ['hard register `eax` is 32-bit, but named operands in structured `intel` assembly expand to 64-bit registers']
		},
		// The 64-bit mov accepted by the u64-backed enum checks the default enum as signed 32-bit.
		InlineAsmRejection{
			name:     'default_enum_wide_register'
			source:   'enum Kind {
	one
}

fn main() {
	value := Kind.one
	asm amd64 intel {
		mov rax, value
		; ; r (value)
	}
}
'
			expected: ['named source `value` has 32-bit signed type `default_enum_wide_register.Kind`, but instruction `mov` consumes the wider 64-bit register']
		},
		InlineAsmRejection{
			name:     'narrow_enum_register'
			source:   'enum Kind as u8 {
	one
}

fn main() {
	value := Kind.one
	asm amd64 intel {
		mov al, value
		; ; r (value)
	}
}
'
			expected: ['hard register `al` is 8-bit, but named operands in structured `intel` assembly expand to 64-bit registers']
		},
		InlineAsmRejection{
			name:     'register_suggestion'
			source:   'fn main() {
	asm amd64 {
		mov xmm01, xmm1
	}
}
'
			expected: ['unknown register `xmm01`; did you mean `xmm1`?']
		},
		InlineAsmRejection{
			name:     'clobber_suggestion'
			source:   'fn main() {
	asm amd64 {
		nop
		; ; ; raxx
	}
}
'
			expected: ['unknown clobbered register `raxx`; did you mean `rax`?']
		},
	]
	check_inline_asm_rejections('operand_rejections', cases)!
}

fn check_inline_asm_rejections(name string, cases []InlineAsmRejection) ! {
	root := inline_asm_tmp_path(name)
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut imports := []string{cap: cases.len}
	for case in cases {
		dir := os.join_path(root, case.name)
		os.mkdir(dir)!
		source := 'module ${case.name}\n\n' + case.source.replace_once('fn main()', 'pub fn check()')
		os.write_file(os.join_path(dir, '${case.name}.v'), source)!
		imports << 'import ${case.name} as _'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n${imports.join('\n')}\n\nfn main() {}\n')!
	output := os.join_path(root, 'out.c')
	result := run_inline_asm_c(['-os', 'linux', '-arch', 'amd64', '-cc', 'clang', '-json-errors',
		'-o', output, root])
	assert result.exit_code != 0, result.output

	mut errors := map[string][]string{}
	for line in result.output.split_into_lines() {
		diagnostic := json2.decode[InlineAsmDiagnostic](line) or { panic(line) }
		if diagnostic.severity == 'error' {
			errors[os.file_name(diagnostic.file)] << diagnostic.message
		}
	}
	for case in cases {
		messages := errors['${case.name}.v']
		for expected in case.expected {
			assert messages.any(it.contains(expected)), '${case.name}: expected ${expected}\n${messages}'
		}
	}
}

fn test_arm64_asm_accepts_sme_za_register() {
	generate, c_source := generate_inline_asm_c_for_arch('arm64_sme_za_program', 'fn main() {
	asm arm64 {
		zero {za}
		zero {za0.s}
		zero {za15.b}
		mov za0h.s[w12, 0], p0/m, z0.s
		mov za15v.s[w12, 0], p0/m, z0.s
		zero {zt0}
		ptrue pn8.b
		ptrue pn15.b
	}
}
', 'arm64')
	assert generate.exit_code == 0, generate.output
	assert c_source.contains('"zero {za}\\n\\t"'), c_source
	assert c_source.contains('"zero {za0.s}\\n\\t"'), c_source
	assert c_source.contains('"zero {za15.b}\\n\\t"'), c_source
	assert c_source.contains('"mov za0h.s[w12, 0], p0/m, z0.s\\n\\t"'), c_source
	assert c_source.contains('"mov za15v.s[w12, 0], p0/m, z0.s\\n\\t"'), c_source
	assert c_source.contains('"zero {zt0}\\n\\t"'), c_source
	assert c_source.contains('"ptrue pn8.b\\n\\t"'), c_source
	assert c_source.contains('"ptrue pn15.b\\n\\t"'), c_source
}

fn test_intel_asm_accepts_wide_enum_backing() {
	generate, c_source := generate_inline_asm_c('intel_wide_enum_register_program', 'enum Kind as u64 {
	one
}

fn main() {
	value := Kind.one
	asm amd64 intel {
		mov rax, value
		; ; r (value)
	}
}
')
	assert generate.exit_code == 0, generate.output
	assert c_source.contains('"mov rax, %V[value]\\n\\t"'), c_source
}

fn test_arm64_asm_accepts_operand_keywords() {
	generate, c_source := generate_inline_asm_c_for_arch('arm64_operand_keywords_program', 'fn main() {
	asm arm64 {
		dmb sy
		add x0, x1, x2, lsr 3
		add x0, x1, w2, sxtw
		csel x0, x1, x2, eq
		ptrue p0.b, vl1
		ptrue p1.b, vl256
		ptrue p2.b, pow2
		bti c
		bti j
		bti jc
		mrs x0, fpmr
		ADD X0, X1, X2, LSL 1
		smstart sm
		smstop sm
		sys #0, c7, c8, #0, x0
	}
}
', 'arm64')
	assert generate.exit_code == 0, generate.output
	assert c_source.contains('"dmb sy\\n\\t"'), c_source
	assert c_source.contains('"add x0, x1, x2, lsr 3\\n\\t"'), c_source
	assert c_source.contains('"ptrue p0.b, vl1\\n\\t"'), c_source
	assert c_source.contains('"ptrue p1.b, vl256\\n\\t"'), c_source
	assert c_source.contains('"ptrue p2.b, pow2\\n\\t"'), c_source
	assert c_source.contains('"bti c\\n\\t"'), c_source
	assert c_source.contains('"bti jc\\n\\t"'), c_source
	assert c_source.contains('"mrs x0, fpmr\\n\\t"'), c_source
	assert c_source.contains('"ADD X0, X1, X2, LSL 1\\n\\t"'), c_source
	assert c_source.contains('"smstart sm\\n\\t"'), c_source
	assert c_source.contains('"smstop sm\\n\\t"'), c_source
	assert c_source.contains('"sys #0, c7, c8, #0, x0\\n\\t"'), c_source
}

fn test_asm_for_another_arch_reports_the_target_mismatch() {
	generate, _ := generate_inline_asm_c_for_arch('arch_mismatch_program', 'fn main() {
	asm arm64 {
		nop
	}
}
', 'amd64')
	assert generate.exit_code != 0, generate.output
	assert generate.output.contains('`asm arm64` block in a build for the `amd64` target; guard the block with `\$if arm64 {}` or build with `-arch arm64`'), generate.output
	assert !generate.output.contains('not supported'), generate.output
}

struct GuardedAsmBuild {
	generate os.Result
	c_source string
}

fn test_asm_arch_hints_use_spellings_that_compile() {
	// The header accepts `x86_64`, `ia-32` and `x64`; `$if` does not, so the hint maps them.
	generate, _ := generate_inline_asm_c_for_arch('arch_alias_program', 'fn main() {
	asm x86_64 {
		nop
	}
	asm ia-32 {
		nop
	}
	asm rv64 {
		nop
	}
	asm riscv32 {
		nop
	}
	asm arm32 {
		nop
	}
	asm ppc64le {
		nop
	}
	asm x32 {
		nop
	}
}
', 'arm64')
	assert generate.exit_code != 0, generate.output
	assert generate.output.contains('`asm x86_64` block in a build for the `arm64` target; guard the block with `\$if amd64 {}` or build with `-arch amd64`'), generate.output
	assert generate.output.contains('`asm ia-32` block in a build for the `arm64` target; guard the block with `\$if i386 {}` or build with `-arch x86`'), generate.output
	assert generate.output.contains('`asm rv64` block in a build for the `arm64` target; guard the block with `\$if rv64 {}` or build with `-arch riscv64`'), generate.output
	// The C backend lowers riscv32 since #34703, so `-arch riscv32` is offered too.
	assert generate.output.contains('`asm riscv32` block in a build for the `arm64` target; guard the block with `\$if rv32 {}` or build with `-arch riscv32`'), generate.output
	assert generate.output.contains('`asm arm32` block in a build for the `arm64` target; guard the block with `\$if arm32 {}` or build with `-arch arm32`'), generate.output
	assert generate.output.contains('`asm ppc64le` block in a build for the `arm64` target; guard the block with `\$if ppc64le {}` or build with `-arch ppc64le`'), generate.output
	// `x32` is not a spelling the header accepts for x86, so `-arch x86` alone would not help.
	assert generate.output.contains('`asm x32` block in a build for the `arm64` target; guard the block with `\$if i386 {}`, or write `asm x86 { ... }` and build with `-arch x86`'), generate.output
	arches := ['amd64', 'x86', 'riscv64', 'riscv32']
	builds := parallel.amap(arches, fn (arch string) GuardedAsmBuild {
		// Every hinted guard compiles, and selects the block only in a build for its own target.
		guarded, c_source := generate_inline_asm_c_for_arch('arch_alias_guarded_${arch}', 'fn main() {
	\$if amd64 {
		asm x86_64 {
			nop
		}
	}
	\$if i386 {
		asm ia-32 {
			nop
		}
	}
	\$if rv64 {
		asm rv64 {
			nop
		}
	}
	\$if rv32 {
		asm riscv32 {
			nop
		}
	}
}
', arch)
		return GuardedAsmBuild{
			generate: guarded
			c_source: c_source
		}
	}, workers: 4)
	for i, build in builds {
		arch := arches[i]
		assert build.generate.exit_code == 0, '${arch}: ${build.generate.output}'
		assert build.c_source.contains('"nop\\n\\t"'), '${arch}: ${build.c_source}'
	}
}

fn test_asm_for_an_unknown_arch_is_not_a_target_mismatch() {
	generate, _ := generate_inline_asm_c_for_arch('arch_unknown_program', 'fn main() {
	asm foo {
		nop
	}
	asm raw {
		"nop"
	}
	asm x32 {
		nop
	}
}
', 'x86')
	assert generate.exit_code != 0, generate.output
	assert generate.output.contains('unknown inline assembly architecture `foo`'), generate.output
	// `raw` is a modifier, so the block simply lacks an architecture.
	assert generate.output.contains('inline assembly must name its architecture, for example `asm x86 { ... }`'), generate.output
	assert generate.output.contains('`asm x32` does not name the `x86` target; write `asm x86 { ... }`'), generate.output
	assert !generate.output.contains('-arch foo'), generate.output
	assert !generate.output.contains('`raw`'), generate.output
}

fn test_asm_on_a_c_target_without_lowering_names_the_target() {
	// riscv32 got a C lowering in #34703; mips64le still has none.
	generate, _ := generate_inline_asm_c_for_arch('mips64le_target_program', 'fn main() {
	asm mips64le {
		nop
	}
	asm amd64 {
		nop
	}
}
', 'mips64le')
	assert generate.exit_code != 0, generate.output
	// A guard for the build's own architecture would be circular, so none is suggested.
	assert generate.output.contains('inline assembly is not supported by the C backend for the `mips64le` target\n'), generate.output
	assert generate.output.contains('inline assembly is not supported by the C backend for the `mips64le` target; guard the block with `\$if amd64 {}`'), generate.output
}

fn test_asm_on_a_backend_without_lowering_names_the_backend() {
	workspace := os.join_path(os.vtmp_dir(), 'v3_inline_asm_wasm_${tempname.unique_token()}')
	os.mkdir(workspace)!
	defer { os.rmdir_all(workspace) or {} }
	v_bin := inline_asm_wasm_checker(workspace)
	source_path := os.join_path(workspace, 'wasm_backend_program.v')
	os.write_file(source_path, 'fn main() {
	asm arm64 {
		nop
	}
	asm {
		nop
	}
}
') or {
		panic(err)
	}
	check := os.exec([v_bin, '-b', 'wasm', '-check', source_path])
	assert check.exit_code != 0, check.output
	assert check.output.contains('inline assembly is not supported by the `wasm` backend; guard the block with `\$if arm64 {}`'), check.output
	assert check.output.contains('inline assembly is not supported by the `wasm` backend\n'), check.output
	assert !check.output.contains('`\$if  {}`'), check.output
}

fn test_asm_without_an_arch_asks_for_one() {
	generate, _ := generate_inline_asm_c_for_arch('arch_missing_program', 'fn main() {
	asm {
		nop
	}
}
', 'amd64')
	assert generate.exit_code != 0, generate.output
	assert generate.output.contains('inline assembly must name its architecture, for example `asm amd64 { ... }`'), generate.output
}

struct MoreArchAsmCase {
	arch        string
	instruction string
	expected    string
}

struct MoreArchAsmResult {
	generate      os.Result
	found         bool
	extra_operand bool
}

fn test_inline_asm_c_lowering_more_arches() {
	cases := [
		MoreArchAsmCase{'arm32', 'ldr out, [ptr]', 'ldr %[out], [%[ptr]]'},
		MoreArchAsmCase{'arm32', 'add out, ptr, 1', 'add %[out], %[ptr], #1'},
		MoreArchAsmCase{'ppc64', 'ld out, [ptr]', 'ld %[out], 0(%[ptr])'},
		MoreArchAsmCase{'ppc64le', 'ld out, [ptr + 8]', 'ld %[out], 8(%[ptr])'},
		MoreArchAsmCase{'s390x', 'lg out, [ptr]', 'lg %[out], 0(%[ptr])'},
		MoreArchAsmCase{'loongarch64', 'll.w out, [ptr], 0', 'll.w %[out], %[ptr], 0'},
		MoreArchAsmCase{'loongarch64', 'ld.d out, [ptr + 8]', 'ld.d %[out], %[ptr], 8'},
		MoreArchAsmCase{'loongarch64', 'ld.d out, [ptr]', 'ld.d %[out], %[ptr], 0'},
		MoreArchAsmCase{'sparc64', 'ldx [ptr], out', 'ldx [%[ptr]], %[out]'},
	]
	results := parallel.amap(cases, fn (case MoreArchAsmCase) MoreArchAsmResult {
		source := 'struct Words {
	first u64
	second u64
}
fn main() {
	n := Words{}
	mut out := uint(0)
	ptr := &n
	asm volatile ${case.arch} {
		${case.instruction}
		; =r (out)
		; r (ptr)
		; memory
	}
	_ = out
}
'
		name := 'more_arches_${tempname.unique_token()}'
		generate, c_source := generate_inline_asm_c_for_arch(name, source, case.arch)
		return MoreArchAsmResult{
			generate:      generate
			found:         c_source.contains(case.expected)
			extra_operand: c_source.contains(case.expected + ',')
		}
	}, workers: 4)
	for i, result in results {
		case := cases[i]
		assert result.generate.exit_code == 0, '${case.arch}: ${result.generate.output}'
		assert result.found, '${case.arch}: expected ${case.expected}'
		assert !result.extra_operand, '${case.arch}: unexpected extra operand'
	}
}
