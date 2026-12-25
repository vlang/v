module verify

import os

const abs_decl_source = 'fn C.abs(x i32) i32\n'

fn test_target_features_fail_closed() ! {
	for source in [
		'fn f(x i32) { assert C.abs(x) == x }',
		'fn C.abs(x int) int\nfn f(x int) { assert C.abs(x) == x }',
		'fn C.abs(x i32) i64\nfn f(x i32) { assert C.abs(x) == x }',
		'fn C.abs(x i32, y i32) i32\nfn f(x i32) { assert C.abs(x, x) == x }',
		abs_decl_source + abs_decl_source + 'fn f(x i32) { assert C.abs(x) == x }',
		abs_decl_source + 'fn f(x i32) { assert C.abs(x, x) == x }',
		abs_decl_source + 'fn f(x i32) { assert C.labs(x) == x }',
		'fn f() { assert ~sizeof(u32) > 0 }',
	] {
		program := generate_partial('unsupported.c.v', source + '\nfn caller() { assert true; f(0) }', 64)!
		// No C model is trusted: `f` is skipped or sees an abstract result.
		assert program.skipped.any(it.function_name == 'f')
			|| program.obligations.filter(it.function_name == 'f').all(uses_abstract_c_result(it)), source
		assert program.obligations.all(it.function_name != 'f' || uses_abstract_c_result(it)), source
	}
}

fn uses_abstract_c_result(obligation Obligation) bool {
	// The comparison itself is unknown for a C function without a declaration.
	return obligation.inputs.any(it.name.starts_with('result of C.')
		|| it.name.starts_with('C.'))
}

fn test_abs_model_requires_same_module_and_unmodified_declaration() ! {
	for prefix in ['JS.', ''] {
		source := 'fn ${prefix}abs(x i32) i32\nfn f(x i32) { assert C.abs(x) == x }'
		if _ := generate('foreign.c.v', source, 64) {
			assert false, source
		}
	}
	for decl in [abs_decl_source, '@[inline]\n' + abs_decl_source,
		'#flag -Dabs=labs\n' + abs_decl_source] {
		program := generate_sources([
			SourceFile{ file: 'abs.c.v', module_name: 'lib', source: decl },
			SourceFile{ file: 'main.c.v', module_name: 'main', source: 'fn f(x i32) { assert C.abs(x) == x }' },
		], 64)!
		// The prototype is in another module, so `C.abs` is only an abstract call.
		assert program.obligations.len > 0
		assert program.obligations.all(uses_abstract_c_result(it))
	}
	for source in ['@[inline]\n' + abs_decl_source, '#flag -Dabs=labs\n' + abs_decl_source] {
		program := generate_partial('other.c.v', source + 'fn f(x i32) { assert C.abs(x) == x }', 64)!
		assert program.skipped.any(it.function_name == 'f')
			|| program.obligations.all(uses_abstract_c_result(it))
	}
}

fn test_backend_rejects_unsupported_sources_and_output() ! {
	for source in [
		'fn f(x int) int { return x }',
		'fn f(x u32) u32 { return x / x }',
		'fn f(x u32) u32 { return x << x }',
		'fn f(x u32) u32 { assert true; return x }',
		'fn f(x u32) u32 { return x }\nfn other() {}',
		'fn f(x u32) u32 requires x > 0 { return x }',
	] {
		if _ := prepare_c_translation('test.v', source) {
			assert false, source
		}
	}
	translation := prepare_c_translation('test.v', 'fn f(x u32) u32 { return ~x }')!
	for emitted in [
		'',
		'u32 g(u32 x) { return ~x; }',
		'u32 f(u64 x) { return ~x; }',
		'u32 f(u32 x) { return ~unknown; }',
		'u32 f(u32 x) { return x && x; }',
		'u32 f(u32 x) { return x++ + x; }',
		'u32 f(u32 x) { return ~x; return x; }',
		'u32 f(u32 x) { return (x; }',
		'u32 f(u32 x) { return x); }',
		'u32 f(u32 x) { return x |; }',
		'u32 f(u32 x) { return ' + '~'.repeat(256) + 'x; }',
	] {
		if _ := translation.obligation(emitted) {
			assert false, emitted
		}
	}
}

fn test_target_and_backend_proofs_with_solver() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	path := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping target solver tests: install ${kind}')
		return
	}
	mut solver := new_solver(SolverConfig{ kind: kind, executable: path })!
	for bits in [32, 64] {
		source := abs_decl_source + 'fn f(x i32) {
			assert sizeof(bool) == 1
			assert sizeof(i16) == 2
			assert sizeof(u32) == 4
			assert sizeof(i64) == 8
			bytes := sizeof(int)
			assert bytes == ${bits / 8}
			assert int(sizeof(uint)) == ${bits / 8}
			if x == min_i32 { return }
			y := C.abs(x)
			assert y >= 0
			if x < 0 { assert y == -x } else { assert y == x }
		}'
		program := generate('target.c.v', source, bits)!
		assert program.functions == 1
		assert program.obligations.any(it.description.contains('INT_MIN'))
		for goal in program.obligations {
			assert solver.check(goal)!.status == .proved, goal.description
		}
		for bad in [
			'fn f() { assert sizeof(int) != ${bits / 8} }',
			abs_decl_source + 'fn f(x i32) { y := C.abs(x) }',
			abs_decl_source + 'fn f() { assert C.abs(-3) == -3 }',
		] {
			failure := generate('counterexample.c.v', bad, bits)!
			assert solver.check(failure.obligations.last())!.status == .disproved, bad
		}
		typ := 'u${bits}'
		translation := prepare_c_translation('mix.v', 'fn mix(x ${typ}, y ${typ}, z ${typ}) ${typ} { return ~(x | y) & z }')!
		header := '${typ} mix(${typ} x, ${typ} y, ${typ} z)'
		valid := translation.obligation('${header} { return z & ~(y | x); }')!
		assert solver.check(valid)!.status == .proved
		wrong := translation.obligation('${header} { return ~x | y & z; }')!
		assert solver.check(wrong)!.status == .disproved
	}
}
