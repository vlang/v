module verify

import os
import v.pref

fn model_solver() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping target model solver tests: install ${kind}')
			return none
		}
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 10000
	}
}

fn statuses(program Program, config SolverConfig) !map[string]Status {
	mut result := map[string]Status{}
	for obligation in program.obligations {
		checked := check(obligation, config)!
		key := '${obligation.function_name}: ${obligation.description}'
		if key !in result || checked.status != .proved { result[key] = checked.status }
	}
	return result
}

fn test_comptime_branches_follow_the_host_target() ! {
	program := generate_partial('comptime.v', r'fn host() int {
	$if posix || windows {
		return 1
	} $else {
		for {}
	}
	return 2
}
fn choice(x int) int {
	$if tinyc {
		assert x > 0
	}
	return 0
}
fn compared() { $if debug == true { assert false } }
fn defined() { $if my_flag ? { assert false } }
', 64)!
	assert program.functions == 4
	assert program.skipped.len == 0
	compared := program.obligations.filter(it.function_name == 'compared')
	assert compared.len == 1
	assert compared[0].query().contains('() Bool)')
	choice := program.obligations.filter(it.function_name == 'choice')
	assert choice.len == 1
	assert choice[0].query().contains('(declare-fun ct_tinyc () Bool)')
	defined := program.obligations.filter(it.function_name == 'defined')
	assert defined.len == 1
	assert defined[0].query().contains('(declare-fun ct_my_flag () Bool)')
	if pref.host_target().os != 'windows' {
		// MSVC-only branches are not part of a non-Windows program.
		msvc := generate_partial('msvc.v', r'fn f() int { $if msvc { for {} }; return 0 }', 64)!
		assert msvc.functions == 1
		assert msvc.skipped.len == 0
	}
	if config := model_solver() {
		results := statuses(program, config)!
		assert results['choice: assertion: assert x > 0'] == .disproved
		assert results['compared: assertion: assert false'] == .disproved
		assert results['defined: assertion: assert false'] == .disproved
	}
}

fn test_c_builtins_use_documented_semantics() ! {
	program := generate_partial('builtins.c.v', 'fn C.__builtin_clz(x u32) i32
fn C.__builtin_ctzll(x u64) i32
fn C.__builtin_popcount(x u32) i32
fn C._BitScanForward(pos &int, x u32) u8
fn facts(x u32) i32 {
	assert C.__builtin_popcount(x) <= 32
	assert C.__builtin_popcount(0xff) == 8
	assert C.__builtin_clz(1) == 31
	assert C.__builtin_ctzll(u64(8)) == 3
	if x != 0 {
		return C.__builtin_clz(x) + C.__builtin_popcount(x)
	}
	return 32
}
fn zero(x u32) i32 {
	return C.__builtin_clz(x)
}
fn unmodeled(x u32) u8 {
	mut pos := 0
	return C._BitScanForward(&pos, x)
}
', 64)!
	// A C prototype has no V body. The unmodeled C call is abstract: `pos`,
	// whose address C receives, gets a fresh value.
	assert program.functions == 3
	assert program.skipped.len == 0
	if config := model_solver() {
		results := statuses(program, config)!
		for key, status in results {
			assert status == (if key.starts_with('zero:') {
				Status.disproved
			} else {
				Status.proved
			}), key
		}
	}
	// Only the exact documented prototype in a .c.v file is trusted.
	for name, source in {
		'wrong_type.c.v': 'fn C.__builtin_clz(x u64) i32\nfn f(x u64) i32 { return C.__builtin_clz(x) }'
		'plain.v':        'fn C.__builtin_clz(x u32) i32\nfn f(x u32) i32 { return C.__builtin_clz(x) }'
	} {
		untrusted := generate_partial(name, source, 64)!
		// The call is abstract: no zero-argument check and no counting model.
		assert untrusted.functions == 1, name
		assert untrusted.skipped.len == 0, name
		assert !untrusted.obligations.any(it.description.contains('nonzero')), name
	}
}

fn test_target_specific_declarations_are_all_checked() ! {
	sources := [
		SourceFile{
			file:        'pkg/value.v'
			source:      'module pkg
fn value(x u32) u32 ensures result == x { return x }
fn caller() u32 { assert true; return value(1) }
'
			module_name: 'pkg'
		},
		SourceFile{
			file:        'pkg/value.c.v'
			source:      'module pkg
fn C.puts(s &char) int
fn value(x u32) u32 ensures result == x { assert x < 10; return x }
'
			module_name: 'pkg'
		},
	]
	program := generate_sources(sources, 64)!
	assert program.functions == 3
	assert program.skipped.len == 0
	caller := program.obligations.filter(it.function_name == 'pkg.caller')
	// The C build may use either declaration, so the caller depends on both.
	assert program.obligations.any(it.function_name == 'pkg.value@value.c.v')
	for obligation in caller {
		assert 'pkg.value@value.v' in obligation.dependencies
		assert 'pkg.value@value.c.v' in obligation.dependencies
	}
	mismatch := generate_sources([
		SourceFile{
			file:        'pkg/value.v'
			source:      'module pkg
fn value(x u32) u32 { return x }
fn caller() u32 { assert true; return value(1) }
'
			module_name: 'pkg'
		},
		SourceFile{
			file:        'pkg/value.c.v'
			source:      'module pkg
fn value(x u64) u64 { return x }
'
			module_name: 'pkg'
		},
	], 64)!
	assert mismatch.functions == 2
	assert mismatch.skipped.len == 1
	assert mismatch.skipped[0].reason.contains('differ in signature')
	// Two declarations in the same file family without a target suffix are duplicates.
	duplicate := generate_sources([
		SourceFile{ file: 'pkg/a.v', source: 'module pkg\nfn value() {}', module_name: 'pkg' },
		SourceFile{ file: 'pkg/b.v', source: 'module pkg\nfn value() {}', module_name: 'pkg' },
	], 64)!
	assert duplicate.functions == 0
	assert duplicate.skipped.len == 2
}

fn test_unsafe_bit_reinterpretation() ! {
	program := generate_partial('bits.v', 'fn known() {
	f := f32(1.0)
	b := *unsafe { &u32(&f) }
	assert b == 0x3f800000
	n := f64(-0.0)
	nb := *unsafe { &u64(&n) }
	assert nb != 0
}
fn back(f f32) {
	b := *unsafe { &u32(&f) }
	g := *unsafe { &f32(&b) }
	assert g == f || g != g
}
fn nan_payload(b u32) {
	f := *unsafe { &f32(&b) }
	c := *unsafe { &u32(&f) }
	assert c == b
}
', 64)!
	assert program.functions == 3
	for source in ['fn f(x u32) u64 { return *unsafe { &u64(&x) } }',
		'fn f(x int) u64 { return *unsafe { &u64(&x) } }'] {
		rejected := generate_partial('unsafe.v', source, 64)!
		assert rejected.functions == 0, source
	}
	if config := model_solver() {
		results := statuses(program, config)!
		for key, status in results {
			// NaN encodings are not unique, so the model does not keep a NaN payload.
			assert status == (if key.starts_with('nan_payload:') {
				Status.disproved
			} else {
				Status.proved
			}), key
		}
	}
}

fn test_arm64_multiply_and_carry_asm() ! {
	source := 'fn product(x u64, y u64) {
	mut hi := u64(0)
	mut lo := u64(0)
	if x < 65536 && y < 65536 {
		asm arm64 {
			mul lo, x, y
			umulh hi, x, y
			; =&r (hi)
			  =&r (lo)
			; r (x)
			  r (y)
			; cc
		}
		assert hi == 0
		assert lo == x * y
	}
}
fn carry(x u64, z u64) {
	mut hi := u64(0)
	mut lo := u64(0)
	asm arm64 {
		adds lo, x, z
		adc hi, xzr, xzr
		; =&r (hi)
		  =&r (lo)
		; r (x)
		  r (z)
		; cc
	}
	assert hi <= 1
	assert (hi == 1) == (lo < x)
}
'
	program := generate_partial('asm.v', source, 64)!
	if pref.host_target().arch != 'arm64' {
		assert program.functions == 0
		return
	}
	assert program.functions == 2
	for rejected in ['=r (hi)', 'mov lo, x', 'adc hi, xzr, xzr\n\t\tadds lo, x, z'] {
		original := if rejected.starts_with('=') {
			'=&r (hi)'
		} else if rejected.starts_with('mov') {
			'mul lo, x, y'
		} else {
			'adds lo, x, z\n\t\tadc hi, xzr, xzr'
		}
		changed := generate_partial('asm.v', source.replace(original, rejected), 64)!
		assert changed.functions < 2, rejected
	}
	if config := model_solver() {
		for key, status in statuses(program, config)! {
			assert status == .proved, key
		}
	}
}

fn test_invariant_loops_forget_asm_outputs() ! {
	program := generate_partial('asm_loop.v', "fn f(n u64) {
	mut lo := u64(0)
	mut hi := u64(0)
	mut k := u64(0)
	for k < n {
		assert k <= n, 'invariant'
		asm arm64 {
			mul lo, k, n
			umulh hi, k, n
			; =&r (hi)
			  =&r (lo)
			; r (k)
			  r (n)
			; cc
		}
		k = k + 1
	}
	assert lo == 0
}
", 64)!
	if pref.host_target().arch != 'arm64' {
		assert program.functions == 0
		return
	}
	assert program.functions == 1
	if config := model_solver() {
		// The asm writes `lo` inside the loop, so it is unknown after the loop.
		for key, status in statuses(program, config)! {
			assert status == (if key.contains('assert lo == 0') {
				Status.disproved
			} else {
				Status.proved
			}), key
		}
	}
}
