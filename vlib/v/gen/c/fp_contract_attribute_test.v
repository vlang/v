module c

import os
import v.cmdexec
import v.flat
import v.types

fn fp_contract_test_gen() &FlatGen {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	return &g
}

fn test_fp_contract_helpers_select_compiler_specific_emission() {
	mut g := fp_contract_test_gen()
	for mode in ['off', 'on', 'fast'] {
		fn_id := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'mul_add_${mode}' })
		g.decl_attrs[int(fn_id)] = ['fp_contract: ${mode}']

		g.ccompiler = 'gcc'
		assert g.fn_decl_fp_contract_mode(fn_id, 'main') == mode
		assert g.fn_decl_fp_contract_c_attribute(fn_id, 'main') == '__attribute__((optimize("fp-contract=${mode}"))) '
		assert g.fn_decl_fp_contract_prefix(fn_id, 'main') == ''
		assert g.fn_decl_fp_contract_suffix(fn_id, 'main') == ''
		assert g.fn_body_fp_contract_pragma(fn_id, 'main') == ''

		g.ccompiler = 'clang'
		assert g.fn_decl_fp_contract_c_attribute(fn_id, 'main') == ''
		assert g.fn_body_fp_contract_pragma(fn_id, 'main') == '#pragma clang fp contract(${mode})\n'

		g.ccompiler = 'msvc'
		contract := if mode == 'off' { 'off' } else { 'on' }
		assert g.fn_decl_fp_contract_c_attribute(fn_id, 'main') == ''
		assert g.fn_decl_fp_contract_prefix(fn_id, 'main') == '#pragma float_control(push)\n#pragma fp_contract(${contract})\n'
		assert g.fn_decl_fp_contract_suffix(fn_id, 'main') == '#pragma float_control(pop)\n'
		assert g.fn_body_fp_contract_pragma(fn_id, 'main') == ''

		for compiler in ['tcc', 'tinyc'] {
			g.ccompiler = compiler
			assert g.fn_decl_fp_contract_c_attribute(fn_id, 'main') == ''
			assert g.fn_decl_fp_contract_prefix(fn_id, 'main') == ''
			assert g.fn_decl_fp_contract_suffix(fn_id, 'main') == ''
			assert g.fn_body_fp_contract_pragma(fn_id, 'main') == ''
		}
	}
}

fn test_fp_contract_module_setting_and_function_override() {
	mut g := fp_contract_test_gen()
	g.ccompiler = 'gcc'
	off_fn := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'off_fn' })
	on_fn := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'on_fn' })
	fast_fn := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'fast_fn' })
	plain_fn := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'plain_fn' })
	g.decl_attrs[int(off_fn)] = ['fp_contract: off']
	g.decl_attrs[int(on_fn)] = ['fp_contract: on']
	g.decl_attrs[int(fast_fn)] = ['fp_contract: fast']
	g.fp_contract_modules['strict_math'] = 'off'

	assert g.fn_decl_fp_contract_mode(off_fn, 'main') == 'off'
	assert g.fn_decl_fp_contract_mode(plain_fn, 'strict_math') == 'off'
	assert g.fn_decl_fp_contract_mode(on_fn, 'strict_math') == 'on'
	assert g.fn_decl_fp_contract_mode(fast_fn, 'strict_math') == 'fast'
	assert g.fn_decl_fp_contract_mode(plain_fn, 'main') == ''
	assert g.fn_decl_fp_contract_c_attribute(plain_fn, 'strict_math') == '__attribute__((optimize("fp-contract=off"))) '
	assert g.fn_decl_fp_contract_c_attribute(on_fn, 'strict_math') == '__attribute__((optimize("fp-contract=on"))) '
	assert g.fn_decl_fp_contract_c_attribute(fast_fn, 'strict_math') == '__attribute__((optimize("fp-contract=fast"))) '
	assert g.fn_decl_fp_contract_c_attribute(plain_fn, 'main') == ''
}

fn test_fp_contract_attribute_in_generated_c() {
	root := os.join_path(os.vtmp_dir(), 'cgen_fp_contract_attr_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(source_path, '@[fp_contract: off]
module main

@[noinline]
fn off_by_module(a f64, b f64) f64 {
	return a * b - 1.0
}

@[fp_contract: on]
@[noinline]
fn on_override(a f64, b f64) f64 {
	return a * b - 1.0
}

@[fp_contract: fast]
@[noinline]
fn fast_override(a f64, b f64) f64 {
	return a * b - 1.0
}

@[fp_contract: off]
@[noinline]
fn off_by_fn(a f64, b f64) f64 {
	return a * b - 1.0
}

@[fp_contract: off]
fn generic_off[T](a T, b T) T {
	return a * b
}

@[noinline]
fn inherited_off(a f64, b f64) f64 {
	return a * b - 1.0
}

fn main() {
	println(off_by_module(1.0, 1.0) + on_override(1.0, 1.0) + fast_override(1.0, 1.0)
		+ off_by_fn(1.0, 1.0) + generic_off(1.0, 1.0) + inherited_off(1.0, 1.0))
}
')!
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-o', c_path, source_path])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(c_path)!
	gcc_attr := '__attribute__((optimize("fp-contract=off"))) '
	for name in ['off_by_module', 'off_by_fn', 'generic_off_T_f64', 'inherited_off'] {
		assert c_source.contains('${gcc_attr}double ${name}(double a, double b'), c_source
	}
	assert c_source.contains('${gcc_attr}double generic_off_T_f64(double a, double b);'), c_source
	assert c_source.contains('${gcc_attr}int wmain(int argc') || c_source.contains('${gcc_attr}int main(int argc'), c_source
	assert c_source.contains('__attribute__((optimize("fp-contract=on"))) double on_override(double a, double b) {'), c_source
	assert c_source.contains('__attribute__((optimize("fp-contract=fast"))) double fast_override(double a, double b) {'), c_source
	assert !c_source.contains('${gcc_attr}double on_override('), c_source
	assert !c_source.contains('${gcc_attr}double fast_override('), c_source
}

fn test_fp_contract_default_leaves_unannotated_functions_unchanged() {
	root := os.join_path(os.vtmp_dir(), 'cgen_fp_contract_default_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(source_path, 'module main

@[fp_contract: off]
fn strict_mul_add(a f64, b f64) f64 {
	return a * b + 1.0
}

fn unconstrained_mul_add(a f64, b f64) f64 {
	return a * b + 1.0
}

fn main() {
	println(strict_mul_add(1.0, 2.0) + unconstrained_mul_add(1.0, 2.0))
}
')!
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-o', c_path, source_path])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(c_path)!
	gcc_attr := '__attribute__((optimize("fp-contract=off"))) '
	assert c_source.contains('${gcc_attr}double strict_mul_add(double a, double b) {'), c_source
	assert c_source.contains('double unconstrained_mul_add(double a, double b) {'), c_source
	assert !c_source.contains('${gcc_attr}double unconstrained_mul_add('), c_source
}

fn test_fp_contract_module_setting_applies_to_imported_modules() {
	root := os.join_path(os.vtmp_dir(), 'cgen_fp_contract_module_${os.getpid()}')
	module_dir := os.join_path(root, 'strictmath')
	os.mkdir_all(module_dir)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(os.join_path(module_dir, 'strict.v'), '@[fp_contract: off]
module strictmath

pub fn sub(a f64, b f64) f64 {
	return a * b - 1.0
}
')!
	os.write_file(source_path, 'import strictmath

fn main() {
	println(strictmath.sub(2.0, 3.0))
}
')!
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-o', c_path, source_path])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(c_path)!
	assert c_source.contains('__attribute__((optimize("fp-contract=off"))) double strictmath__sub(double a, double b) {'), c_source
}

fn test_fp_contract_fast_module_setting_with_off_override() {
	root := os.join_path(os.vtmp_dir(), 'cgen_fp_contract_fast_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(source_path, '@[fp_contract: fast]
module main

@[fp_contract: off]
fn strict_mul(a f64, b f64) f64 {
	return a * b + 1.0
}

fn fused_mul(a f64, b f64) f64 {
	return a * b + 1.0
}

fn main() {
	println(strict_mul(1.0, 2.0) + fused_mul(1.0, 2.0))
}
')!
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-o', c_path, source_path])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(c_path)!
	fast_attr := '__attribute__((optimize("fp-contract=fast"))) '
	off_attr := '__attribute__((optimize("fp-contract=off"))) '
	assert c_source.contains('${fast_attr}double fused_mul(double a, double b) {'), c_source
	assert c_source.contains('${off_attr}double strict_mul(double a, double b) {'), c_source
	assert !c_source.contains('${fast_attr}double strict_mul('), c_source
}

fn fp_contract_assembly_body(asm_text string, symbol string) string {
	lines := asm_text.split('\n')
	mut start := -1
	for i, line in lines {
		if line.starts_with('${symbol}:') {
			start = i + 1
			break
		}
	}
	if start < 0 {
		return ''
	}
	mut body := []string{}
	for i in start .. lines.len {
		line := lines[i]
		if i > start && (line.starts_with('.globl ') || line.starts_with('.seh_proc ')) {
			break
		}
		body << line
	}
	return body.join('\n')
}

fn test_fp_contract_off_prevents_gcc_fma_contraction() {
	root := os.join_path(os.vtmp_dir(), 'cgen_fp_contract_fma_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	asm_path := os.join_path(root, 'main.s')
	os.write_file(source_path, 'module main

@[noinline]
@[fp_contract: off]
fn fma_off(a f64, b f64) f64 {
	return a * b - 1.0
}

@[noinline]
fn fma_default(a f64, b f64) f64 {
	return a * b - 1.0
}

fn main() {
	println(fma_off(2.0, 3.0) + fma_default(2.0, 3.0))
}
')!
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-o', c_path, source_path])
	assert generated.exit_code == 0, generated.output
	assembled := cmdexec.run('gcc', ['-std=gnu11', '-O3', '-march=native', '-S', '-o', asm_path,
		c_path])
	assert assembled.exit_code == 0, assembled.output
	asm_text := os.read_file(asm_path)!
	off_body := fp_contract_assembly_body(asm_text, 'fma_off')
	default_body := fp_contract_assembly_body(asm_text, 'fma_default')
	assert off_body.len > 0 && default_body.len > 0, asm_text
	assert !(off_body.contains('fmsub') || off_body.contains('fmadd')), off_body
	assert off_body.contains('mulsd') && off_body.contains('subsd'), off_body
	// Positive control: on an FMA-capable host the unannotated function fuses,
	// which is exactly what `@[fp_contract: off]` prevents.
	fma_probe := cmdexec.run('gcc', ['-march=native', '-Q', '--help=target'])
	if fma_probe.exit_code == 0 && fma_probe.output.split('\n').any(it.contains('-mfma')
		&& it.contains('[enabled]')) {
		assert default_body.contains('fmsub') || default_body.contains('fmadd'), default_body
	}
}

fn test_fp_contract_off_keeps_ieee_rounding_in_prod_build() {
	root := os.join_path(os.vtmp_dir(), 'cgen_fp_contract_prod_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	program := os.join_path(root, 'program')
	os.write_file(source_path, r"module main

import math

@[noinline]
@[fp_contract: off]
fn strict_sub(a f64, b f64, c f64) f64 {
	return a * b - c
}

fn main() {
	a := 1.0 + math.ldexp(1.0, -27)
	b := 1.0 - math.ldexp(1.0, -27)
	println('${strict_sub(a, b, 1.0):.17e}')
}
")!
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-prod', '-cflags',
		'-march=native -ffp-contract=fast', '-o', c_path, source_path])
	assert generated.exit_code == 0, generated.output
	assert os.read_file(c_path)!.contains('__attribute__((optimize("fp-contract=off"))) ')
	build := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-prod', '-cflags',
		'-march=native -ffp-contract=fast', '-o', program, source_path])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '0.00000000000000000e+00', run.output
}
