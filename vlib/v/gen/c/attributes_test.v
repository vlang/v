module c

import os
import v.cmdexec
import v.flat
import v.token
import v.types

fn cgen_attribute_test_gen() &FlatGen {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	return &g
}

fn test_noinline_attribute_is_preserved_for_generic_specialization() {
	mut g := cgen_attribute_test_gen()
	g.ccompiler = 'clang'
	source_pos := token.new_span(1, 20, 40)
	template_id := g.a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'helper'
		pos:   source_pos
	})
	specialization_id := g.a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'helper_T_int'
		pos:   source_pos
	})
	g.a.specialized_fn_nodes[int(specialization_id)] = true
	g.decl_attrs[int(template_id)] = ['noinline']
	g.decl_attrs_by_source_position[flat_fn_source_position_key(g.a.nodes[int(template_id)])] = [
		'noinline',
	]

	assert g.fn_decl_c_attribute(template_id) == ''
	assert g.fn_decl_c_attribute(specialization_id) == ''
	assert g.fn_decl_inlining_prefix(template_id) == 'V_NOINLINE '
	assert g.fn_decl_inlining_prefix(specialization_id) == 'V_NOINLINE '

	g.ccompiler = 'msvc'
	assert g.fn_decl_c_attribute(specialization_id) == ''
	assert g.fn_decl_inlining_prefix(specialization_id) == '__declspec(noinline) '
}

fn test_inline_hint_preserves_external_linkage_and_specialization_attributes() {
	mut g := cgen_attribute_test_gen()
	g.ccompiler = 'clang'
	pos := token.new_span(1, 20, 40)
	source := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'helper', pos: pos })
	specialized := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'helper_T_int', pos: pos })
	g.a.specialized_fn_nodes[int(specialized)] = true
	g.decl_attrs[int(source)] = ['inline']
	g.decl_attrs_by_source_position[flat_fn_source_position_key(g.a.nodes[int(source)])] = [
		'inline',
	]
	assert g.fn_decl_inlining_prefix(source) == 'inline '
	assert g.fn_decl_inlining_prefix(specialized) == 'inline '
	g.ccompiler = 'msvc'
	assert g.fn_decl_inlining_prefix(specialized) == '__inline '
	g.decl_attrs[int(source)] = ['inline', 'noinline']
	assert g.fn_decl_inlining_prefix(source) == '__declspec(noinline) '
}

fn test_naked_attribute_is_emitted_for_every_c_compiler_but_msvc() {
	mut g := cgen_attribute_test_gen()
	g.ccompiler = 'gcc'
	pos := token.new_span(1, 20, 40)
	naked := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'naked_body', pos: pos })
	ordinary := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'ordinary_body', pos: pos })
	g.decl_attrs[int(naked)] = ['_naked']

	assert g.fn_decl_naked_prefix(naked) == '__attribute__((naked)) '
	assert g.fn_decl_naked_prefix(ordinary) == ''
	// Body generation tracks the naked prefix separately from lifecycle attributes.
	assert g.fn_decl_c_attribute(naked) == ''

	g.ccompiler = 'clang'
	assert g.fn_decl_naked_prefix(naked) == '__attribute__((naked)) '
	// MSVC spells this `__declspec(naked)` and supports it on x86 only, and it has
	// no inline assembly for a naked body to hold in the first place.
	g.ccompiler = 'msvc'
	assert g.fn_decl_naked_prefix(naked) == ''
}

fn test_public_naked_and_section_attributes_are_emitted() {
	mut g := cgen_attribute_test_gen()
	g.ccompiler = 'gcc'
	pos := token.new_span(1, 20, 40)
	isr := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'isr', pos: pos })
	g.decl_attrs[int(isr)] = ['naked', "section: '.text.isr'"]

	// `naked` is the public spelling of the existing `_naked` attribute.
	assert g.fn_decl_naked_prefix(isr) == '__attribute__((naked)) '
	assert g.fn_decl_c_attribute(isr) == '__attribute__((section(".text.isr"))) '

	// A bare `section` has no value to emit.
	g.decl_attrs[int(isr)] = ['section']
	assert g.fn_decl_c_attribute(isr) == ''

	g.decl_attrs[int(isr)] = ['naked', "section: '.text.isr'"]
	g.ccompiler = 'msvc'
	assert g.fn_decl_naked_prefix(isr) == ''
	assert g.fn_decl_c_attribute(isr) == ''
}

fn test_naked_and_section_attributes_in_generated_c() {
	root := os.join_path(os.vtmp_dir(), 'cgen_embedded_attributes_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(source_path, "@[naked; section: '.text.isr']
fn isr() {
}

@[section: '.vectors']
fn reset_handler() {
}

fn main() {
	isr()
	reset_handler()
}
")!
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-o', c_path, source_path])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(c_path)!
	// Both the prototype and the definition carry the attributes, naked first.
	assert c_source.contains('__attribute__((naked)) __attribute__((section(".text.isr"))) void isr(void);')
	assert c_source.contains('__attribute__((naked)) __attribute__((section(".text.isr"))) void isr(void) {')
	assert c_source.contains('__attribute__((section(".vectors"))) void reset_handler(void) {')
}

fn test_constructor_and_destructor_attributes_precede_function_declarators() {
	mut g := cgen_attribute_test_gen()
	pos := token.new_span(1, 20, 40)
	source := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'hook', pos: pos })
	specialized := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'hook_T_int', pos: pos })
	g.a.specialized_fn_nodes[int(specialized)] = true
	for attrs in [['_constructor'], ['_destructor'], ['_constructor', '_destructor']] {
		g.decl_attrs[int(source)] = attrs
		g.decl_attrs_by_source_position[flat_fn_source_position_key(g.a.nodes[int(source)])] = attrs
		expected := '__attribute__((${attrs.map(it.trim_left('_')).join(', ')})) '
		for compiler in ['gcc', 'clang', 'tcc'] {
			g.ccompiler = compiler
			assert g.fn_decl_c_attribute(source) == expected
			assert g.fn_decl_c_attribute(specialized) == expected
			assert g.fn_decl_c_attribute(flat.empty_node) == ''
		}
		g.ccompiler = 'msvc'
		assert g.fn_decl_c_attribute(source) == ''
		assert g.fn_decl_c_attribute(specialized) == ''
	}
}

fn test_exported_constructor_and_destructor_compile_and_run() {
	root := os.join_path(os.vtmp_dir(), 'cgen_lifecycle_attributes_${os.getpid()}')
	module_dir := os.join_path(root, 'policyhost')
	os.mkdir_all(module_dir)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	program := os.join_path(root, 'program')
	c_path := '${program}.c'
	os.write_file(source_path, 'import policyhost
fn main() { policyhost.run() }
')!
	os.write_file(os.join_path(module_dir, 'core.c.v'), "module policyhost
fn C.puts(&char) int
@[export: 'remember_environment'; _constructor]
fn remember_caller_environment() { C.puts(c'constructor') }
@[export: 'release_environment'; _destructor]
fn release_caller_environment() { C.puts(c'destructor') }
pub fn run() { C.puts(c'main') }
")!
	// Name a GCC-style compiler: `-cc msvc`, which the MSVC CI jobs pass in VFLAGS,
	// writes no lifecycle attributes.
	compiler := os.find_abs_path_of_executable('gcc') or {
		os.find_abs_path_of_executable('clang') or { '' }
	}
	result := if compiler.len > 0 {
		cmdexec.run(@VEXE, ['-gc', 'none', '-cc', compiler, '-b', 'c', '-o', program, 'run',
			source_path])
	} else {
		cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-o', c_path, source_path])
	}
	assert result.exit_code == 0, result.output
	source := os.read_file(c_path)!
	assert source.contains('__attribute__((constructor)) void policyhost__remember_caller_environment(void) {')
	assert source.contains('__attribute__((destructor)) void policyhost__release_caller_environment(void) {')
	assert !source.contains('(void) __attribute__((constructor)) {')
	assert !source.contains('(void) __attribute__((destructor)) {')
	if compiler.len > 0 {
		assert result.output == 'constructor\nmain\ndestructor\n'
	}
}

fn test_optimize_hint_attributes_are_emitted_only_for_gcc_and_clang() {
	mut g := cgen_attribute_test_gen()
	hints := {
		'optimize_size':  ['Os', '__attribute__((optimize("Os"))) ']
		'optimize_speed': ['O3', '__attribute__((optimize("O3"))) ']
		'optimize_none':  ['O0', '__attribute__((optimize("O0"))) ']
	}
	mut line := 40
	for hint, pair in hints {
		pos := token.new_span(1, 20, line)
		line += 10
		expected_opt := 'optimize("${pair[0]}")'
		expected := pair[1]
		source := g.a.add_node(flat.Node{ kind: .fn_decl, value: 'hinted', pos: pos })
		specialized := g.a.add_node(flat.Node{
			kind:  .fn_decl
			value: 'hinted_T_int'
			pos:   pos
		})
		g.a.specialized_fn_nodes[int(specialized)] = true
		g.decl_attrs[int(source)] = [hint]
		g.decl_attrs_by_source_position[flat_fn_source_position_key(g.a.nodes[int(source)])] = [
			hint,
		]
		for compiler in ['gcc', 'clang', 'mingw'] {
			g.ccompiler = compiler
			assert g.fn_optimize_c_attribute(source) == expected_opt, compiler
			assert g.fn_decl_c_attribute(source) == expected, compiler
			assert g.fn_decl_c_attribute(specialized) == expected, compiler
		}
		for compiler in ['tcc', 'tinyc', 'msvc', 'cplusplus', ''] {
			g.ccompiler = compiler
			assert g.fn_optimize_c_attribute(source) == '', compiler
			assert g.fn_decl_c_attribute(source) == '', compiler
			assert g.fn_decl_c_attribute(specialized) == '', compiler
		}
	}
	// Multiple hints resolve to the last one, and combine with section attributes.
	combined := g.a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'combined'
		pos:   token.new_span(1, 20, line)
	})
	g.decl_attrs[int(combined)] = ['optimize_size', 'optimize_speed', "section: '.text.hot'"]
	g.ccompiler = 'clang'
	assert g.fn_decl_c_attribute(combined) == '__attribute__((optimize("O3"), section(".text.hot"))) '
	g.ccompiler = 'tcc'
	assert g.fn_decl_c_attribute(combined) == '__attribute__((section(".text.hot"))) '
	assert g.fn_decl_c_attribute(flat.empty_node) == ''
}

fn test_optimize_hint_attributes_in_generated_c() {
	root := os.join_path(os.vtmp_dir(), 'cgen_optimize_hints_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	gcc_c_path := os.join_path(root, 'gcc.c')
	tcc_c_path := os.join_path(root, 'tcc.c')
	os.write_file(source_path, '@[optimize_size]
fn size_hint() {}

@[optimize_speed]
fn speed_hint() {}

@[optimize_none]
fn no_opt_hint() {}

fn main() {
	size_hint()
	speed_hint()
	no_opt_hint()
}
')!
	// GCC and Clang receive a function-level optimize hint on both the
	// prototype and the definition.
	gcc_result := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'gcc', '-o', gcc_c_path, source_path])
	assert gcc_result.exit_code == 0, gcc_result.output
	gcc_source := os.read_file(gcc_c_path)!
	for pair in [
		['optimize("Os")', 'size_hint'],
		['optimize("O3")', 'speed_hint'],
		['optimize("O0")', 'no_opt_hint'],
	] {
		attr := '__attribute__((${pair[0]})) void ${pair[1]}(void)'
		assert gcc_source.contains('${attr};'), gcc_source
		assert gcc_source.contains('${attr} {'), gcc_source
	}
	// TinyCC does not implement the optimize attribute, so hints are omitted.
	tcc_result := cmdexec.run(@VEXE, ['-gc', 'none', '-cc', 'tcc', '-o', tcc_c_path, source_path])
	assert tcc_result.exit_code == 0, tcc_result.output
	tcc_source := os.read_file(tcc_c_path)!
	assert !tcc_source.contains('optimize('), tcc_source
}
