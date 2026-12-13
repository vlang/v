module c

import encoding.utf8.validate
import os
import strings
import v.cmdexec
import v.flat
import v.types

fn formatted_enum_interp_c_expr(format string) string {
	mut a := flat.FlatAst.new()
	value_id := a.add_val(.int_literal, '5')
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.gen_formatted_string_interp_child_expr(value_id, types.Enum{
		name_id: flat.source_type_id('Color')
	}, format)
	return g.sb.str()
}

fn formatted_u8_interp_c_expr(format string) string {
	mut a := flat.FlatAst.new()
	value_id := a.add_val(.int_literal, '102')
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.gen_formatted_string_interp_child_expr(value_id, types.Type(types.u8_), format)
	return g.sb.str()
}

fn test_voidptr_function_value_detection_prefers_explicit_node_type() {
	mut a := flat.FlatAst.new()
	stale_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'callback'
		typ:   flat.source_type_id('fn ()')
	})
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('gg.WindowReadbackId')] = []types.StructField{}
	tc.struct_modules[flat.source_type_id('gg.WindowReadbackId')] = 'gg'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	value_node := flat.Node{
		kind:  .ident
		value: 'request'
		typ:   flat.source_type_id('gg.WindowReadbackId')
	}
	assert type_is_fn_value(g.usable_expr_type(stale_id))
	assert !g.node_is_fn_value_for_voidptr(stale_id, value_node)
}

fn test_cached_string_literal_table_preserves_explicit_initializers() {
	mut g := FlatGen.new()
	g.cache_stable_symbols = true
	g.intern_string('literal')
	g.string_literals()
	assert g.sb.str() == 'static const string _str_0 = {(u8*)"literal", 7, 1};\n\n'
}

// regular_string_literal_table returns a noncached literal table holding `entries`.
fn regular_string_literal_table(entries string) string {
	return '#pragma push_macro("_SL")\n#undef _SL\n#define _SL(id, s, n) static const string id = {(u8*)s, n, 1}\n${entries}#undef _SL\n#pragma pop_macro("_SL")\n\n'
}

fn test_string_literal_table_uses_declaration_macros_in_regular_and_split_c_output() {
	for split in [false, true] {
		mut g := FlatGen.new()
		g.cache_split = split
		g.intern_string('literal')
		g.string_literals()
		assert g.sb.str() == regular_string_literal_table('_SL(_str_0, "literal", 7);\n')
	}
}

fn test_cross_string_literal_declarations_preserve_byte_lengths() {
	for ccompiler in ['clang', 'gcc', 'tcc', 'msvc'] {
		mut g := FlatGen.new()
		g.ccompiler = ccompiler
		g.set_output_cross_c(true)
		g.intern_string('a\x00b')
		g.string_literals()
		assert g.sb.str() == regular_string_literal_table('_SL(_str_0, "a\\000b", 3);\n')
	}
}

fn test_long_string_literal_table_entries_split_without_changing_bytes() {
	// The compiler's embedded C prelude exceeds MSVC's per-literal limit.
	value := ('prelude\\\"\n\t\r\x00\x7f' + 'x'.repeat(501)).repeat(40)
	for stable in [false, true] {
		for split in [false, true] {
			mut g := FlatGen.new()
			g.cache_stable_symbols = stable
			g.cache_split = split
			g.ccompiler = 'msvc'
			g.intern_string(value)
			g.string_literals()
			output := g.sb.str()
			assert output.contains('"\n"')
			for line in output.split_into_lines() {
				assert line.len < 4095
			}
			joined := output.replace('"\n"', '')
			if stable {
				assert joined == 'static const string _str_0 = {(u8*)"${c_escape(value)}", ${value.len}, 1};\n\n'
			} else {
				assert joined == regular_string_literal_table('_SL(_str_0, "${c_escape(value)}", ${value.len});\n')
			}
		}
	}
}

fn test_string_literal_macros_preserve_c_names() {
	root := os.join_path(os.vtmp_dir(), 'string_literal_c_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	header := os.join_path(root, 'binding.h')
	binary := os.join_path(root, 'main')
	// The function must not expand the helper, and the header's own `_SL` macro
	// must still be defined after the literal table: without it the call returns 40.
	os.write_file(header, 'static inline int _SL(void) { return 40; }\n#define _SL() (_SL() + 2)\n')!
	os.write_file(source, 'module main
#include "${header.replace('\\', '/')}"
#include "@VEXEROOT/vlib/v/gen/c/testdata/string_literal_members.h"
fn C._SL() int
@[typedef]
struct C.LiteralMembers {
mut:
	_str_0 int
	_str_1 int
}
fn main() {
	mut value := C.LiteralMembers{_str_0: 7, _str_1: 11}
	value._str_0 += 1
	println("member \${value._str_0}, \${value._str_1}")
	result := C._SL()
	println("binding: \${result}")
}
')!
	mut modes := [['-keepc'], ['-nocache'], ['-nocache', '-no-parallel']]
	$if bsd || linux {
		modes << ['-nocache', '-parallel-cc']
	}
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := $if windows { 'gcc' } $else { 'clang' }
	mut compiler_flags := ['-gc', 'none', '-cc', cc, '-no-retry-compilation', '-showcc', '-o',
		binary]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// Keep the inferred define order to share the module cache.
			compiler_flags << '-glibc'
		}
	}
	for mode in modes {
		mut flags := [...compiler_flags, ...mode]
		$if linux {
			if '-nocache' in mode && os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
				flags << ['-d', 'no_segfault_handler']
			}
		}
		compiled := cmdexec.run(@VEXE, [...flags, source])
		assert compiled.exit_code == 0, '${mode}: ${compiled.output}'
		if '-parallel-cc' in mode {
			// Opaque header ownership requires the single-unit fallback.
			assert compiled.output.contains('src.c'), compiled.output
			assert !compiled.output.contains('unit_0.c'), compiled.output
			assert !compiled.output.contains('unit_1.c'), compiled.output
		}
		run := cmdexec.run(binary, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'member 8, 11\nbinding: 42\n', run.output
	}
}

fn test_character_interpolation_uses_rune_text() {
	assert formatted_u8_interp_c_expr('1c') == 'rune__str((u32)(102))'
	assert formatted_u8_interp_c_expr('3c') == 'v3_string_pad(rune__str((u32)(102)), 3, 0)'
}

fn test_character_interpolation_unwraps_integer_alias() {
	mut a := flat.FlatAst.new()
	value_id := a.add_val(.int_literal, '65')
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.gen_formatted_string_interp_child_expr(value_id, types.Alias{
		name_id:   flat.source_type_id('Code')
		base_type: &types.Type(types.u8_)
	}, 'c')
	assert g.sb.str() == 'rune__str((u32)(65))'
}

fn test_width_only_enum_interpolation_uses_enum_text() {
	assert formatted_enum_interp_c_expr('8') == 'v3_string_pad(Color__autostr(5), 8, 0)'
	assert formatted_enum_interp_c_expr('-8') == 'v3_string_pad(Color__autostr(5), 8, 1)'
	assert formatted_enum_interp_c_expr('08') == 'v3_string_zpad(Color__autostr(5), 8)'
	assert formatted_enum_interp_c_expr('8d') == 'v3_string_pad(i64__str((i64)(5)), 8, 0)'
}

fn test_ierror_interpolation_uses_dynamic_message_dispatch() {
	mut a := flat.FlatAst.new()
	err_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'err'
		typ:   flat.source_type_id('IError')
	})
	a.children << err_id
	interp_id := a.add_node(flat.Node{
		kind:           .string_interp
		children_start: 0
		children_count: 1
	})
	mut tc := types.TypeChecker.new(&a)
	tc.register_synth_type(err_id, types.Type(types.Interface{
		name_id: flat.source_type_id('IError')
	}))
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.gen_string_interp(a.nodes[int(interp_id)])
	assert g.sb.str() == 'string_plus_many(1, (string[1]){({ IError _ierror_msg0 = err; IError__msg(&_ierror_msg0); })})'
}

fn test_lowered_string_join_keeps_source_identifiers_out_of_its_temporary_namespace() {
	mut a := flat.FlatAst.new()
	name := '__v3_internal_symbol_join_0'
	part := a.add_node(flat.Node{
		kind:  .ident
		value: name
		typ:   flat.source_type_string
	})
	a.children << part
	a.children << part
	mut tc := types.TypeChecker.new(&a)
	tc.cur_scope.insert_id(flat.source_type_id(name), name, types.Type(types.string_))
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.gen_string_interp(flat.Node{
		kind:           .string_interp
		value:          '__v3_string_join'
		typ:            flat.source_type_string
		children_count: 2
	})
	output := g.sb.str()
	assert output.contains('string ${name}[2];')
	assert output.contains('${name}[0] = ${g.cname(name)};')
	assert output.contains('${name}[1] = ${g.cname(name)};')
	assert g.cname(name) != name
	assert output.contains('string_plus_many(2, ${name})')
}

fn test_string_literal_tables_escape_non_ascii_bytes() {
	assert c_segmented_string_literal('\xc3\x80\xc0\xaf\xf0\x9f\xff7') == '"\\303\\200\\300\\257\\360\\237\\3777"'
	for stable in [false, true] {
		mut g := FlatGen.new()
		g.cache_stable_symbols = stable
		g.intern_string('\xc3\x80\xc0\xaf\xf0\x9f\xff7')
		g.string_literals()
		output := g.sb.str()
		assert output.contains('"\\303\\200\\300\\257\\360\\237\\3777", 8')
		assert output.bytes().all(it < 128)
	}
	// Header filenames retain their original UTF-8 spelling.
	assert c_escape('résumé.h') == 'résumé.h'
}

fn test_string_literal_byte_escapes_respect_chunk_bounds() {
	mut raw := []u8{cap: 2048}
	for _ in 0 .. 8 {
		for byte in 0 .. 256 {
			raw << u8(byte)
		}
	}
	mut escaped := strings.new_builder(raw.len * 4)
	c_literal_escape_into(mut escaped, raw.bytestr())
	output := escaped.str()
	assert output.contains('"\n"')
	assert output.bytes().all(it < 128)
	for line in output.split_into_lines() {
		assert line.len <= c_string_literal_chunk_len + 2
	}
}

fn test_string_literal_bytes_round_trip_through_native_c() ! {
	dir := os.join_path(os.vtmp_dir(), 'string_literal_bytes_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	mut literal := strings.new_builder(1024)
	for byte in 0 .. 256 {
		literal.write_string('\\x${byte:02x}')
	}
	literal_text := literal.str().repeat(4)
	source := os.join_path(dir, 'main.v')
	os.write_file(source, "const constant_bytes = '${literal_text}'
const constant_adjacency = '\\xff7'
const aggregate_bytes = ['\\xff7', '\\x80']!

fn main() {
	bytes := '${literal_text}'
	assert bytes.len == 1024
	assert constant_bytes.len == 1024
	for i in 0 .. 1024 {
		assert bytes[i] == u8(i % 256)
		assert constant_bytes[i] == u8(i % 256)
	}
	assert constant_adjacency.bytes() == [u8(255), 55]
	assert aggregate_bytes[0].bytes() == [u8(255), 55]
	assert aggregate_bytes[1].bytes() == [u8(128)]
	assert '\\xff7'.bytes() == [u8(255), 55]
	assert '\\x007'.bytes() == [u8(0), 55]
	assert 'é🍀'.bytes() == [u8(195), 169, 240, 159, 141, 128]
	boundary := '${'a'.repeat(511)}é🍀'
	assert boundary[511..].bytes() == [u8(195), 169, 240, 159, 141, 128]
}
")!
	c_file := os.join_path(dir, 'windows.c')
	generated := cmdexec.run(@VEXE, ['-no-retry-compilation', '-os', 'windows', '-cc', 'msvc',
		'-o', c_file, source])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(c_file)!
	assert validate.utf8_string(c_source)
	assert c_source.contains('\\3777')
	binary := os.join_path(dir, 'program' + $if windows { '.exe' } $else { '' })
	compiled := cmdexec.run(@VEXE, ['-no-retry-compilation', '-nocache', '-gc', 'none', '-cc',
		@CCOMPILER, '-o', binary, source])
	assert compiled.exit_code == 0, compiled.output
	ran := cmdexec.run(binary, [])
	assert ran.exit_code == 0, ran.output
}

fn test_byte_global_object_and_callback_compile_and_run() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_byte_global_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	// V's own Windows clang command passes -municode, which the generated `wmain` entry needs.
	municode := $if windows { ['-municode'] } $else { []string{} }
	// A Windows `clang` usually targets the MSVC ABI, which has neither -municode
	// nor libm and libpthread, so use the MinGW gcc there.
	cc := $if windows { 'gcc' } $else { 'clang' }
	// The Windows builtin calls helpers of its native object (`#flag .../core_windows.o`),
	// which a direct C compile has to link as well.
	native_sources := $if windows {
		[os.join_path(@VEXEROOT, 'vlib', 'builtin', 'core_windows.c')]
	} $else {
		[]string{}
	}
	for fixture, source in {
		'scalar':   'module main
__global byte int
fn update() { byte = 8; byte += 2; byte++; byte-- }
fn read() int { return byte }
fn main() {
	println(byte)
	update()
	println(read())
	byte = 12
	println(byte)
	println(read())
}
'
		'function': 'module main
__global byte fn (int) int
fn increment(value int) int { return value + 1 }
fn main() { byte = increment; println(byte(8)) }
'
	} {
		v_file := os.join_path(test_dir, '${fixture}.v')
		c_file := os.join_path(test_dir, '${fixture}.c')
		bin_file := os.join_path(test_dir, fixture)
		os.write_file(v_file, source) or { panic(err) }
		// This fixture links C directly and tests global initializers, independently
		// of the native signal helper that ordinary V builds link automatically.
		generated := cmdexec.run(@VEXE, ['-d', 'no_segfault_handler', '-gc', 'none', '-enable-globals',
			'-cc', cc, '-o', c_file, v_file])
		assert generated.exit_code == 0, generated.output
		compiled := cmdexec.run(cc, ['-std=gnu11', ...municode, '-o', bin_file, c_file,
			...native_sources, '-lm', '-lpthread'])
		assert compiled.exit_code == 0, compiled.output
		executed := cmdexec.run(bin_file, [])
		assert executed.exit_code == 0, executed.output
		assert executed.output == if fixture == 'scalar' { '0\n10\n12\n12\n' } else { '9\n' }
	}
}

fn test_byte_global_symbol_mapping_preserves_external_names() {
	mut g := FlatGen.new()
	assert g.global_c_name('byte') != 'byte'
	assert g.global_c_name('main.byte') == g.global_c_name('byte')
	assert g.global_c_name('worker.byte') == 'worker__byte'
	assert g.global_c_name('C.byte') == 'byte'
	g.export_global_names['byte'] = 'external_byte'
	assert g.global_c_name('byte') == 'external_byte'
	g.export_global_names.clear()
	g.c_extern_global_names['byte'] = 'external_byte'
	assert g.global_c_name('byte') == 'external_byte'
}
