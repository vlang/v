module wasm

// backend_helpers_test.v covers the WebAssembly backend's helper layer and the
// front-end metadata path that the SSA suite reaches only through full programs:
// instruction encoders no shape emits, the empty-section guard, the type
// classification of aggregate parameters and returns, import namespace forms,
// literal radix parsing, and import-path matching. The metadata cases go through
// the real parser/checker/transform pipeline and assert which functions become
// wasm candidates, so a guard is covered only when it accepts or refuses the
// type it is meant to classify.

import os
import time
import v.parser
import v.pref
import v.transform
import v.types

fn helper_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'wasm_helper_${name}_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

fn test_code_i32_store8_uses_byte_alignment() {
	mut c := Code{}
	c.i32_store8(12)
	assert c.bytes == [u8(0x3a), 0x00, 0x0c]
}

fn test_section_skips_an_empty_body() {
	mut empty := []u8{}
	section(mut empty, 0x01, []u8{})
	assert empty.len == 0
	mut written := []u8{}
	section(mut written, 0x02, [u8(7), 8])
	assert written == [u8(0x02), 0x02, 0x07, 0x08]
}

fn test_parse_int_literal_radix_prefixes() {
	assert parse_int_literal('0o17') == 15
	assert parse_int_literal('0O17') == 15
	assert parse_int_literal('0b1010') == 10
	assert parse_int_literal('0B1010') == 10
	assert parse_int_literal('0x1f') == 31
	assert parse_int_literal('0X1F') == 31
	assert parse_int_literal('-42') == -42
	assert parse_int_literal('1_000') == 1000
	// A malformed literal folds to zero rather than failing the backend.
	assert parse_int_literal('nope') == 0
}

// frontend_config runs source through parser, checker, transform and the wasm
// metadata collector, returning the SSA configuration or the first error.
fn frontend_config(source string) !SSAConfiguration {
	dir := helper_dir('config')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	defer {
		a.free_parents()
	}
	if p.diagnostics.len > 0 {
		return error(p.diagnostics.str())
	}
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	if tc.errors.len > 0 {
		return error(tc.errors.str())
	}
	tc.annotate_types()
	transform.transform(mut a, &tc)
	mut metadata := Gen.new(a, &tc, map[string]bool{})
	return metadata.ssa_configuration()
}

struct AggregateCase {
	tag  string
	src  string
	kept bool
}

fn test_ssa_configuration_classifies_aggregate_types() {
	mut deep := 'struct D0 {\n\tx int\n}\n'
	for i in 1 .. 10 {
		deep += 'struct D${i} {\n\td D${i - 1}\n}\n'
	}
	deep += 'fn takes_deep(d D9) int {\n\treturn 0\n}\n'
	cases := [
		AggregateCase{
			tag:  'takes_map'
			src:  'fn takes_map(m map[string]int) int {\n\treturn m["a"]\n}\n'
			kept: true
		},
		AggregateCase{
			tag:  'takes_nested_map'
			src:  'fn takes_nested_map(m map[string]map[string]int) int {\n\treturn 0\n}\n'
			kept: false
		},
		AggregateCase{
			tag:  'takes_option'
			src:  'fn takes_option(x ?int) int {\n\treturn x or { 0 }\n}\n'
			kept: true
		},
		AggregateCase{
			tag:  'gives_result'
			src:  'fn gives_result() !int {\n\treturn 1\n}\n'
			kept: true
		},
		AggregateCase{
			tag:  'gives_void_result'
			src:  'fn gives_void_result() !void {}\n'
			kept: true
		},
		AggregateCase{
			tag:  'pair'
			src:  'fn pair() (int, int) {\n\treturn 1, 2\n}\n'
			kept: true
		},
		AggregateCase{
			tag:  'takes_alias'
			src:  'type MyInt = int\n\nfn takes_alias(x MyInt) int {\n\treturn int(x)\n}\n'
			kept: true
		},
		AggregateCase{
			tag:  'takes_array'
			src:  'fn takes_array(x []int) int {\n\treturn x.len\n}\n'
			kept: true
		},
		AggregateCase{
			tag:  'takes_shape'
			src:  'struct Circle {\n\tr int\n}\n\nstruct Square {\n\ts int\n}\n\n' +
				'type Shape = Circle | Square\n\nfn takes_shape(s Shape) int {\n' +
				'match s {\n\t\tCircle { return s.r }\n\t\tSquare { return s.s }\n\t}\n' +
				'return 0\n}\n'
			kept: true
		},
		AggregateCase{
			tag:  'takes_mixed'
			src:  'struct Circle {\n\tr int\n}\n\nstruct Bad {\n\tc chan int\n}\n\n' +
				'type Mixed = Circle | Bad\n\nfn takes_mixed(s Mixed) int {\n\treturn 0\n}\n'
			kept: false
		},
		AggregateCase{
			tag:  'takes_fixed'
			src:  'fn takes_fixed(x [4]u8) int {\n\treturn int(x[0])\n}\n'
			kept: false
		},
		AggregateCase{
			tag:  'takes_struct'
			src:  'struct HasChan {\n\tc chan int\n}\n\nfn takes_struct(s HasChan) int {\n\treturn 0\n}\n'
			kept: false
		},
		AggregateCase{
			tag:  'takes_wide'
			src:  'fn takes_wide(x i128) int {\n\treturn 0\n}\n'
			kept: true
		},
		AggregateCase{
			tag:  'gives_bad_map'
			src:  'fn gives_bad_map() map[string]map[string]int {\n\treturn map[string]map[string]int{}\n}\n'
			kept: false
		},
		AggregateCase{
			tag:  'takes_deep'
			src:  deep
			kept: false
		},
	]
	for c in cases {
		config := frontend_config(c.src) or { panic('${c.tag}: ${err}') }
		if c.kept {
			assert c.tag in config.exports, '${c.tag} must be a wasm candidate: ${config.exports}'
		} else {
			assert c.tag !in config.exports, '${c.tag} must not be a wasm candidate: ${config.exports}'
		}
	}
}

fn test_wasm_import_namespace_forms() {
	// A single-quoted namespace attribute.
	single := "@[wasm_import_namespace: 'wasi_snapshot_preview1']\n" +
		'fn WASM.probe(buf &u8) int\n\npub fn use_probe() int {\n\tmut b := u8(0)\n' +
		'\tWASM.probe(&b)\n\treturn int(b)\n}\n'
	config := frontend_config(single) or { panic(err) }
	assert config.imports.len == 1, config.imports.str()
	assert config.imports[0].namespace == 'wasi_snapshot_preview1', config.imports[0].namespace
	// An unquoted namespace is taken verbatim.
	unquoted := '@[wasm_import_namespace: wasi]\nfn WASM.probe2() int\n\n' +
		'pub fn use_probe2() int {\n\treturn WASM.probe2()\n}\n'
	config2 := frontend_config(unquoted) or { panic(err) }
	assert config2.imports.len == 1, config2.imports.str()
	assert config2.imports[0].namespace == 'wasi', config2.imports[0].namespace
	// The attribute on a function that is not an extern declaration is ignored.
	plain := '@[wasm_import_namespace: "x"]\nfn plain() {}\n'
	config3 := frontend_config(plain) or { panic(err) }
	assert config3.imports.len == 0, config3.imports.str()
	// An import result with no wasm value type is refused with the source type.
	bad_result := '@[wasm_import_namespace: "x"]\nfn WASM.bad() [4]u8\n'
	frontend_config(bad_result) or {
		assert err.msg().contains('result type'), err.msg()
		assert err.msg().contains('[4]u8'), err.msg()
		return
	}
	assert false, 'an import result with no wasm value type must be refused'
}

fn test_module_path_for_file_prefers_the_longest_import() {
	dir := helper_dir('module_path')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	os.write_file(path, 'fn main() {}\n')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	defer {
		a.free_parents()
	}
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	mut metadata := Gen.new(a, &tc, map[string]bool{})
	metadata.import_paths = ['x.y', 'y']
	assert metadata.module_path_for_file('') == ''
	assert metadata.module_path_for_file(os.join_path('root', 'x', 'y', 'main.v')) == 'x.y'
	assert metadata.module_path_for_file(os.join_path('root', 'y', 'main.v')) == 'y'
}
