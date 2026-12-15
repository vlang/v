module main

import os
import time
import v.cmdexec

const linux_array_codegen_root = os.join_path(os.vtmp_dir(),
	'linux_array_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(linux_array_codegen_root) or {}
}

// MSVC cannot generate the Linux C requested by these probes.
fn linux_array_codegen_environment(vflags string) map[string]string {
	if vflags.contains('msvc') {
		return {
			'VFLAGS': ''
		}
	}
	return map[string]string{}
}

fn linux_array_codegen() !string {
	root := linux_array_codegen_root
	output := os.join_path(root, 'output.c')
	if os.is_file(output) {
		return os.read_file(output)!
	}
	input := os.join_path(root, 'sources')
	os.mkdir_all(input)!
	sources := {
		'direct_store':        "@[direct_array_access]
fn direct_store(mut a []u64, n int) {
	for i in 0 .. n {
		a[i] = u64(i)
	}
}

@[direct_array_access]
fn direct_add(mut a []u64, n int) {
	for i in 0 .. n {
		a[i] += 1
	}
}

@[direct_array_access]
fn direct_bits(mut a []u64) {
	a[0] &= 3
	a[1] /= 2
}

@[direct_array_access]
fn direct_pow(mut a []u32) {
	a[0] **= 3
}

@[direct_array_access]
fn direct_shift(mut a []u32) {
	a[0] <<= 4
}

@[direct_array_access]
fn direct_i128(mut a []u128) {
	a[0] += u128(1)
}

@[direct_array_access]
fn direct_str(mut a []string) {
	a[0] += 'x'
}

@[direct_array_access]
fn direct_fixed_elem(mut a [][2]int) {
	a[0] = [3, 4]!
}

@[direct_array_access]
fn arr_of(a []u32) []u32 {
	return a
}

@[direct_array_access]
fn direct_pow_from_call(mut a []u32) {
	arr_of(a)[0] **= 2
}

fn checked_store(mut a []u64, n int) {
	for i in 0 .. n {
		a[i] = u64(i)
	}
}

fn checked_add(mut a []u64, n int) {
	for i in 0 .. n {
		a[i] += 1
	}
}

fn main() {
	mut a := []u64{len: 2}
	direct_store(mut a, 2)
	direct_add(mut a, 2)
	direct_bits(mut a)
	direct_i128(mut []u128{len: 1})
	mut p := []u32{len: 1}
	direct_pow(mut p)
	direct_shift(mut p)
	direct_pow_from_call(mut p)
	direct_str(mut []string{len: 1})
	direct_fixed_elem(mut [][2]int{len: 1})
	checked_store(mut a, 2)
	checked_add(mut a, 2)
}
"
		'fixed_array_pointer': 'struct Coordinator {
mut:
	closed bool
	reasons [9]int
}
fn (mut coordinator Coordinator) is_closed() bool {
	return coordinator.closed
}
struct Dispatch {
	coordinator &Coordinator
	generation u64
}
fn (dispatch Dispatch) valid() bool {
	return !dispatch.coordinator.is_closed()
}
fn main() {
	coordinator := &Coordinator{}
	dispatch := Dispatch{coordinator: coordinator}
	assert dispatch.valid()
}
'
		'map_equality':        'fn compare_maps(left map[string]f64, right map[string]f64) bool {
	return left == right
}
fn first_key(values map[string]int) string {
	for map_eq_key_0, _ in values { return map_eq_key_0 }
	return ""
}
struct Entry {
	value int
}
fn (left Entry) == (right Entry) bool {
	return left.value == right.value
}
fn compare_entries(left map[string][]Entry, right map[string][]Entry) bool {
	return left == right
}
fn main() {
	assert compare_maps({"one": f64(1)}, {"one": f64(1)})
	assert first_key({"one": 1}) == "one"
	assert compare_entries({"one": [Entry{1}]}, {"one": [Entry{1}]})
}
'
		'nested_map':          'fn append_rows() int {
	mut rows := map[string]map[string][][]int{}
	rows["a"]["b"] << [5, 6]
	mut words := map[string]map[string][][]string{}
	words["a"]["b"] << ["x", "y"]
	mut deep := map[string]map[string]map[string][][]int{}
	deep["a"]["b"]["c"] << [7, 8]
	return rows["a"]["b"].len + words["a"]["b"].len + deep["a"]["b"]["c"].len
}

fn append_spread() int {
	mut values := map[string]map[string][]int{}
	values["a"]["b"] << [1, 2]
	return values["a"]["b"].len
}

fn main() {
	assert append_rows() == 3
	assert append_spread() == 2
}
'
	}
	mut calls := []string{cap: sources.len}
	for name, source in sources {
		entry := 'probe_${name}'
		assert source.contains('fn main() {'), name
		os.write_file(os.join_path(input, '${name}.v'), source.replace_once('fn main() {',
			'fn ${entry}() {'))!
		calls << '\t${entry}()'
	}
	os.write_file(os.join_path(input, 'main.v'), 'fn main() {\n${calls.join('\n')}\n}\n')!
	// V1-hosted unit tests get a shared V3 compiler from their runner.
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	compiler := if shared_v3 != '' { shared_v3 } else { @VEXE }
	environment := linux_array_codegen_environment(os.getenv('VFLAGS'))
	compiled := cmdexec.run_in_merged_with_env(compiler, ['-gc', 'none', '-os', 'linux', '-arch',
		'amd64', '-o', output, input], '', environment)
	if compiled.exit_code != 0 {
		os.rm(output) or {}
	}
	assert compiled.exit_code == 0, compiled.output
	return os.read_file(output)!
}

// Exercise the inherited MSVC override even on jobs using another compiler.
fn test_linux_array_codegen_clears_inherited_msvc_flags() {
	for vflags in ['-cc msvc', '-g -cc msvc'] {
		environment := linux_array_codegen_environment(vflags)
		assert 'VFLAGS' in environment
		assert environment['VFLAGS'] == ''
	}
	for vflags in ['', '-cc gcc', '-cc clang', '-cc tcc'] {
		assert linux_array_codegen_environment(vflags).len == 0
	}
}

// An element store in a function marked @[direct_array_access] has to go through
// the array data pointer, the same way an element load does. When it did not, a
// hot loop that writes array elements compiled to an array__set() call per
// element while the reads next to it were inlined, which cost 2x to 11x on
// write-heavy loops. The load below the store is direct in both functions, so
// only the store is different.
fn test_direct_array_access_makes_element_stores_direct() {
	generated := linux_array_codegen()!

	direct_store := direct_store_body(generated, 'direct_store')
	assert direct_store.contains('(*((u64*)((__v3_internal_symbol_array_store_base_0)->data) + (__v3_internal_symbol_array_store_index_0))) = '), direct_store
	assert !direct_store.contains('array__set'), direct_store
	assert !direct_store.contains('__v3_internal_symbol_scalar_store('), direct_store

	direct_add := direct_store_body(generated, 'direct_add')
	assert direct_add.contains('__v3_internal_symbol_array_store_value_0 += '), direct_add
	assert direct_add.contains('(*((u64*)((__v3_internal_symbol_array_store_base_0)->data) + (__v3_internal_symbol_array_store_index_0))) = __v3_internal_symbol_array_store_value_0;'), direct_add
	assert !direct_add.contains('array__set'), direct_add

	direct_bits := direct_store_body(generated, 'direct_bits')
	assert direct_bits.contains('&= (3)'), direct_bits
	assert direct_bits.contains('/= (2)'), direct_bits
	assert !direct_bits.contains('array__set'), direct_bits

	// `**` and a 128-bit element have no C compound operator at all, so the
	// store has to compute the value the way the bounds-checked store does and
	// assign it, or the generated C does not compile.
	assert !generated.contains('**='), 'power assign emitted as **= '

	direct_pow := direct_store_body(generated, 'direct_pow')
	assert direct_pow.contains('__v_pow_u64'), direct_pow
	assert !direct_pow.contains('array__set'), direct_pow

	direct_shift := direct_store_body(generated, 'direct_shift')
	assert direct_shift.contains('<<'), direct_shift
	assert !direct_shift.contains('array__set'), direct_shift

	direct_i128 := direct_store_body(generated, 'direct_i128')
	assert direct_i128.contains('__v_u128_add'), direct_i128
	assert !direct_i128.contains('array__set'), direct_i128

	// `**` reads the element through the lvalue before writing it, so the base
	// and the index are hoisted into temporaries: a call in either place has to
	// run once, not once per mention of the lvalue.
	direct_pow_from_call := direct_store_body(generated, 'direct_pow_from_call')
	assert direct_pow_from_call.contains('Array* __v3_internal_symbol_array_store_base_0 = &arr_of(*a); int __v3_internal_symbol_array_store_index_0 = 0;'), direct_pow_from_call
	assert direct_pow_from_call.split('arr_of(*a)').len == 2, direct_pow_from_call

	// An element type that needs its own lowering keeps the bounds-checked store,
	// which is where that lowering is applied to the value handed to array__set().
	direct_str := direct_store_body(generated, 'direct_str')
	assert direct_str.contains('array__set'), direct_str

	direct_fixed_elem := direct_store_body(generated, 'direct_fixed_elem')
	assert direct_fixed_elem.contains('array__set'), direct_fixed_elem

	// Without the attribute the store keeps its bounds check, which is what makes
	// the two functions a pair rather than one behaviour tested twice.
	checked_store := direct_store_body(generated, 'checked_store')
	assert checked_store.contains('__v3_internal_symbol_scalar_store(u64,'), checked_store
	helper_declaration := '#define __v3_internal_symbol_scalar_store('
	assert generated.contains(helper_declaration)
	checked_helper := generated.all_after(helper_declaration).all_before('\n')
	assert checked_helper.contains('>= 0 && '), checked_helper
	assert checked_helper.contains(' < __v3_internal_symbol_scalar_store_base_##N->len)'), checked_helper
	assert checked_helper.contains('else { array__set('), checked_helper

	checked_add := direct_store_body(generated, 'checked_add')
	assert checked_add.contains('array__set('), checked_add
}

// direct_store_body returns one generated function body, so the assertions read
// as the store under test instead of repeating the C signature of each one. The
// last occurrence is the definition: the generated C declares every function
// before any of them is defined.
fn direct_store_body(generated string, name string) string {
	return generated.all_after_last('void ${name}(').all_after('{').all_before('\n}').trim_space()
}

fn test_fixed_array_pointer_field_does_not_heap_promote_value_receiver() {
	generated := linux_array_codegen()!
	body := generated.all_after_last('bool Dispatch__valid(').all_after('{').all_before('\n}')
	assert body.contains('Coordinator__is_closed'), body
	assert !body.contains('memdup'), body
	assert !body.contains('__fixed_array_value_param_'), body
}

fn test_map_equality_borrows_keys_but_authored_iteration_keeps_clones() {
	generated := linux_array_codegen()!
	equality := generated.all_after_last('bool compare_maps(').all_after('{').all_before('\n}')
	assert equality.contains('map__exists'), equality
	assert !equality.contains('string__clone'), equality
	iteration := generated.all_after_last('string first_key(').all_after('{').all_before('\n}')
	assert iteration.contains('string__clone(map_eq_key_0)'), iteration
	custom := generated.all_after_last('bool compare_entries(').all_after('{').all_before('\n}')
	assert custom.contains('string__clone'), custom
}

fn nested_map_append_body(code string, name string) string {
	return code.all_after(' ${name}(void) {\n').all_before('\n}')
}

fn staged_append_rhs_names(body string) []string {
	mut names := []string{}
	prefix := '__map_append_rhs_'
	mut rest := body
	for rest.contains(prefix) {
		rest = rest.all_after(prefix)
		mut digits := 0
		for digits < rest.len && rest[digits].is_digit() {
			digits++
		}
		name := prefix + rest[..digits]
		if digits > 0 && name !in names {
			names << name
		}
	}
	return names
}

// A nested map append stages its RHS in a temporary before it reads the inner map.
// When the destination elements are arrays, `<< [5, 6]` pushes that temporary as one
// element, which shares its buffer. Releasing the temporary after the push left the
// element dangling (AddressSanitizer: heap-use-after-free with `-gc none`). Only an
// element push that cloned the temporary, or a bulk append that copied its elements,
// may release it.
fn test_nested_map_append_keeps_staged_rhs_pushed_as_one_element() {
	code := linux_array_codegen()!
	rows := nested_map_append_body(code, 'append_rows').replace_each(['\t', '', ' ', '', '\n',
		''])
	names := staged_append_rhs_names(rows)
	assert names.len == 3, rows
	assert rows.count('array_push(') >= 3, rows
	for name in names {
		// `-autofree` clones the pushed element, which makes releasing the temporary valid.
		pushed_as_is := rows.contains('=${name};')
		released := rows.contains('array__free(&(${name}))')
			|| rows.contains('array__free(&${name})')
		assert !(pushed_as_is && released), '${name}: ${rows}'
	}
	spread := nested_map_append_body(code, 'append_spread').replace_each(['\t', '', ' ', '', '\n',
		''])
	spread_names := staged_append_rhs_names(spread)
	assert spread_names.len == 1, spread
	assert spread.contains('array__push_many('), spread
	assert spread.contains('array__free(&${spread_names[0]})'), spread
}
