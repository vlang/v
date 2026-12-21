module main

import os
import time

const inner_block_address_source = "@[noinline]
fn inner_block_addresses() i64 {
	mut values := &[0]
	mut fixed := &[0, 0, 0]!
	mut table := &map[string]int{}
	{
		mut inner_values := [1, 2]
		mut inner_table := {
			'a': 1
		}
		values = &inner_values
		fixed = &[1, 2, 3]!
		table = &inner_table
		inner_values << 3
		inner_table['b'] = 2
	}
	mut escaped := &[5, 6, 7]
	{
		// #32683: an outer pointer keeps the address of a block-local array descriptor.
		mut local_array := [1, 2, 3]
		escaped = &local_array
	}
	return values.len + (*fixed)[2] + table.len + escaped.len
}

@[noinline]
fn store_cloned_modes(mut saved map[string][]u8, key string) {
	if key.len > 0 {
		existing := saved[key] or { []u8{} }
		mut modes := existing.clone()
		modes << `w`
		saved[key] = modes
	}
}

fn main() {
	assert inner_block_addresses() == 11
	mut saved := map[string][]u8{}
	store_cloned_modes(mut saved, 'k')
	assert saved['k'] == [u8(`w`)]
}
"

const plain_codegen_root = os.join_path(os.vtmp_dir(),
	'plain_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(plain_codegen_root) or {}
}

fn plain_codegen() !string {
	root := plain_codegen_root
	output := os.join_path(root, 'output.c')
	if os.is_file(output) {
		return os.read_file(output)!
	}
	sources := os.join_path(root, 'sources')
	os.mkdir_all(sources)!
	for name, probe in {
		'addresses': inner_block_address_source
		'unions':    'interface Any {}
struct Item { value int }
union Bad { f f64; a Any }
union BadBits { f f64; bad Bad }
fn make_value(number f64) Bad {
 bits := BadBits{f: number}
 return unsafe { bits.bad }
}
fn make_heap(number f64) &Bad { return &Bad{f: number} }
fn main() {
 println(make_value(2.0))
 println(make_heap(3.0))
 println(Bad{a: Item{value: 42}})
}
'
		'sums':      'struct Pair { x int
 y int }
type Value = int | Pair
@[noinline]
fn pack(x int) Value { return Pair{x, x + 1} }
fn main() { println(pack(3)) }'
	} {
		os.write_file(os.join_path(sources, '${name}.v'), probe.replace_once('fn main() {',
			'fn check_${name}() {'))!
	}
	os.write_file(os.join_path(sources, 'main.v'), 'fn main() {
	check_addresses()
	check_unions()
	check_sums()
}
')!
	result := os.exec([@VEXE, '-o', output, sources])
	if result.exit_code != 0 {
		os.rm(output) or {}
		return error(result.output)
	}
	return os.read_file(output)!
}

fn generated_fn_body(generated string, name string) string {
	mut body := generated
	for {
		body = body.all_after(' ${name}(')
		if body.all_before('\n').ends_with(') {') || body.len == 0 {
			break
		}
	}
	return body.all_after('{\n').all_before('\n}')
}

// An outer variable that keeps the address of a block's local, or of a `&[...]!`
// literal evaluated in the block, must not point to storage that ends with the block
// (AddressSanitizer: stack-use-after-scope in ref_array_init_test.v). A dynamic array
// or a map local holds its header, which `&local` addresses, so it moves to the heap
// like other locals do. A `.clone()` result does not keep its receiver's address.
fn test_inner_block_addresses_kept_by_outer_variables_use_heap_storage() {
	generated := plain_codegen()!
	body := generated_fn_body(generated, 'inner_block_addresses')
	assert body.contains('Array* inner_values = (Array*)(memdup('), body
	assert body.contains('map* inner_table = (map*)(memdup('), body
	assert body.contains('values = inner_values;'), body
	assert body.contains('table = inner_table;'), body
	assert body.contains('Array* local_array = (Array*)(memdup('), body
	assert body.contains('escaped = local_array;'), body
	assert body.count('memdup(&__heap_value_') == 2, body
	assert !body.contains(' = &__addr_'), body
	modes_body := generated_fn_body(generated, 'store_cloned_modes')
	assert modes_body.contains('Array existing = '), modes_body
	assert modes_body.contains('Array modes = '), modes_body
}

fn test_interface_bearing_union_construction_clears_all_storage() {
	source := plain_codegen()!
	for function in ['make_value(double number) {', 'make_heap(double number) {'] {
		body := source.all_after(function).all_before('\n}')
		assert body.contains('memset('), body
		assert body.contains(', 0, sizeof('), body
		assert body.index('memset(') or { -1 } < body.index('.f = number') or { -1 }, body
	}
}

fn test_sumtype_generated_construction_has_no_payload_allocation() {
	generated := plain_codegen()!
	body := generated_fn_body(generated, 'pack')
	assert body.contains('.typ = ')
	assert body.contains('.Pair = ')
	assert !body.contains('memdup')
	assert !body.contains('malloc')
	assert !body.contains('memcpy')
	assert !generated.contains('_pointer_variant_is_owned')
}
