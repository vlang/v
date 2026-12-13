import os
import v.tempname

const autofree_array_pop_source = 'import strings

struct Item {
	name string
}

fn pop_string() {
	mut values := []string{}
	values << 3.str()
	value := values.pop()
	assert value == "3"
	assert values.len == 0
}

fn pop_left_string() {
	mut values := ["first".clone(), "second".clone()]
	value := values.pop_left()
	assert value == "first"
	assert values.len == 1
	assert values[0] == "second"
}

fn pop_struct() {
	mut values := [Item{"payload".clone()}]
	value := values.pop()
	assert value.name == "payload"
}

fn pop_named_string() {
	source := "named".clone()
	{
		mut values := [source]
		value := values.pop()
		assert value == "named"
	}
	assert source == "named"
}

fn return_popped() string {
	mut values := ["returned".clone()]
	return values.pop()
}

fn call_return_popped() {
	value := return_popped()
	assert value == "returned"
}

fn consume(value string) int {
	return value.len
}

fn pop_temporary() {
	mut values := ["value".clone()]
	assert consume(values.pop()) == 5
	assert values.len == 0
}

fn pop_into_builder() {
	mut values := ["value".clone()]
	mut builder := strings.new_builder(16)
	builder.write_string(values.pop())
	assert builder.len == 5
	assert values.len == 0
	// The builder is no longer used and owns its backing storage.
	unsafe { builder.free() }
}

fn main() {
	eprintln("BEGIN temporary")
	pop_temporary()
	eprintln("END temporary")
	eprintln("BEGIN builder")
	pop_into_builder()
	eprintln("END builder")
	eprintln("BEGIN pop")
	pop_string()
	eprintln("END pop")
	eprintln("BEGIN left")
	pop_left_string()
	eprintln("END left")
	eprintln("BEGIN struct")
	pop_struct()
	eprintln("END struct")
	eprintln("BEGIN named")
	pop_named_string()
	eprintln("END named")
	eprintln("BEGIN return")
	call_return_popped()
	eprintln("END return")
}
'

fn test_autofree_array_pop_transfers_the_removed_element() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_pop_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_pop_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		result := os.exec([@VEXE, '-b', 'c', '-nocache', '-autofree', '-gc', 'none', '-d', 'trace_free',
			'-no-retry-compilation', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		for region, expected in {
			'temporary': 2
			'builder':   3
			'pop':       2
			'left':      3
			'struct':    2
			'named':     3
			'return':    2
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}

const autofree_fixed_array_slice_source = '
import encoding.binary

fn full_slice() []u8 {
	mut b := [4]u8{}
	b[0] = 1
	return b[..]
}

fn offset_slice() []int {
	values := [10, 20, 30, 40]!
	return values[1..3]
}

fn gated_slice() []int {
	values := [10, 20, 30, 40]!
	return values#[-2..]
}

fn empty_slice() []int {
	values := [10, 20]!
	return values[1..1]
}

fn pointer_slice(values &[4]u8) []u8 {
	return values[1..3]
}

fn words_slice(text string) []string {
	values := [text.clone(), text.clone()]!
	result := values[1..]
	assert values[0] == text
	assert values[1] == text
	return result
}

fn make_words() [2]string {
	return ["first".clone(), "second".clone()]!
}

fn temporary_slice() []string {
	return make_words()[1..]
}

fn use_full_slice() {
	value := full_slice()
	assert value.len == 4
	assert value[0] == 1
}

fn use_binary_slice() {
	value := binary.big_endian_get_u32(0x01020304)
	assert value.len == 4
	assert value[0] == 1
	assert value[1] == 2
	assert value[2] == 3
	assert value[3] == 4
}

fn use_offset_slices() {
	value := offset_slice()
	assert value.len == 2
	assert value[0] == 20
	assert value[1] == 30
	gated := gated_slice()
	assert gated.len == 2
	assert gated[0] == 30
	assert gated[1] == 40
	empty := empty_slice()
	assert empty.len == 0
}

fn use_pointer_slice() {
	mut values := [u8(1), 2, 3, 4]!
	value := pointer_slice(&values)
	values[1] = 99
	assert value.len == 2
	assert value[0] == 2
	assert value[1] == 3
}

fn use_words_slice() {
	words := words_slice("word")
	assert words.len == 1
	assert words[0] == "word"
}

fn use_temporary_slice() {
	words := temporary_slice()
	assert words.len == 1
	assert words[0] == "second"
}

fn main() {
	eprintln("BEGIN full")
	use_full_slice()
	eprintln("END full")
	eprintln("BEGIN binary")
	use_binary_slice()
	eprintln("END binary")
	eprintln("BEGIN offset")
	use_offset_slices()
	eprintln("END offset")
	eprintln("BEGIN pointer")
	use_pointer_slice()
	eprintln("END pointer")
	eprintln("BEGIN words")
	use_words_slice()
	eprintln("END words")
	eprintln("BEGIN temporary")
	use_temporary_slice()
	eprintln("END temporary")
}
'

fn test_autofree_fixed_array_slice_transfers_owned_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fixed_array_slice_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fixed_array_slice_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'full':      1
			'binary':    1
			'offset':    2
			'pointer':   1
			'words':     4
			'temporary': 4
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			if region != 'pointer' {
				// There must be no abandoned heap copy before the final slice clone.
				assert trace.count(' total ') == expected, '${mode} ${region}: ${out.output}'
			}
		}
	}
}

// Each nested-scope owner of an outer string gets its own copy, so the source stays readable.
const autofree_outer_scope_string_copy_source = "struct Item {
	name string
}

fn plain_in_block() {
	source := 'plain'.clone()
	{
		alias_value := source
		assert alias_value == 'plain'
	}
	assert source == 'plain'
}

fn array_in_block() {
	source := 'array'.clone()
	{
		values := [source]
		assert values[0] == 'array'
	}
	assert source == 'array'
}

fn struct_in_block() {
	source := 'struct'.clone()
	{
		item := Item{
			name: source
		}
		assert item.name == 'struct'
	}
	assert source == 'struct'
}

fn plain_in_loop() {
	source := 'loop'.clone()
	for _ in 0 .. 2 {
		alias_value := source
		assert alias_value == 'loop'
	}
	assert source == 'loop'
}

fn same_scope_alias() {
	source := 'alias'.clone()
	alias_value := source
	assert alias_value == 'alias'
	assert source == 'alias'
}

fn main() {
	eprintln('BEGIN plain')
	plain_in_block()
	eprintln('END plain')
	eprintln('BEGIN array')
	array_in_block()
	eprintln('END array')
	eprintln('BEGIN struct')
	struct_in_block()
	eprintln('END struct')
	eprintln('BEGIN loop')
	plain_in_loop()
	eprintln('END loop')
	eprintln('BEGIN alias')
	same_scope_alias()
	eprintln('END alias')
}
"

fn test_autofree_copies_outer_strings_into_nested_scope_owners() {
	root := os.join_path(os.vtmp_dir(), 'autofree_outer_scope_string_copy_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_outer_scope_string_copy_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		result := os.exec([@VEXE, '-b', 'c', '-nocache', '-autofree', '-gc', 'none', '-d', 'trace_free',
			'-no-retry-compilation', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		// Nested copies are released with their scope; the source is released once.
		for region, expected in {
			'plain':  2
			'array':  3
			'struct': 2
			'loop':   3
			'alias':  1
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}

// A local from a builtin number `.str()` owns its text, and `string.bytes()` returns a copy,
// so returning `local.bytes()` releases the local and the caller owns the returned array.
// A `__global` or a `static` local that receives such a string keeps it past the function.
const autofree_string_bytes_return_source = "struct Holder {
	name string
}

__global g_text string

fn id(i int) []u8 {
	number := i.str()
	return number.bytes()
}

fn local_bytes(i int) int {
	number := i.str()
	bytes := number.bytes()
	return bytes.len
}

fn stored(i int) Holder {
	number := i.str()
	return Holder{
		name: number
	}
}

fn set_direct(i int) {
	g_text = i.str()
}

fn set_from_local(i int) {
	text := i.str()
	g_text = text
}

fn set_repeat(i int) {
	g_text = 'x'.repeat(i)
}

@[unsafe]
fn remember(i int) int {
	mut static last := ''
	n := last.len
	last = i.str()
	return n
}

fn use_globals() {
	for i in 0 .. 3 {
		set_direct(i + 10)
		assert g_text == (i + 10).str()
		set_from_local(i + 20)
		assert g_text == (i + 20).str()
		set_repeat(i + 1)
		assert g_text.len == i + 1
	}
}

fn use_static() {
	for i in 0 .. 3 {
		n := unsafe { remember(i + 100) }
		assert n == if i == 0 { 0 } else { 3 }
	}
}

fn use_id() {
	for i in 0 .. 3 {
		b := id(i + 10)
		assert b == [u8(`1`), u8(`0`) + u8(i)]
	}
}

fn use_stored() {
	h := stored(56)
	assert h.name == '56'
}

fn main() {
	eprintln('BEGIN id')
	use_id()
	eprintln('END id')
	eprintln('BEGIN local')
	assert local_bytes(789) == 3
	eprintln('END local')
	eprintln('BEGIN stored')
	use_stored()
	eprintln('END stored')
	eprintln('BEGIN global')
	use_globals()
	eprintln('END global')
	assert g_text == 'xxx'
	eprintln('BEGIN static')
	use_static()
	eprintln('END static')
}
"

fn test_autofree_releases_a_string_whose_bytes_are_returned() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_bytes_return_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_bytes_return_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		result := os.exec([@VEXE, '-b', 'c', '-nocache', '-enable-globals', '-autofree', '-gc',
			'none', '-d', 'trace_free', '-no-retry-compilation', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		assert !result.output.contains('double string.free'), '${mode}: ${result.output}'
		for region, expected in {
			// The string and the returned array, in each of the three iterations.
			'id':     6
			'local':  2
			// The string moves into the returned struct, which frees it once.
			'stored': 1
			// Each assignment to the global frees only the value it replaces: 9 stores, 8 frees.
			'global': 8
			// The static local is replaced twice after its literal initializer.
			'static': 2
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}
