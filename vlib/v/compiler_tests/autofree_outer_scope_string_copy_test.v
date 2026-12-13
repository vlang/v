import os
import v.tempname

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
