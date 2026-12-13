import os
import v.cmdexec

const vls_dir = os.join_path(@VMODROOT, 'vlib', 'v', 'tests', 'vls')
const main_file = os.join_path(vls_dir, 'multifile_gotodef', 'main.v')
// VLS response paths use slash separators on every platform.
const types_expected = 'multifile_gotodef/types.v'

struct TestCase {
	name        string
	line        int
	col         int
	expected    string
	description string
}

const multifile_cases = [
	TestCase{
		name:        'struct_name_cross_file'
		line:        4
		col:         12
		expected:    types_expected + ':3:11'
		description: 'Go to struct definition in another file (MyStruct in types.v)'
	},
	TestCase{
		name:        'method_call_cross_file'
		line:        8
		col:         18
		expected:    types_expected + ':14:21'
		description: 'Go to method definition in another file (get_value in types.v)'
	},
	TestCase{
		name:        'struct_field_cross_file'
		line:        11
		col:         22
		expected:    types_expected + ':4:1'
		description: 'Go to struct field definition in another file (value in types.v)'
	},
	TestCase{
		name:        'enum_value_cross_file'
		line:        14
		col:         15
		expected:    types_expected + ':9:1'
		description: 'Go to enum value definition in another file (first in types.v)'
	},
	TestCase{
		name:        'enum_short_form_cross_file'
		line:        18
		col:         4
		expected:    types_expected + ':10:1'
		description: 'Go to enum value definition from short form in match (.second in types.v)'
	},
]

fn test_multifile_goto_definition() {
	queries := multifile_cases.map('${main_file}:${it.line}:gd^${it.col}').join('\t')
	// Resolve the VLS response paths relative to the fixture directory.
	mut args := ['-w', '-no-builtin', '-check', '-json-errors', '-nocolor', '-vls-mode', '-line-info',
		queries, 'multifile_gotodef']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			args.insert(0, '-glibc')
		}
	}
	result := cmdexec.run_in_merged(@VEXE, args, vls_dir)
	assert result.exit_code == 0, result.output
	answers := result.output.split_into_lines()
	assert answers.len == multifile_cases.len, result.output
	for i, tc in multifile_cases {
		assert answers[i] == '${i}\t${tc.expected}', '${tc.name} at ${tc.line}:${tc.col}: ${tc.description}'
	}
}
