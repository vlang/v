import os

const vroot = @VMODROOT
const test_file = os.join_path(vroot, 'vlib', 'v', 'tests', 'vls', 'goto_def_test_data.vv')
const mod1_text_file = os.join_path(vroot, 'vlib', 'v', 'tests', 'vls', 'sample_mod1', 'sample.v')
const builtin_string_location = builtin_string_definition()

// Comments above the builtin can move its declaration independently of the test fixture.
fn builtin_string_definition() string {
	path := os.join_path(vroot, 'vlib', 'builtin', 'string.v')
	lines := os.read_lines(path) or { panic(err) }
	prefix := 'pub struct '
	idx := lines.index(prefix + 'string {')
	if idx < 0 {
		panic('missing string declaration in ${path}')
	}
	// VLS reports one-based lines and zero-based columns.
	return '${path}:${idx + 1}:${prefix.len}'
}

struct TestCase {
	name        string
	line        int
	col         int
	expected    string
	description string
}

const test_cases = [
	// test_local_struct() tests
	TestCase{
		name:        'method_call'
		line:        17
		col:         13
		expected:    '${test_file}:10:20'
		description: 'Go to method definition from method call'
	},
	TestCase{
		name:        'struct_init'
		line:        20
		col:         13
		expected:    '${test_file}:6:7'
		description: 'Go to struct definition from StructInit'
	},
	TestCase{
		name:        'struct_init_field_name'
		line:        15
		col:         28
		expected:    '${test_file}:7:1'
		description: 'Go to field definition from field name in struct initialization'
	},
	TestCase{
		name:        'field_access'
		line:        21
		col:         21
		expected:    '${test_file}:7:1'
		description: 'Go to field definition from field access'
	},
	TestCase{
		name:        'variable_reference'
		line:        23
		col:         17
		expected:    '${test_file}:15:6'
		description: 'Go to variable definition from reference'
	},
	TestCase{
		name:        'field_access_via_variable'
		line:        26
		col:         17
		expected:    '${test_file}:7:1'
		description: 'Go to field definition from obj.value'
	},
	TestCase{
		name:        'method_receiver_type'
		line:        10
		col:         8
		expected:    '${test_file}:6:7'
		description: 'Go to struct definition from method receiver type (LocalStruct)'
	},
	TestCase{
		name:        'method_return_type_builtin'
		line:        10
		col:         33
		expected:    builtin_string_location
		description: 'Builtin return type (string) jumps to builtin string definition'
	},
	// test_deep_struct() tests
	TestCase{
		name:        'nested_struct_st'
		line:        49
		col:         22
		expected:    '${test_file}:38:1'
		description: 'Go to nested anonymous struct field definition (deep.st)'
	},
	TestCase{
		name:        'nested_struct_sstt'
		line:        49
		col:         25
		expected:    '${test_file}:39:2'
		description: 'Go to deeply nested anonymous struct field definition (deep.st.sstt)'
	},
	TestCase{
		name:        'nested_struct_l2'
		line:        49
		col:         30
		expected:    '${test_file}:40:3'
		description: 'Go to deeply nested struct field definition (deep.st.sstt.l2)'
	},
	TestCase{
		name:        'embedded_struct_field'
		line:        52
		col:         23
		expected:    '${test_file}:37:1'
		description: 'Go to embedded struct field declaration (deep.LocalStruct)'
	},
	TestCase{
		name:        'embedded_field_to_type'
		line:        37
		col:         2
		expected:    '${test_file}:6:7'
		description: 'Go to struct type definition from embedded field declaration'
	},
	TestCase{
		name:        'deep_2_nested_sstt_in_init'
		line:        58
		col:         21
		expected:    '${test_file}:39:2'
		description: 'Go to field definition from deep.st.sstt in struct init'
	},
	TestCase{
		name:        'deep_2_nested_l1_in_init'
		line:        60
		col:         16
		expected:    '${test_file}:42:2'
		description: 'Go to field definition from deep.st.l1 in struct init'
	},
	// test_local_enum() tests
	TestCase{
		name:        'enum_value_qualified'
		line:        72
		col:         18
		expected:    '${test_file}:66:1'
		description: 'Go to enum value definition (qualified form: LocalEnum.first)'
	},
	TestCase{
		name:        'enum_value_short_form'
		line:        75
		col:         3
		expected:    '${test_file}:67:1'
		description: 'Go to enum value definition (short form: .second in match)'
	},
	// test_local_alias() tests
	TestCase{
		name:        'type_alias_cast'
		line:        83
		col:         13
		expected:    '${test_file}:80:5'
		description: 'Go to type alias definition in cast expression'
	},
	TestCase{
		name:        'type_alias_rhs_type'
		line:        80
		col:         19
		expected:    builtin_string_location
		description: 'Go to builtin type definition from type alias RHS'
	},
	// test_local_sum() tests
	TestCase{
		name:        'sum_type_cast'
		line:        99
		col:         13
		expected:    '${test_file}:86:5'
		description: 'Go to sum type definition in cast expression'
	},
	TestCase{
		name:        'user_sum_type_rhs_type_a'
		line:        96
		col:         18
		expected:    '${test_file}:88:7'
		description: 'Go to TypeA definition from UserSum type RHS'
	},
	TestCase{
		name:        'user_sum_type_rhs_type_b'
		line:        96
		col:         26
		expected:    '${test_file}:92:7'
		description: 'Go to TypeB definition from UserSum type RHS'
	},
	// test_match_enum() tests
	TestCase{
		name:        'match_enum_short_form'
		line:        115
		col:         3
		expected:    '${test_file}:107:1'
		description: 'Go to enum value definition in match expression (short form .completion)'
	},
	TestCase{
		name:        'match_enum_variable'
		line:        114
		col:         22
		expected:    '${test_file}:113:1'
		description: 'Go to variable definition from match expression condition'
	},
	// test_imported_enum() tests
	// The type and value in `s.PublicEnum1.a` each have their own definition.
	TestCase{
		name:        'imported_enum_type'
		line:        129
		col:         20
		expected:    '${mod1_text_file}:23:9'
		description: 'Go to imported enum type definition'
	},
	TestCase{
		name:        'imported_enum_value'
		line:        129
		col:         29
		expected:    '${mod1_text_file}:25:1'
		description: 'Go to imported enum value definition'
	},
	// test_operator_overload() tests
	TestCase{
		name:        'operator_receiver_type'
		line:        137
		col:         8
		expected:    '${test_file}:133:7'
		description: 'Go to struct definition from operator overload receiver type'
	},
	TestCase{
		name:        'operator_param_type'
		line:        137
		col:         22
		expected:    '${test_file}:133:7'
		description: 'Go to struct definition from operator overload parameter type'
	},
	TestCase{
		name:        'operator_return_type'
		line:        137
		col:         33
		expected:    '${test_file}:133:7'
		description: 'Go to struct definition from operator overload return type'
	},
	TestCase{
		name:        'struct_init_field_in_params_left'
		line:        138
		col:         23
		expected:    '${test_file}:137:4'
		description: 'Go to param definition from struct init variable (left fn param)'
	},
	TestCase{
		name:        'struct_init_field_in_params_right'
		line:        138
		col:         31
		expected:    '${test_file}:137:19'
		description: 'Go to param definition from struct init variable (right fn param)'
	},
	TestCase{
		name:        'field_selector_in_struct_init'
		line:        138
		col:         25
		expected:    '${test_file}:134:1'
		description: 'Go to field definition from selector expression in struct init value (a.val)'
	},
	// test_function_params() tests
	TestCase{
		name:        'function_param_type'
		line:        141
		col:         24
		expected:    '${test_file}:133:7'
		description: 'Go to struct definition from function parameter type'
	},
	// test_array_field_types() tests
	TestCase{
		name:        'array_elem_type_in_struct_field'
		line:        150
		col:         10
		expected:    '${test_file}:145:7'
		description: 'Go to element type definition from array type in struct field ([]ArrayElemStruct)'
	},
	TestCase{
		name:        'fixed_array_elem_type_in_struct_field'
		line:        151
		col:         17
		expected:    '${test_file}:145:7'
		description: 'Go to element type definition from fixed array type in struct field ([5]ArrayElemStruct)'
	},
]

fn definition_query(tc TestCase) string {
	return '${test_file}:${tc.line}:gd^${tc.col}'
}

fn request_definitions(queries string, flags ...string) os.Result {
	mut args := [@VEXE, ...flags, '-w', '-check', '-json-errors', '-nocolor', '-vls-mode', '-line-info',
		queries, test_file]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			args.insert(1, '-glibc')
		}
	}
	return os.exec(args)
}

fn test_goto_definition_single_query() {
	tc := test_cases[0]
	// Only the batched queries need the definition of builtin string.
	result := request_definitions(definition_query(tc), '-no-builtin')
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == tc.expected
}

fn test_goto_definition() {
	result := request_definitions(test_cases.map(definition_query(it)).join('\t'))
	assert result.exit_code == 0, result.output
	answers := result.output.split_into_lines()
	assert answers.len == test_cases.len, result.output
	for i, tc in test_cases {
		assert answers[i] == '${i}\t${tc.expected}', '${tc.name} at ${tc.line}:${tc.col}: ${tc.description}'
	}
}
