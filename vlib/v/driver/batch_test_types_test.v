module driver

import os
import v.pref

fn test_batch_test_declarations_are_top_level_types_functions_and_globals() {
	source := 'module main\n\npub struct Foo {\n\ta int\n}\n\nenum Color {\n\tred\n}\n\ntype Id = int\n\ninterface Shape {}\n\nunion Bits {\n\tx int\n}\n\nstruct C.FILE {}\n\n@[inline]\nfn helper() {}\n\nfn (f Foo) method() {}\n\nfn C.puts(&char) int\n\n__global count int\n\n__global (\n\tfirst int\n\tsecond = 2\n)\n\nconst limit = 3\n\nconst (\n\tfirst_value = max(1, 2)\n\tsecond_value = [\n\t\t3,\n\t]\n)\n\nconst program = "\nfn compiled() {}\n"\n'
	assert batch_test_declarations(source, pref.new_preferences()) == ['Foo', 'Color', 'Id', 'Shape',
		'Bits', 'helper', 'count', 'first', 'second', 'limit', 'first_value', 'second_value', 'program']
}

fn test_batch_test_renamed_source_renames_the_code_only() {
	source := "import os\nimport math.vec as v2\n\n// Foo in a comment\nstruct Foo {\n\tFoo2\n}\n\nfn (f Foo) name() string {\n\treturn 'Foo \${Foo{}}'\n}\n\nfn test_a() {\n\to := Owner{\n\t\tFoo: Foo{}\n\t}\n\t_ = o.Foo\n\t_ = os.Foo\n\t_ = v2.Foo\n\t_ = C.Foo\n\t_ = []Foo{}\n}\n"
	// Built at run time: a batch build prints the literal `FooVbatch2` as `Foo`.
	renamed_foo := 'Foo' + batch_type_suffix + '2'
	renames := {
		'Foo': renamed_foo
	}
	renamed := batch_test_renamed_source(source, renames, pref.new_preferences())
	assert renamed == "import os\nimport math.vec as v2\n\n// Foo in a comment\nstruct ${renamed_foo} {\n\tFoo2\n}\n\nfn (f ${renamed_foo}) name() string {\n\treturn 'Foo \${${renamed_foo}{}}'\n}\n\nfn test_a() {\n\to := Owner{\n\t\t${renamed_foo}: ${renamed_foo}{}\n\t}\n\t_ = o.${renamed_foo}\n\t_ = os.Foo\n\t_ = v2.Foo\n\t_ = C.Foo\n\t_ = []${renamed_foo}{}\n}\n"
	assert batch_test_renamed_source('fn test_b() {}\n', renames, pref.new_preferences()) == 'fn test_b() {}\n'
}

fn test_batch_test_renamed_source_keeps_fields_methods_and_defines() {
	// `RENAMED` marks the names to rename; the other `helper`s name fields, methods and
	// defines. Built at run time: a batch build prints the literal `vbatch2_helper` as `helper`.
	template := "struct Box {\n\thelper int = RENAMED()\n}\n\ninterface Runner {\n\thelper() int\n}\n\nfn (b Box) helper() int {\n\treturn b.helper\n}\n\nfn RENAMED() int {\n\treturn 2\n}\n\nfn test_a() {\n\tb := Box{\n\t\thelper: RENAMED()\n\t}\n\t\$if helper ? {\n\t\tRENAMED()\n\t}\n\t\$if T is \$struct {\n\t\tRENAMED()\n\t}\n\t_ = '\${RENAMED()} helper'\n\tf := RENAMED\n}\n"
	renamed := batch_value_prefix + '2_helper'
	renames := {
		'helper': renamed
	}
	source := template.replace('RENAMED', 'helper')
	assert batch_test_renamed_source(source, renames, pref.new_preferences()) == template.replace('RENAMED',
		renamed)
}

fn test_only_distinct_test_files_of_one_directory_share_a_compilation() ! {
	root := os.join_path(os.vtmp_dir(), 'v_test_batch_input_selection_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	other := os.join_path(root, 'other')
	os.mkdir_all(other)!
	first := os.join_path(root, 'first_test.v')
	second := os.join_path(root, 'second_test.v')
	elsewhere := os.join_path(other, 'third_test.v')
	plain := os.join_path(root, 'util.v')
	for path in [first, second, elsewhere, plain] {
		os.write_file(path, 'module util\n')!
	}
	assert v_test_batch_input_allowed(first, [], second)
	assert !v_test_batch_input_allowed(first, [second], second)
	assert !v_test_batch_input_allowed(first, [], first)
	assert !v_test_batch_input_allowed(first, [], elsewhere)
	assert !v_test_batch_input_allowed(first, [], plain)
	assert !v_test_batch_input_allowed(plain, [], first)
	assert !v_test_batch_input_allowed(first, [], os.join_path(root, 'missing_test.v'))
}

fn test_batch_test_renamed_source_distinguishes_option_unwrap_from_flags() {
	template := 'struct Container { helper ?int }

@[if helper?]
fn RENAMED() ?int {
	return 1
}

fn test_options() {
	$if (helper ? || helper?) {
		RENAMED := ?int(1)
		assert RENAMED? == 1
	}
}
'
	renamed := batch_value_prefix + '2_helper'
	renames := {
		'helper': renamed
	}
	source := template.replace('RENAMED', 'helper')
	assert batch_test_renamed_source(source, renames, pref.new_preferences()) == template.replace('RENAMED',
		renamed)
}
