module verify

import os

fn test_project_script_entry_is_reported_without_discarding_supported_helpers() ! {
	program := generate_partial('script.v', 'fn helper() { assert true }\nassert false\nvalue := 1\nprintln(value)', 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
	assert program.obligations[0].function_name == 'helper'
	assert program.skipped.len == 1
	assert program.skipped[0].function_name == '<top-level>'
	assert program.skipped[0].file == 'script.v'
	assert program.skipped[0].line == 2
	only_script := generate_partial('only_script.v', 'assert false', 64)!
	assert only_script.functions == 0
	assert only_script.obligations.len == 0
	assert only_script.skipped.len == 1
}

fn test_project_conditional_script_execution_is_reported_without_selecting_a_branch() ! {
	source := r'fn helper() { assert true }
	$if linux { assert false } $else { println("other platform") }'
	program := generate_partial('conditional_script.v', source, 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
	assert program.skipped.len == 1
	assert program.skipped[0].function_name == '<top-level>'
}

fn test_project_declarations_and_metadata_are_not_script_execution() ! {
	source := r'module main
	// Declarations and their nested fields are not a script body.
	struct Box { value int }
	enum Color { red }
	interface Named { name() string }
	type Count = int
	const unit = 1
	$if linux { const platform_value = 1 } $else { const platform_value = 2 }
	$compile_notice("verification fixture")
	fn helper() { assert true }'
	program := generate_partial('declarations.v', source, 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
	assert program.skipped.len == 0, program.skipped.str()
}

fn test_project_user_calls_cannot_impersonate_compile_time_diagnostic_metadata() ! {
	for name in ['__v_compile_warn', '__v_compile_notice'] {
		program := generate_partial('ordinary_call.v', 'fn ${name}() { assert true }\n${name}()', 64)!
		assert program.functions == 1
		assert program.skipped.len == 1
		assert program.skipped[0].function_name == '<top-level>'
	}
}

fn test_project_unchecked_imported_entry_blocks_its_module_and_reachable_callers() ! {
	for entry in ['assert false', r'$if linux { assert false }'] {
		program := generate_sources([
			SourceFile{
				file:        'client.v'
				source:      'import helpers\nfn client() int { return helpers.value() }\nfn safe() { assert true }'
				module_name: 'main'
				imports:     {
					'helpers': 'helpers'
				}
			},
			SourceFile{
				file:          'helpers/api.v'
				source:        'module helpers\npub fn value() int ensures result == 1 { return 1 }'
				module_name:   'helpers'
				is_dependency: true
			},
			SourceFile{
				file:          'helpers/entry.v'
				source:        'module helpers\n${entry}'
				module_name:   'helpers'
				is_dependency: true
			},
		], 64)!
		// The blocked dependency is an abstract call: its `ensures` is not assumed.
		assert program.functions == 2
		assert program.obligations.len == 1
		assert program.obligations[0].function_name == 'safe'
		assert !program.skipped.any(it.function_name == 'client')
		assert program.obligations.all('helpers.value' !in it.dependencies)
	}
}

fn test_project_optional_ast_children_do_not_panic_or_certify_loops() ! {
	// A C-style loop with an empty init is expanded; its exit is a separate
	// goal, which cannot hold for arrays of any length.
	expanded := generate_partial('optional_children.v', 'fn bounded(values []int) {
		mut index := 0
		for ; index < values.len; index++ { assert values[index] == values[index] }
	}', 64)!
	assert expanded.skipped.len == 0
	assert expanded.obligations.any(it.function_name == 'bounded'
		&& it.description.starts_with('loop exits within'))
	if solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) {
		config := SolverConfig{
			kind:       .z3
			executable: solver
			timeout_ms: 5000
		}
		for goal in expanded.obligations.filter(it.description.starts_with('loop exits within')) {
			assert check(goal, config)!.status != .proved
		}
	}
	// A bound that the body changes is read again on every iteration; the
	// function is checked, and its false postcondition is not proved.
	changing := generate_partial('optional_children.v', 'fn changing(n int) int ensures result == 0 { mut end := n; for _ in 0 .. end { end -= 1 }; return min_int }', 64)!
	if solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) {
		config := SolverConfig{
			kind:       .z3
			executable: solver
			timeout_ms: 5000
		}
		for goal in changing.obligations.filter(it.description.contains('postcondition')) {
			assert check(goal, config)!.status != .proved
		}
	}
}

fn test_project_real_base64_source_keeps_supported_helpers_and_skips_the_rest() ! {
	path := os.join_path(@VMODROOT, 'vlib', 'encoding', 'base64', 'base64.v')
	source := os.read_file(path)!
	program := generate_sources([SourceFile{
		file:        path
		source:      source
		module_name: 'encoding.base64'
	}], 64)!
	assert program.functions > 0
	assert program.skipped.len > 0
	assert program.obligations.any(it.function_name == 'encoding.base64.assemble64')
	assert program.obligations.any(it.function_name == 'encoding.base64.decode_strict')
}

fn test_project_directives_in_one_file_block_the_whole_module() ! {
	program := generate_sources([
		SourceFile{
			file:        'library/directives.v'
			source:      'module library\n#flag -Dscalar=other_scalar\n'
			module_name: 'library'
		},
		SourceFile{
			file:        'library/scalar.v'
			source:      'module library\npub fn scalar(value int) { assert value == value }'
			module_name: 'library'
		},
		SourceFile{
			file:        'independent.v'
			source:      'fn safe(value int) { assert value == value }'
			module_name: 'main'
		},
	], 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
	assert program.obligations[0].function_name == 'safe'
	assert program.skipped.len == 1
	assert program.skipped[0].function_name == 'library.scalar'
	assert program.skipped[0].reason.contains('directives')
}

fn test_project_comptime_constants_are_not_trusted_as_parsed_literals() ! {
	program := generate_partial('constant.v', r"const setting = $env('VERIFY_CONFIG')
	fn configured() { assert setting.len >= 0 }
	fn safe(value int) { assert value == value }
	", 64)!
	assert program.functions == 1, program.skipped.str()
	assert program.skipped.len == 1
	assert program.skipped[0].function_name == 'configured'
	assert program.obligations.len == 1
	// `$d` has an unknown value, see `unknown_code_test.v`.
	defined := generate_partial('define.v', r"const setting = $d('verify_config', 'text')
	fn configured() { assert setting.len >= 0 }
	", 64)!
	assert defined.functions == 1, defined.skipped.str()
	assert defined.obligations.len == 1
}

fn test_project_alias_operators_remain_outside_builtin_integer_model() ! {
	program := generate_partial('aliases.v', 'type Count = int
	fn (a Count) + (b Count) Count { return Count(int(a) - int(b)) }
	fn alias_value(value Count) Count { return value + value }
	fn alias_sum(value Count) { assert int(value + value) == int(value) + int(value) }
	fn alias_cast(value int) { assert Count(value) == Count(value) }
	fn safe(value int) { assert value == value }
	', 64)!
	// `value + value` calls the overload, and a comparison of alias values can
	// run one too, so the results are unknown.
	assert program.skipped.len == 0, program.skipped.str()
	executable := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or {
		return
	}
	unknown := program.obligations.filter(it.function_name in ['alias_sum', 'alias_cast']
		&& it.description.starts_with('assertion'))
	assert unknown.len == 2
	for obligation in unknown {
		checked := check(obligation, SolverConfig{ executable: executable })!
		assert checked.status != .proved
	}
}

fn test_project_import_alias_shadowing_does_not_become_a_module_call() ! {
	program := generate_sources([
		SourceFile{
			file:        'client.v'
			source:      'import helpers as h\nfn client(h int) int { return h.identity(1) }\nfn safe() { assert true }'
			module_name: 'main'
			imports:     {
				'h': 'helpers'
			}
		},
		SourceFile{
			file:          'helpers/library.v'
			source:        'module helpers\npub fn identity(value int) int ensures result == value { return value }'
			module_name:   'helpers'
			is_dependency: true
		},
	], 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
	assert program.skipped.len == 1
	assert program.skipped[0].function_name == 'client'
}

fn test_project_function_constants_use_the_declaring_module_and_source_file() ! {
	program := generate_sources([
		SourceFile{
			file:        'client.v'
			source:      'import first\nimport second\nfn client() { assert first.value() == 1; assert second.value() == 2 }'
			module_name: 'main'
			imports:     {
				'first':  'first'
				'second': 'second'
			}
		},
		SourceFile{
			file:          'first/constants.v'
			source:        'module first\nconst marker = 1'
			module_name:   'first'
			is_dependency: true
		},
		SourceFile{
			file:          'first/functions.v'
			source:        'module first\npub fn value() int ensures result == 1 { return marker }'
			module_name:   'first'
			is_dependency: true
		},
		SourceFile{
			file:          'second/constants.v'
			source:        'module second\nconst marker = 2'
			module_name:   'second'
			is_dependency: true
		},
		SourceFile{
			file:          'second/functions.v'
			source:        'module second\npub fn value() int ensures result == 2 { return marker }'
			module_name:   'second'
			is_dependency: true
		},
	], 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.functions == 3
	assert program.obligations.len == 4
	executable := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or {
		eprintln('SKIP project constant solver check: install z3 or set Z3_EXE')
		return
	}
	for obligation in program.obligations {
		checked := check(obligation, SolverConfig{ executable: executable })!
		assert checked.status == .proved, '${obligation.function_name}: ${checked.detail}'
	}
}
