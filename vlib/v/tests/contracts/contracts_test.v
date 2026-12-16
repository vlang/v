import os
import v.cmdexec

const contract_vexe = os.getenv_opt('VEXE') or { @VEXE }

const contract_runtime_dir = os.join_path(os.vtmp_dir(), 'contract_runtime_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(contract_runtime_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(contract_runtime_dir) or {}
}

// Build on first use so a filtered run only compiles the modes it exercises.
fn contract_program(name string, source string, flags []string) !string {
	dir := os.join_path(contract_runtime_dir, name)
	path := os.join_path(dir, 'main.v')
	output := os.join_path(dir, 'program' + if os.user_os() == 'windows' { '.exe' } else { '' })
	if os.is_file(output) {
		return output
	}
	os.mkdir(dir)!
	os.write_file(path, source)!
	mut args := ['-gc', 'none']
	args << flags
	args << ['-o', output, path]
	built := cmdexec.run_in_merged_with_env(contract_vexe, args, '', {
		'VFLAGS': ''
	})
	assert built.exit_code == 0, built.output
	return output
}

// Each invocation gets its own process, including probes expected to panic.
fn run_contract_case(name string, production bool) !os.Result {
	mode := if production { 'production' } else { 'checked' }
	flags := if production { ['-prod'] } else { []string{} }
	program := contract_program(mode, $embed_file('testdata/runtime.vv').to_string(), flags)!
	// Keep body and defer output ordered with contract failures on stderr.
	return cmdexec.run_in_merged(program, [name], '')
}

fn test_contracts_preserve_u32_comparisons_and_evaluate_returns_once() ! {
	result := run_contract_case('scalar', false)!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '4294967295\n4294967295\nevaluated\n42\n7'
}

fn test_contracts_support_immutable_arrays_strings_structs_and_value_returns() ! {
	result := run_contract_case('values', false)!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '3\n[5, 8]\n9\nbc\ntrue\nhello V\nstruct evaluated\n7\n2\n9\n1.5'
}

fn test_contract_failure_does_not_invoke_a_user_formatter() ! {
	result := run_contract_case('formatter', false)!
	assert result.exit_code != 0
	assert result.output.contains('requires contract failed'), result.output
	assert !result.output.contains('formatter reached'), result.output
}

fn test_contract_bounds_checks_remain_ordinary_runtime_checks() ! {
	result := run_contract_case('bounds', false)!
	assert result.exit_code != 0
	assert result.output.contains('index out of range'), result.output
}

fn test_production_erases_value_contract_evaluation() ! {
	result := run_contract_case('value_production', true)!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'ok', result.output
}

fn test_inline_contracts_check_both_clauses_and_are_erased_in_production() ! {
	for value in [0, 1] {
		for production in [false, true] {
			result := run_contract_case('inline_${value}', production)!
			if production {
				assert result.exit_code == 0, result.output
				assert result.output.trim_space() == 'body\n${value}', result.output
			} else {
				assert result.exit_code != 0
				clause := if value == 0 { 'requires' } else { 'ensures' }
				assert result.output.contains('${clause} contract failed'), result.output
			}
		}
	}
}

fn test_requires_runs_before_the_body() ! {
	result := run_contract_case('requires', false)!
	assert result.exit_code != 0
	assert result.output.contains('requires contract failed'), result.output
	assert !result.output.contains('body reached'), result.output
	assert !result.output.contains('ensures contract failed'), result.output
}

fn test_ensures_checks_early_returns_after_user_defers() ! {
	for value in [0, 1] {
		result := run_contract_case('early_${value}', false)!
		assert result.exit_code != 0
		assert result.output.contains('ensures contract failed'), result.output
		outer := result.output.index('outer defer') or { panic(result.output) }
		failure := result.output.index('ensures contract failed') or { panic(result.output) }
		assert outer < failure
		if value == 0 {
			inner := result.output.index('inner defer') or { panic(result.output) }
			assert inner < outer
		}
	}
}

fn test_void_postconditions_cover_fallthrough_and_explicit_return() ! {
	for name in ['void_fallthrough', 'void_return'] {
		result := run_contract_case(name, false)!
		assert result.exit_code != 0
		assert result.output.contains('ensures contract failed'), result.output
		body_pos := result.output.index('body') or { panic(result.output) }
		failure := result.output.index('ensures contract failed') or { panic(result.output) }
		assert body_pos < failure
	}
}

fn test_postconditions_do_not_run_during_panic_unwinding() ! {
	// Keep recovery independent of panic frames enabled by cached modules.
	program := contract_program('panic', "fn interrupted(value int) int
ensures false
{
    defer {
        println('user cleanup')
        if value == 2 { panic('interrupted') }
    }
    if value == 1 { panic('interrupted') }
    return value
}
fn attempt(value int) {
    defer {
        if message := recover() { println('recovered: ' + message) }
    }
    println(interrupted(value))
}
fn main() {
    attempt(1)
    attempt(2)
    println('after recovery')
}
", ['-nocache'])!
	result := cmdexec.run(program, [])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'user cleanup\nrecovered: interrupted\nuser cleanup\nrecovered: interrupted\nafter recovery'
}

fn test_production_builds_erase_runtime_contract_checks() ! {
	result := run_contract_case('production', true)!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'user defer\n7'
}

fn test_production_builds_still_type_check_contracts() ! {
	check_contract_rejections({
		'fn pre(value int) int requires value + 1 { return value }':        'only with `bool` expressions'
		'fn post(value int) int ensures result + 1 { return value }':       'only with `bool` expressions'
		'fn compare(value int) int ensures result > true { return value }': 'cannot use `bool`'
	}, 'println(pre(1))', 'println(post(1))', 'println(compare(1))')!
}

fn test_contracts_reject_implicit_user_calls_and_unsupported_semantic_types() ! {
	// A method call fails during parsing, before the other cases reach the checker.
	check_contract_rejections({
		"struct Values { items []int }
fn (value Values) count() int { println('effect'); return value.items.len }
fn checked(value Values) requires value.count() > 0 {}
": 'calls require an established purity guarantee'
	})!
	check_contract_rejections({
		"struct ScalarValue { amount int }
fn (a ScalarValue) == (b ScalarValue) bool { println('effect'); return a.amount == b.amount }
fn check_scalar(value ScalarValue) requires value == value {}
":                                       'user-defined operators are unsupported'
		"struct ArrayValue { amount int }
fn (a ArrayValue) == (b ArrayValue) bool { println('effect'); return a.amount == b.amount }
fn check_array(values []ArrayValue) requires values == values {}
":                                       'user-defined operators are unsupported'
		"struct WrappedValue { amount int }
struct Wrapper { value WrappedValue }
fn (a WrappedValue) == (b WrappedValue) bool { println('effect'); return a.amount == b.amount }
fn check_wrapper(value Wrapper) requires value == value {}
": 'user-defined operators are unsupported'
		"struct MemberValue { amount int }
fn (a MemberValue) == (b MemberValue) bool { println('effect'); return a.amount == b.amount }
fn check_membership(value MemberValue, values []MemberValue) requires value in values {}
":            'membership with user-defined equality is unsupported'
		"type Count = int
fn (a Count) + (b Count) Count { println('effect'); return Count(int(a) + int(b)) }
fn check_addition(value Count) requires value + value == value {}
":                                                              'user-defined operators are unsupported'
		"struct IndexedValues { items []int }
fn (value IndexedValues) [] (index int) int { println('effect'); return value.items[index] }
fn check_index(value IndexedValues) requires value[0] == 1 {}
":                                     'user-defined index operators are unsupported'
		'type Handle = &int
fn check_pointer(value Handle) requires true {}
':                                                                                                                                                                  'unsupported function contract parameter type'
		'type MaybeParam = ?int
fn check_optional_param(value MaybeParam) requires true {}
':                                                                                                                                                   'unsupported function contract parameter type'
		'type MaybeResult = ?int
fn check_optional_result(value int) MaybeResult ensures true { return value }
':                                                                                                                               'unsupported function contract return type'
		'fn check_map_index(value map[string]int) requires value["key"] > 0 {}
':                                                                                                                                                               'builtin array and string indexing and slicing'
	})!
}

fn check_contract_rejections(cases map[string]string, calls ...string) ! {
	dir := os.join_path(os.vtmp_dir(), 'contract_purity_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'main.v'), 'fn main() {\n${calls.join('\n')}\n}\n')!
	// Keep a separate filename for each case, since several expect the same error.
	mut expected := map[string]string{}
	for source, message in cases {
		file := 'case_${expected.len}.v'
		os.write_file(os.join_path(dir, file), source)!
		expected[file] = message
	}
	for flags in [([]string{}), ['-prod']] {
		mut args := ['-no-builtin', '-check', '-n', '-message-limit', '100']
		$if linux {
			if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
				// The Ubuntu MSan shard uses glibc, so skip probing the host.
				args << '-glibc'
			}
		}
		args << flags
		args << dir
		checked := cmdexec.run_in_merged_with_env(contract_vexe, args, '', {
			'VFLAGS':  ''
			'VCOLORS': 'never'
		})
		assert checked.exit_code == 1, checked.output
		lines := checked.output.split_into_lines()
		for file, message in expected {
			assert lines.any(it.contains(file + ':') && it.contains(': error: ')
				&& it.contains(message)), '${file} with ${flags}: ${checked.output}'
		}
	}
}

fn test_production_test_files_erase_contracts_but_keep_test_assertions() ! {
	dir := os.join_path(os.vtmp_dir(), 'contract_prod_test_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'contracts_test.v')
	os.write_file(path, 'fn unchecked(value int) int requires false ensures false { return value }
fn test_production_contract() { assert unchecked(7) == 7 }
')!
	checked := cmdexec.run_in_merged_with_env(contract_vexe, ['-nocache', '-gc', 'none', '-prod',
		path], '', {
		'VFLAGS': ''
	})
	assert checked.exit_code == 0, checked.output
}

fn test_named_return_contracts_check_each_slot_after_defers() ! {
	source := "fn ordered(a int, b int) (lo int, hi int)
ensures lo <= hi
{
    defer { println('defer') }
    return a, b
}
fn main() {
    a, b := ordered(2, 1)
    println(a + b)
}
"
	for production in [false, true] {
		name := if production { 'named_prod' } else { 'named_checked' }
		flags := if production { ['-prod'] } else { []string{} }
		program := contract_program(name, source, flags)!
		result := cmdexec.run_in_merged(program, [], '')
		if production {
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == 'defer\n3'
		} else {
			assert result.exit_code != 0
			assert result.output.contains('ensures contract failed'), result.output
			defer_pos := result.output.index('defer') or { -1 }
			failure_pos := result.output.index('ensures contract failed') or { -1 }
			assert defer_pos >= 0 && defer_pos < failure_pos, result.output
		}
	}
}

fn test_spec_predicate_and_inherited_interface_contract_runtime_behavior() ! {
	prefix := 'spec fn bounded(x u32) bool { return x < 100 }
	spec interface Stepper {
		step(x u32) u32 { requires bounded(x) ensures result == x + 1 }
	}
	struct Counter implements Stepper {}
	fn (c Counter) step(n u32) u32 { return n }
	'
	for production in [false, true] {
		flags := if production { ['-prod'] } else { []string{} }
		for input in [u32(1), u32(100)] {
			source := prefix + 'fn main() { c := Counter{}; println(c.step(u32(${input}))) }'
			program := contract_program('spec_trait_${input}_${production}', source, flags)!
			result := cmdexec.run_in_merged(program, [], '')
			if production {
				assert result.exit_code == 0, result.output
				assert result.output.trim_space() == input.str()
			} else {
				assert result.exit_code != 0
				assert result.output.contains(if input == 100 {
					'requires contract failed'
				} else {
					'ensures contract failed'
				}), result.output
			}
		}
	}
}

fn test_specification_interface_rejects_structural_implementation() ! {
	source := 'spec interface Stepper { step(x u32) u32 { ensures result == x } }
	struct Unchecked {}
	fn (u Unchecked) step(x u32) u32 { return x }
	fn use(s Stepper) u32 { return s.step(1) }
	fn unchecked_call() u32 { return use(Unchecked{}) }'
	check_contract_rejections({
		source: 'specification interface'
	}, 'unchecked_call()')!
}
