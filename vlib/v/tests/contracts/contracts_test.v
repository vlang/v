import os
import v.cmdexec

const contract_vexe = os.getenv_opt('VEXE') or { @VEXE }

fn contract_runtime_probe(name string, source string, flags []string) !os.Result {
	dir := os.join_path(os.vtmp_dir(), 'function_contract_${name}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	output := os.join_path(dir, 'program' + if os.user_os() == 'windows' { '.exe' } else { '' })
	os.write_file(path, source)!
	mut args := ['-nocache', '-gc', 'none']
	args << flags
	args << ['-o', output, path]
	built := cmdexec.run_in_merged_with_env(contract_vexe, args, '', {
		'VFLAGS': ''
	})
	assert built.exit_code == 0, built.output
	return cmdexec.run(output, [])
}

fn test_contracts_preserve_u32_comparisons_and_evaluate_returns_once() ! {
	result := contract_runtime_probe('scalar', "fn maximum(a u32, b u32) u32
requires
    a >= u32(0)
ensures
    result >= a
    result >= b
    result == a || result == b
{
    return if a >= b { a } else { b }
}

fn counted(value int) int {
    println('evaluated')
    return value
}
fn once(value int) int ensures result == value {
    return counted(value)
}
fn saved(value int) int ensures result == value {
    mut result := value
    defer { result = value + 1 }
    return result
}
fn main() {
    println(maximum(u32(0xffffffff), u32(7)))
    println(maximum(u32(8), u32(0xffffffff)))
    println(once(42))
    println(saved(7))
}
", [])!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '4294967295\n4294967295\nevaluated\n42\n7'
}

fn test_contracts_support_immutable_arrays_strings_structs_and_value_returns() ! {
	result := contract_runtime_probe('values', "struct Record {
    name string
    amount int
}
fn first(values []int) int
requires values.len > 0
ensures result == values[0]
{ return values[0] }
fn tail(values []int) []int
requires values.len > 0
ensures result == values[1..], result.len == values.len - 1
{ return values[1..] }
fn same_fixed(values [2]int) [2]int
ensures result == values, result[..] == values[..]
{ return values }
fn suffix(value string) string
requires value.len > 1
ensures result == value[1..], result[0] == value[1]
{ return value[1..] }
fn is_member(value int, values []int) bool
ensures result == (value in values)
{ return value in values }
fn greeting(value string) string
ensures result == 'hello ' + value
{ return 'hello ' + value }
fn counted(value Record) Record {
    println('struct evaluated')
    return value
}
fn record(value Record) Record
requires value.amount >= 0, value.name.len > 0
ensures result == value, result.amount == value.amount, result.name == value.name
{ return counted(value) }
fn count(values map[string]int) int
ensures result == values.len
{ return values.len }
fn wider(value u64) u64 ensures result == u64(value) { return value }
fn fraction(value f64) f64 ensures result == value + f64(0) { return value }
fn main() {
    println(first([3, 5, 8]))
    println(tail([3, 5, 8]))
    println(same_fixed([7, 9]!)[1])
    println(suffix('abc'))
    println(is_member(5, [3, 5, 8]))
    println(greeting('V'))
    item := record(Record{name: 'item', amount: 7})
    println(item.amount)
    println(count({'one': 1, 'two': 2}))
    println(wider(u64(9)))
    println(fraction(1.5))
}
", [])!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '3\n[5, 8]\n9\nbc\ntrue\nhello V\nstruct evaluated\n7\n2\n9\n1.5'
}

fn test_contract_failure_does_not_invoke_a_user_formatter() ! {
	result := contract_runtime_probe('formatter', "struct Record { value int }
fn (value Record) str() string {
    println('formatter reached')
    return 'record'
}
fn same(a Record, b Record) requires a == b {}
fn main() { same(Record{value: 1}, Record{value: 2}) }
", [])!
	assert result.exit_code != 0
	assert result.output.contains('requires contract failed'), result.output
	assert !result.output.contains('formatter reached'), result.output
}

fn test_contract_bounds_checks_remain_ordinary_runtime_checks() ! {
	result := contract_runtime_probe('bounds', 'fn checked(values []int) requires values[1] == 1 {}
fn main() { checked([1]) }
', [])!
	assert result.exit_code != 0
	assert result.output.contains('index out of range'), result.output
}

fn test_production_erases_value_contract_evaluation() ! {
	result := contract_runtime_probe('value_production', "fn checked(values []int, text string) string
requires values[100] == 1, text[100..] == 'missing'
ensures result == text + '!'
{ return text }
fn main() { println(checked([1], 'ok')) }
", ['-prod'])!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'ok', result.output
}

fn test_inline_contracts_check_both_clauses_and_are_erased_in_production() ! {
	for value in [0, 1] {
		for production in [false, true] {
			flags := if production { ['-prod'] } else { []string{} }
			result := contract_runtime_probe('inline_${value}_${production}', "@[inline]
fn checked(value int) int
requires value > 0
ensures result > value
{
    println('body')
    return value
}
fn main() { println(checked(${value})) }
", flags)!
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
	result := contract_runtime_probe('requires', "fn positive(value int) int
requires value > 0
ensures result > 0
{
    println('body reached')
    return value
}
fn main() { println(positive(0)) }
", [])!
	assert result.exit_code != 0
	assert result.output.contains('requires contract failed'), result.output
	assert !result.output.contains('body reached'), result.output
	assert !result.output.contains('ensures contract failed'), result.output
}

fn test_ensures_checks_early_returns_after_user_defers() ! {
	for value in [0, 1] {
		result := contract_runtime_probe('early_${value}', "fn bad(value int) int
ensures result > value
{
    defer { println('outer defer') }
    if value == 0 {
        defer (fn) { println('inner defer') }
        return value
    }
    return value
}
fn main() { println(bad(${value})) }
", [])!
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
	for body in ["println('body')", "println('body')\nreturn"] {
		result := contract_runtime_probe('void', 'fn checked(ok bool) ensures ok {
${body}
}
fn main() { checked(false) }
', [])!
		assert result.exit_code != 0
		assert result.output.contains('ensures contract failed'), result.output
		body_pos := result.output.index('body') or { panic(result.output) }
		failure := result.output.index('ensures contract failed') or { panic(result.output) }
		assert body_pos < failure
	}
}

fn test_postconditions_do_not_run_during_panic_unwinding() ! {
	result := contract_runtime_probe('panic', "fn interrupted(value int) int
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
", [])!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'user cleanup\nrecovered: interrupted\nuser cleanup\nrecovered: interrupted\nafter recovery'
}

fn test_production_builds_erase_runtime_contract_checks() ! {
	result := contract_runtime_probe('production', "fn unchecked(value int) int
requires false
ensures false
{
    defer { println('user defer') }
    return value
}
fn main() { println(unchecked(7)) }
", ['-prod'])!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'user defer\n7'
}

fn test_production_builds_still_type_check_contracts() ! {
	dir := os.join_path(os.vtmp_dir(), 'contract_type_check_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	for clause in ['requires value + 1', 'ensures result + 1', 'ensures result > true'] {
		os.write_file(path, 'fn checked(value int) int ${clause} { return value }
fn main() { println(checked(1)) }
')!
		for flags in [([]string{}), ['-prod']] {
			mut args := ['-nocache', '-check']
			args << flags
			args << path
			checked := cmdexec.run_in_merged_with_env(contract_vexe, args, '', {
				'VFLAGS': ''
			})
			assert checked.exit_code != 0, '${clause} was accepted with ${flags}'
			assert checked.output.contains('error:'), checked.output
		}
	}
}

fn test_contracts_reject_implicit_user_calls_and_unsupported_semantic_types() ! {
	cases := {
		"struct Value { amount int }
fn (a Value) == (b Value) bool { println('effect'); return a.amount == b.amount }
fn checked(value Value) requires value == value {}
":                                  'user-defined operators are unsupported'
		"struct Value { amount int }
fn (a Value) == (b Value) bool { println('effect'); return a.amount == b.amount }
fn checked(values []Value) requires values == values {}
":                             'user-defined operators are unsupported'
		"struct Value { amount int }
struct Wrapper { value Value }
fn (a Value) == (b Value) bool { println('effect'); return a.amount == b.amount }
fn checked(value Wrapper) requires value == value {}
": 'user-defined operators are unsupported'
		"struct Value { amount int }
fn (a Value) == (b Value) bool { println('effect'); return a.amount == b.amount }
fn checked(value Value, values []Value) requires value in values {}
":                 'membership with user-defined equality is unsupported'
		"type Count = int
fn (a Count) + (b Count) Count { println('effect'); return Count(int(a) + int(b)) }
fn checked(value Count) requires value + value == value {}
":                                   'user-defined operators are unsupported'
		"struct Values { items []int }
fn (value Values) [] (index int) int { println('effect'); return value.items[index] }
fn checked(value Values) requires value[0] == 1 {}
":                            'user-defined index operators are unsupported'
		"struct Values { items []int }
fn (value Values) count() int { println('effect'); return value.items.len }
fn checked(value Values) requires value.count() > 0 {}
":                                  'calls require an established purity guarantee'
		'type Handle = &int
fn checked(value Handle) requires true {}
':                                                                                                                                      'unsupported function contract parameter type'
		'type Maybe = ?int
fn checked(value Maybe) requires true {}
':                                                                                                                                        'unsupported function contract parameter type'
		'type Maybe = ?int
fn checked(value int) Maybe ensures true { return value }
':                                                                                                                       'unsupported function contract return type'
		'fn checked(value map[string]int) requires value["key"] > 0 {}
':                                                                                                                                     'builtin array and string indexing and slicing'
	}
	dir := os.join_path(os.vtmp_dir(), 'contract_purity_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	for source, message in cases {
		os.write_file(path, source + '\nfn main() {}\n')!
		for flags in [([]string{}), ['-prod']] {
			mut args := ['-nocache', '-check']
			args << flags
			args << path
			checked := cmdexec.run_in_merged_with_env(contract_vexe, args, '', {
				'VFLAGS': ''
			})
			assert checked.exit_code != 0, '${source} was accepted with ${flags}'
			assert checked.output.contains(message), '${source}: ${checked.output}'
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
			result := contract_runtime_probe('spec_trait_${input}_${production}', source, flags)!
			if production {
				assert result.exit_code == 0, result.output
				assert result.output.trim_space() == input.str()
			} else {
				assert result.exit_code != 0
				assert result.output.contains(if input == 100 { 'requires contract failed' } else { 'ensures contract failed' }), result.output
			}
		}
	}
}

fn test_specification_interface_rejects_structural_implementation() ! {
	source := 'spec interface Stepper { step(x u32) u32 { ensures result == x } }
	struct Unchecked {}
	fn (u Unchecked) step(x u32) u32 { return x }
	fn use(s Stepper) u32 { return s.step(1) }
	fn main() { println(use(Unchecked{})) }'
	result := contract_runtime_probe('spec_trait_implicit', source, [])!
	assert result.exit_code != 0
	assert result.output.contains('specification interface'), result.output
}
