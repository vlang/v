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
