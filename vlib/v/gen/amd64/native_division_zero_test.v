// vtest build: linux && amd64

module amd64

import os
import v.util.vtest.native_fixture

const native_test_compiler = os.join_path(os.vtmp_dir(), 'amd64_division_zero_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(native_test_compiler) or {}
}

fn test_native_integer_division_by_zero() {
	$if linux && amd64 {
		path := os.join_path(os.vtmp_dir(), 'amd64_division_zero_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, r'module main

fn main() {
    args := arguments()
    divisor := if args[2] == "zero" { i32(0) } else { i32(3) }
    mut signed := i32(-10)
    mut unsigned := u64(10)
    match args[1] {
        "sdiv" { println(signed / divisor) }
        "srem" { println(signed % divisor) }
        "udiv" { println(unsigned / u64(divisor)) }
        "urem" { println(unsigned % u64(divisor)) }
        "div_assign" { signed /= divisor; println(signed) }
        "rem_assign" { unsigned %= u64(divisor); println(unsigned) }
        else { panic("unknown operation") }
    }
    println("done")
}
')!
		for flags in [[]string{}, ['-prod']] {
			compiled := native_fixture.run('amd64', @VEXE, native_test_compiler, [
				@VEXE,
				'-gc',
				'none',
				'-nocache',
				'-b',
				'amd64',
				...flags,
				'-o',
				output,
				path,
			])
			assert compiled.exit_code == 0, compiled.output
			for i, mode in ['sdiv', 'srem', 'udiv', 'urem', 'div_assign', 'rem_assign'] {
				expected := if mode in ['srem', 'urem', 'rem_assign'] {
					'modulo by zero'
				} else {
					'division by zero'
				}
				zero := os.exec([output, mode, 'zero'])
				assert zero.exit_code == 1, '${mode}: ${zero.output}'
				assert zero.output.contains(expected), zero.output
				assert !zero.output.contains('done'), zero.output
				nonzero := os.exec([output, mode, 'nonzero'])
				assert nonzero.exit_code == 0, nonzero.output
				assert nonzero.output.split_into_lines() == [
					['-3', '-1', '3', '1', '-3', '1'][i],
					'done',
				], nonzero.output
			}
		}
	}
}

// min_i64 / -1 does not fit in a signed 64-bit quotient. x86 idiv traps on it,
// while V and the C backend wrap the quotient to min_i64 and give 0 for the
// remainder.
fn test_native_signed_division_overflow_wraps() {
	$if linux && amd64 {
		path := os.join_path(os.vtmp_dir(), 'amd64_division_overflow_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, r'module main

fn main() {
    args := arguments()
    low := i64(-9223372036854775807) - 1
    mut divisor := i64(3)
    if args[1] == "minus_one" { divisor = -1 }
    match args[2] {
        "div" { println(low / divisor) }
        "mod" { println(low % divisor) }
        else { panic("unknown operation") }
    }
}
')!
		for flags in [[]string{}, ['-prod']] {
			compiled := native_fixture.run('amd64', @VEXE, native_test_compiler, [
				@VEXE,
				'-gc',
				'none',
				'-nocache',
				'-b',
				'amd64',
				...flags,
				'-o',
				output,
				path,
			])
			assert compiled.exit_code == 0, compiled.output
			wrapped_div := os.exec([output, 'minus_one', 'div'])
			assert wrapped_div.exit_code == 0, wrapped_div.output
			assert wrapped_div.output.trim_space() == '-9223372036854775808', wrapped_div.output
			wrapped_mod := os.exec([output, 'minus_one', 'mod'])
			assert wrapped_mod.exit_code == 0, wrapped_mod.output
			assert wrapped_mod.output.trim_space() == '0', wrapped_mod.output
			ordinary_div := os.exec([output, 'three', 'div'])
			assert ordinary_div.exit_code == 0, ordinary_div.output
			assert ordinary_div.output.trim_space() == '-3074457345618258602', ordinary_div.output
			ordinary_mod := os.exec([output, 'three', 'mod'])
			assert ordinary_mod.exit_code == 0, ordinary_mod.output
			assert ordinary_mod.output.trim_space() == '-2', ordinary_mod.output
		}
	}
}
