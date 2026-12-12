import os
import time
import v.cmdexec

const platform_uint_width_source = 'module main

type Number = uint | string

fn uint_identity(x uint) uint { return x }

fn unbox_number(x Number) uint {
	match x {
		uint { return x }
		string { return 0 }
	}
}

fn check_width() {
	assert sizeof(uint) == sizeof(voidptr)
	maximum := ~uint(0)
	assert maximum >> (sizeof(uint) * 8 - 1) == 1
	assert maximum + uint(1) == 0
	assert uint_identity(maximum) == maximum
	assert unbox_number(Number(maximum)) == maximum
	mut m := map[uint]int{}
	m[maximum] = 17
	assert m[maximum] == 17
	$if x64 || arm64 {
		assert maximum.str() == "18446744073709551615"
		assert "\${maximum:x}" == "ffffffffffffffff"
		assert uint(1) << 40 == u64(1099511627776)
	} $else {
		assert maximum.str() == "4294967295"
		assert "\${maximum:x}" == "ffffffff"
	}
	println("ok")
}
'

const platform_uint_sum_source = 'module main
type Value = uint | string
fn identity[T](value T) T { return value }
fn is_numeric(value Value) bool {
	return match value { uint { true } else { false } }
}
fn unbox(value Value) uint {
	match value { uint { return value } else { return 0 } }
}
fn check_sum() {
	value := Value(identity[uint](uint(42)))
	assert is_numeric(value)
	assert unbox(value) == 42
	assert value is uint
	assert !(value is string)
	assert (value as uint) == 42
	assert is_numeric(Value(uint(123)))
	assert !is_numeric(Value("text"))
}
'

const platform_uint_numeric_source = 'module main
import strconv
fn number(value strconv.Numeric) int {
 return match value {
  int { value }
  uint { int(value) }
  else { 0 }
 }
}
fn check_numeric() {
 assert number(strconv.Numeric(int(-1234567))) == -1234567
 assert number(strconv.Numeric(uint(1234567))) == 1234567
}
'

const platform_uint_root = os.join_path(os.vtmp_dir(),
	'fastc_platform_uint_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(platform_uint_root) or {}
}

fn platform_uint_program() string {
	root := platform_uint_root
	exe_suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program${exe_suffix}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'numeric.v'), platform_uint_numeric_source) or { panic(err) }
	$if macos || linux {
		os.write_file(os.join_path(root, 'width.v'), platform_uint_width_source) or { panic(err) }
		os.write_file(os.join_path(root, 'sum.v'), platform_uint_sum_source) or { panic(err) }
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_PLATFORM_UINT_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	case_name := unsafe { cstring_to_vstring(selected) }
	all_probes := case_name == "all_probes"
	\$if macos || linux {
		if case_name == "width" || all_probes {
			if all_probes { println("width") }
			check_width()
			if !all_probes { return }
		}
		if case_name == "sum" || all_probes {
			if all_probes { println("sum") }
			check_sum()
			if !all_probes { return }
		}
	}
	if case_name != "numeric" && !all_probes { panic("unknown test case") }
	if all_probes { println("numeric") }
	check_numeric()
	if all_probes { println("end") }
}
') or { panic(err) }
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	return program
}

fn check_platform_uint_case(name string) {
	program := platform_uint_program()
	$if macos || linux {
		if os.getenv('VTEST_ONLY_FN') == '' {
			completed := program + '.passed'
			if !os.is_file(completed) {
				run := cmdexec.run_in_merged_with_env(program, [], '', {
					'FASTC_PLATFORM_UINT_CASE': 'all_probes'
				})
				assert run.exit_code == 0, run.output
				assert run.output.split_into_lines() == ['width', 'ok', 'sum', 'numeric', 'end'], run.output
				os.write_file(completed, '') or { panic(err) }
			}
			return
		}
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_PLATFORM_UINT_CASE': name
	})
	assert run.exit_code == 0, run.output
	if name == 'width' {
		assert run.output.trim_space() == 'ok', run.output
	}
}

fn test_uint_preserves_platform_width_in_casts_interpolation_maps_and_boxes() {
	$if !macos && !linux {
		return
	}
	check_platform_uint_case('width')
}

fn test_uint_sum_type_tests_casts_and_generic_arguments_preserve_values() {
	$if !macos && !linux {
		return
	}
	check_platform_uint_case('sum')
}

fn test_canonical_platform_integer_variants_work_with_strconv_numeric() {
	check_platform_uint_case('numeric')
}
