import os
import time
import v.cmdexec

const integer_variant_source = r'module main

type Number = uint | string
type Containers = []uint | map[string]uint | string
type Counter = uint
type AliasedNumber = Counter | string

fn check_number(value Number) {
 mut matches := 0
 mut misses := 0
 mut zeros := 0
 $for variant in Number.variants {
  if value is variant { matches++ }
  if value !is variant { misses++ }
  zero := Number(variant)
  if zero is variant { zeros++ }
  typed_zero := Number($zero(variant.typ))
  if typed_zero is variant { zeros++ }
  assert variant.typ > 0
 }
 assert matches == 1
 assert misses == 1
 assert zeros == 4
}

fn check_container(value Containers) {
 mut matches := 0
 $for variant in Containers.variants {
  if value is variant { matches++ }
 }
 assert matches == 1
}

fn check_variants() {
 check_number(Number(uint(7)))
 check_number(Number("value"))
 check_container(Containers([uint(1)]))
 check_container(Containers({"value": uint(2)}))
 check_container(Containers("value"))
 $for variant in AliasedNumber.variants {
  $if variant.typ is Counter {
   zero := $zero(variant.typ.unaliased_typ)
   assert zero == uint(0)
  }
 }
}

fn signed(value ?int) int {
 isize := value
 result := if isize != none { isize } else { -1 }
 if isize != none { assert result == isize }
 return result
}

fn unsigned(value ?uint) uint {
 usize := value
 result := if usize != none { usize } else { uint(9) }
 if usize != none { assert result == usize }
 return result
}

fn check_options() {
 assert signed(?int(3)) == 3
 assert signed(?int(none)) == -1
 assert unsigned(?uint(uint(5))) == uint(5)
 assert unsigned(?uint(none)) == uint(9)
}

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_INTEGER_VARIANT_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"variants" { check_variants() }
		"options" { check_options() }
		"both" {
			check_variants()
			check_options()
		}
		else { panic("unknown test case") }
	}
}
'

const integer_variant_batch_root = os.join_path(os.vtmp_dir(),
	'integer_variant_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(integer_variant_batch_root) or {}
}

fn run_integer_variant_case(name string) {
	root := integer_variant_batch_root
	completion := os.join_path(root, 'both.passed')
	run_both := os.getenv('VTEST_ONLY_FN') == ''
	if run_both && os.is_file(completion) {
		return
	}
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program${suffix}')
	if !os.is_executable(program) {
		os.mkdir_all(root) or { panic(err) }
		os.write_file(os.join_path(root, 'main.v'), integer_variant_source) or { panic(err) }
		built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-nocache',
			'-o', program, root], '', {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert built.exit_code == 0, built.output
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_INTEGER_VARIANT_CASE': if run_both { 'both' } else { name }
	})
	assert run.exit_code == 0, run.output
	if run_both {
		os.write_file(completion, '') or { panic(err) }
	}
}

fn test_reflected_integer_variants_reparse_canonical_source_types() {
	run_integer_variant_case('variants')
}

fn test_integer_option_names_narrow_in_if_expressions() {
	run_integer_variant_case('options')
}
