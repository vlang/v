import os
import v.cmdexec

fn test_pruned_generic_pointer_results_and_options_compile_locally_and_across_imports() {
	root := os.join_path(os.vtmp_dir(), 'optional_pointer_forward_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'boxes'))!
	defer { os.rmdir_all(root) or {} }
	declarations := 'pub struct Box[T] {
pub:
	value T
}
pub fn make_box[T](value T) !&Box[T] {
	return &Box[T]{value: value}
}
pub fn maybe_box[T](value T) ?&Box[T] {
	return &Box[T]{value: value}
}
'
	os.write_file(os.join_path(root, 'boxes', 'boxes.v'), 'module boxes\n${declarations}')!
	mut source := 'import boxes\n' + declarations + 'interface Value {
	get() int
}
struct Number {
	n int
}
fn (number Number) get() int { return number.n }
type NumberPointer = &Number
fn identity(value NumberPointer) !NumberPointer { return value }
'
	for scope in ['local', 'imported'] {
		prefix := if scope == 'imported' { 'boxes.' } else { '' }
		source += 'fn unused_${scope}() int {
	boolean := ${prefix}make_box(false) or { panic(err) }
	optional := ${prefix}maybe_box(false) or { panic("missing") }
	contract := ${prefix}make_box(Value(Number{n: 2})) or { panic(err) }
	pointer := ${prefix}maybe_box(&Number{n: 3}) or { panic("missing") }
	return if boolean.value || optional.value { 1 } else { contract.value.get() + pointer.value.n }
}
fn check_${scope}() {
	integer := ${prefix}make_box(42) or { panic(err) }
	text := ${prefix}maybe_box("live") or { panic("missing") }
	assert integer.value == 42
	assert text.value == "live"
}
'
	}
	source += 'fn main() {
	check_local()
	check_imported()
	number := identity(&Number{n: 7}) or { panic(err) }
	assert number.n == 7
	println("optional-pointers-ok")
}
'
	main_file := os.join_path(root, 'main.v')
	os.write_file(main_file, source)!
	binary := os.join_path(root, 'optional_pointers')
	c_file := '${binary}.c'
	mut args := ['-b', 'c', '-cc', @CCOMPILER, '-cstrict', '-nocache', '-no-retry-compilation']
	$if linux {
		// vtest-self removes VFLAGS before running tests. Keep the GC mode of the
		// Ubuntu musl job: its system libgc and the prebuilt TCC archive target glibc.
		if os.getenv('V_CI_UBUNTU_MUSL') != '' {
			args << ['-gc', 'none', '-d', 'use_bundled_libgc']
		}
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			args << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' {
			args << ['-d', 'no_segfault_handler']
		}
	}
	// C-only and native builds must use the same libc and GC settings.
	$if linux && glibc ? {
		args << '-glibc'
	} $else $if linux && musl ? {
		args << '-musl'
	}
	mut checked_c := ''
	for serial in [false, true] {
		mut mode_args := args.clone()
		if serial {
			mode_args << '-no-parallel'
			generated := cmdexec.run(@VEXE, [...mode_args, '-o', c_file, main_file])
			assert generated.exit_code == 0, generated.output
			if os.read_file(c_file)! == checked_c {
				continue
			}
		}
		result := cmdexec.run(@VEXE, [...mode_args, '-o', binary, 'run', main_file])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().ends_with('optional-pointers-ok'), result.output
		if !serial {
			checked_c = os.read_file(c_file)!
		}
	}
}

struct Struct {
	f1 string
	f2 int
	f3 bool
	f4 f64
}

struct StructWithFieldsOfOptional {
	f1 ?string
	f2 ?int
	f3 ?bool
	f4 ?f64
}

struct StructWithFieldsOfOptionalArray {
	f1 []?string
	f2 []?int
	f3 []?bool
	f4 []?f64
}

fn test_struct_with_fields_of_optional() {
	v1 := StructWithFieldsOfOptional{
		f1: ?string('a')
		f2: ?int(1)
		f3: ?bool(true)
		f4: ?f64(1.1)
	}
	v2 := Struct{
		f1: v1.f1 or { '' }
		f2: v1.f2 or { 0 }
		f3: v1.f3 or { false }
		f4: v1.f4 or { 0.0 }
	}
	assert v2.f1 == 'a'
	assert v2.f2 == 1
	assert v2.f3 == true
	assert v2.f4 == 1.1
}

fn test_struct_with_fields_of_optional_array() {
	v1 := StructWithFieldsOfOptionalArray{
		f1: [?string('a'), 'b']
		f2: [?int(1), 2]
		f3: [?bool(true), false]
		f4: [?f64(1.1), 2.2]
	}
	v2 := Struct{
		f1: v1.f1[0] or { '' }
		f2: v1.f2[0] or { 0 }
		f3: v1.f3[0] or { false }
		f4: v1.f4[0] or { 0.0 }
	}
	assert v2.f1 == 'a'
	assert v2.f2 == 1
	assert v2.f3 == true
	assert v2.f4 == 1.1
}

struct Element {
	a int
}

@[noinit]
struct RawElement {
mut:
	// tag Tag
	content       []u8
	default_value ?Element
}

fn test_optional_noinit_struct_default() {
	a := ?RawElement{}
	dump(a)
}

struct Foo {
	x ?string
}

fn test_init_with_optional_string() {
	x := ?string('hi')
	foo := Foo{
		x: x
	}
	assert foo.x? == 'hi'
}

fn test_init_with_none_string() {
	x := ?string(none)
	foo := Foo{
		x: x
	}
	assert foo.x == none
}

struct Number {
	natural ?string
	integer string
}

fn number(n int) Number {
	return if n >= 0 { // a single return here
		Number{
			natural: '${n}'
			integer: '${n}'
		}
	} else {
		Number{
			integer: '${n}'
		}
	}
}

fn test_optional_field_in_if_expression() {
	mut ret := []Number{}
	for n in [1, 0, -1] {
		ret << number(n)
	}
	assert ret[0] == Number{
		natural: ?string('1')
		integer: '1'
	}
	assert ret[1] == Number{
		natural: ?string('0')
		integer: '0'
	}
	assert ret[2] == Number{
		natural: ?string(none)
		integer: '-1'
	}
}
