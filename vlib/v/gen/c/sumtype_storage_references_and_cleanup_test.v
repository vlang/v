module main

import os
import v.cmdexec
import v.util.vtest

fn test_sum_storage_acquires_only_active_literal_and_shares_cleanup() {
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'sum_storage_cleanup_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	compiler := vtest.build_ownership_compiler(@VEXE, dir, cc)!
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'type Choice = int | string | []int | []string | Box[[2]string]
type Nested = Choice | bool
type Box[T] = T | int
type ChoiceAlias = Choice
@[packed]
struct PackedChoice {
 prefix u8
mut:
 choice Choice
}
@[packed]
struct PackedAlias {
 prefix u8
mut:
 choice ChoiceAlias
}
fn replacement_index(mut calls []int) int {
 calls[0]++
 return 0
}
fn boxed() Box[[2]string] { return 17 }
fn scalar() Choice { return Choice(17) }
fn slice_value() Choice {
	values := [1, 2, 3]
	return Choice(values[1..])
}
fn nested_slice() Nested {
	values := ["first", "second"]
	return Nested(Choice(values[1..]))
}
fn unknown(value Choice) Choice { return value }
fn acquired() Choice { return unknown(Choice([4, 5])) }
fn unknown_nested(value Nested) Nested { return value }
fn acquired_nested() Nested { return unknown_nested(nested_slice()) }
fn main() {
	mut packed := PackedChoice{prefix: 3, choice: Choice("old".clone())}
	packed.choice = Choice(19)
	assert (packed.choice as int) == 19
	packed.choice = Choice("replacement".clone())
	assert (packed.choice as string) == "replacement"
	assert packed.prefix == 3
	mut alias_value := PackedAlias{prefix: 5, choice: ChoiceAlias(Choice("alias".clone()))}
	alias_value.choice = ChoiceAlias(Choice(23))
	assert (Choice(alias_value.choice) as int) == 23
	assert alias_value.prefix == 5
	mut items := [PackedChoice{prefix: 7, choice: Choice("indexed".clone())}]
	mut calls := [0]
	items[replacement_index(mut calls)].choice = Choice(29)
	assert calls[0] == 1
	assert items[0].prefix == 7 && (items[0].choice as int) == 29
	spawn boxed()
	assert (boxed() as int) == 17
	assert (scalar() as int) == 17
	assert (slice_value() as []int) == [2, 3]
	nested := nested_slice() as Choice
	assert (nested as []string) == ["second"]
	assert (acquired() as []int) == [4, 5]
	dynamic := acquired_nested() as Choice
	assert (dynamic as []string) == ["second"]
	assert (unknown(Choice("text")) as string) == "text"
}')!
	binary := os.join_path(dir, 'program')
	// Older gcc has no `-fsanitize-trap=`, and without trap mode gcc links
	// libubsan, which MinGW does not ship.
	sanitize := $if windows {
		'-fsanitize=alignment -fsanitize-undefined-trap-on-error'
	} $else {
		'-fsanitize=alignment -fsanitize-trap=alignment'
	}
	// C-only output and native builds must use the same runtime and libc.
	mut build_args := ['-nocache', '-b', 'c', '-gc', 'none', '-cc', cc, '-cflags', sanitize, '-d',
		'no_backtrace', '-d', 'no_segfault_handler']
	$if linux && glibc ? {
		build_args << '-glibc'
	} $else $if linux && musl ? {
		build_args << '-musl'
	}
	executable := binary + $if windows { '.exe' } $else { '' }
	c_file := '${binary}.c'
	for mode in ['-ownership', '-autofree'] {
		mut checked_c := ''
		for jobs in ['1', '2'] {
			environment := {
				'VJOBS': jobs
			}
			label := 'VJOBS=${jobs} ${mode}'
			mut csrc := ''
			if checked_c != '' {
				generated := cmdexec.run_in_merged_with_env(compiler, [...build_args, mode, '-o',
					c_file, source], dir, environment)
				assert generated.exit_code == 0, '${label}: ${generated.output}'
				csrc = os.read_file(c_file)!
			}
			if csrc != '' && csrc == checked_c {
				// Keep a fresh alignment-sanitized execution for each worker setting.
				run := cmdexec.run_in_merged_with_env(executable, [], dir, environment)
				assert run.exit_code == 0, '${label}: ${run.output}'
			} else {
				run := cmdexec.run_in_merged_with_env(compiler, [...build_args, mode, '-o', binary,
					'run', source], dir, environment)
				assert run.exit_code == 0, '${label}: ${run.output}'
				csrc = os.read_file(c_file)!
				checked_c = csrc
			}
			// The known scalar payload must bypass unrelated array variants entirely.
			assert csrc.contains('scalar(void) {')
			scalar := csrc.all_after('scalar(void) {').all_before('\n}')
			assert scalar.len > 0
			assert !scalar.contains('owned_sum_array_escape'), scalar
			assert !scalar.contains('is_slice_view'), scalar
			// Serial and parallel support lanes must both enroll transformed cleanup sites.
			lines := csrc.split_into_lines()
			helpers := lines.filter(it.starts_with('static void __v3_ownership_drop_'))
			// Match whole helper names: `__v3_ownership_drop_PackedChoice(` also contains `Choice(`.
			assert helpers.filter(it.contains('__v3_ownership_drop_Choice(')).len == 2, 'VJOBS=${jobs} ${mode}: ${helpers}'
			assert helpers.filter(it.contains('__v3_ownership_drop_Nested(')).len == 2, 'VJOBS=${jobs} ${mode}: ${helpers}'
			if mode == '-autofree' {
				// Autofree also releases owned aggregates, such as the elements of `items`.
				assert helpers.filter(it.contains('__v3_ownership_drop_PackedChoice(')).len == 2, 'VJOBS=${jobs} ${mode}: ${helpers}'
			}
			// Aggregate helpers must reuse the shared sum cleanup, not expand the variants.
			for name in ['PackedChoice', 'PackedAlias'] {
				signature := lines.filter(it.starts_with('static void __v3_ownership_drop_${name}(')
					&& it.ends_with(' {'))
				if signature.len == 0 {
					continue
				}
				body := csrc.all_after(signature[0]).all_before('\n}')
				assert body.contains('__v3_ownership_drop_Choice('), body
				assert !body.contains('switch'), body
			}
			sum_header := lines.filter(it.starts_with('struct Box'))
			assert sum_header.len == 1, sum_header.str()
			sum_c_type := sum_header[0].all_after('struct ').all_before(' {')
			assert helpers.filter(it.contains('(${sum_c_type}* _value)')).len == 2, 'VJOBS=${jobs} ${mode}: ${helpers}'
			detached := lines.filter(it.starts_with('static void __v3_detached_ownership_drop_'))
			assert detached.filter(it.contains('(${sum_c_type}* _value)')).len == 2, 'VJOBS=${jobs} ${mode}: ${detached}'
		}
	}
}

fn sumtype_runtime_compiler(flags ...string) []string {
	mut args := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
		if '-nocache' in flags && job == 'sanitize-address-clang-without-gc' {
			args << ['-d', 'no_segfault_handler']
		}
	}
	args << flags
	return args
}

fn test_sumtype_rejects_infinite_layout_and_mutable_variant_conversion() {
	root := os.join_path(os.vtmp_dir(), 'sumtype_invalid_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for name, source in {
		'recursive.v':       'type DirectTree = int | DirectBranch
struct DirectBranch { child DirectTree }
'
		'recursive_array.v': 'type ArrayTree = int | ArrayBranch
struct ArrayBranch { children [2]ArrayTree }
'
		'mutable_variant.v': 'struct MutableItem {}
type MutableValue = int | MutableItem
fn update(mut value MutableValue) {}
fn exercise_mutable_variant() {
	mut item := MutableItem{}
	update(mut item)
}
'
		'array_element.v':   'struct ArrayItem {}
type ArrayValue = int | ArrayItem
struct Holder { values []&ArrayValue }
fn exercise_array_element() {
	holder := Holder{values: [&ArrayItem{}]}
	println(holder.values.len)
}
'
		'main.v':            'fn main() {
	exercise_mutable_variant()
	exercise_array_element()
}
'
	} {
		os.write_file(os.join_path(root, name), source)!
	}
	result := os.exec([@VEXE, '-nocolor', '-check', root])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines()
	for name, message in {
		'recursive.v':       'cannot be defined recursively'
		'recursive_array.v': 'cannot be defined recursively'
		'mutable_variant.v': 'sum type reference requires'
		'array_element.v':   'invalid array element'
	} {
		assert diagnostics.any(it.contains('${name}:') && it.contains('error:')
			&& it.contains(message)), result.output
	}
}

fn test_sumtype_reference_field_keeps_qualified_storage() {
	dir := os.join_path(os.vtmp_dir(), 'sumtype_reference_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'model'))!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'sum_reference' }")!
	model := 'module model
pub type Value = int | string
pub struct Entry {
pub:
 typ &Value
}
pub fn keep(typ &Value) Entry { return Entry{typ: typ} }'
	program := 'import model
fn main() {
 value := model.Value(42)
 entry := model.keep(&value)
 assert voidptr(entry.typ) == voidptr(&value)
 assert *entry.typ == value
}'
	os.write_file(os.join_path(dir, 'model', 'model.v'), model)!
	path := os.join_path(dir, 'main.v')
	os.write_file(path, program)!
	result := os.exec([...sumtype_runtime_compiler(), 'run', path])
	assert result.exit_code == 0, result.output
}

fn sumtype_test_function_body(generated string, name string) string {
	for line in generated.split_into_lines() {
		if line.contains('${name}(') && line.ends_with(' {') {
			return generated.all_after(line).all_before('\n}')
		}
	}
	assert false, 'missing generated function ${name}'
	return ''
}

fn test_sumtype_pointer_variants_keep_references_and_escaping_local_storage() {
	dir := os.join_path(os.vtmp_dir(), 'sumtype_pointer_storage_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	binary := os.join_path(dir, 'main')
	source := '@[aligned: 64]
struct Payload { mut: value int }
type PointerPayload = int | &Payload
@[noinline]
fn from_local() PointerPayload {
 local := Payload{value: 17}
 return PointerPayload(&local)
}
@[noinline]
fn from_mut(mut value Payload) PointerPayload { return PointerPayload(&value) }
fn borrow(value &Payload) &Payload { return value }
@[noinline]
fn from_borrowed(value &Payload) PointerPayload { return PointerPayload(borrow(value)) }
fn main() {
 local := from_local()
 if local is &Payload {
  assert local.value == 17
  assert uint(local) % 64 == 0
 } else { assert false }
 mut original := Payload{value: 23}
 reference := from_mut(mut original)
 original.value = 99
 if reference is &Payload {
  assert voidptr(reference) == voidptr(&original)
  assert reference.value == 99
  assert uint(reference) % 64 == 0
 } else { assert false }
 borrowed := from_borrowed(&original)
 original.value = 101
 if borrowed is &Payload {
  assert borrowed.value == 101
 } else { assert false }
}'
	os.write_file(path, source)!
	// An explicit C backend retains the translation unit used for the executable.
	run := os.exec([...sumtype_runtime_compiler('-nocache'), '-b', 'c', '-o', binary, 'run', path])
	assert run.exit_code == 0, run.output
	generated := os.read_file('${binary}.c')!
	local := sumtype_test_function_body(generated, 'from_local')
	assert local.contains('v3_aligned_memdup('), local
	assert local.contains(', 64)') || local.contains('V_ALIGNOF('), local
	for name in ['from_mut', 'from_borrowed'] {
		body := sumtype_test_function_body(generated, name)
		assert !body.contains('memdup'), body
		assert !body.contains('._pointer_variant_is_owned = true'), body
	}
}

fn test_sumtype_zero_reassignment_keeps_scalar_variant() {
	dir := os.join_path(os.vtmp_dir(), 'sumtype_zero_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, 'struct Item { value int }
type Choice = int | &Item
type WideChoice = i64 | &Item
fn main() {
 mut value := Choice(&Item{value: 1})
 assert value is &Item
 value = Choice(0)
 assert value is int
 assert (value as int) == 0
 value = &Item{value: 2}
 assert value is &Item
 value = 0
 assert value is int
 assert (value as int) == 0
 mut wide := WideChoice(&Item{value: 3})
 assert wide is &Item
 wide = WideChoice(i64(0))
 assert wide is i64
 assert (wide as i64) == 0
 null := Choice(unsafe { &Item(nil) })
 assert null is &Item
 assert voidptr(null as &Item) == unsafe { nil }
}')!
	for flags in [['-nocache'], []string{}] {
		result := os.exec([...sumtype_runtime_compiler(...flags), '-no-closures', 'run', path])
		assert result.exit_code == 0, result.output
	}
}

fn test_sumtype_aggregate_const_uses_runtime_storage() ! {
	root := os.join_path(os.vtmp_dir(), 'sumtype_const_storage_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'main')
	os.write_file(source, 'struct Empty {}
struct Payload { value int }
type Value = Empty | Payload | int
const empty_value = Value(Empty{})
const payload_value = Value(Payload{42})
fn main() {
 assert empty_value is Empty
 assert (payload_value as Payload).value == 42
}')!
	mut args := ['-nocache', '-b', 'c']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
	}
	run := cmdexec.run(@VEXE, [...args, '-o', binary, 'run', source])
	assert run.exit_code == 0, run.output
	generated := os.read_file('${binary}.c')!
	assert generated.contains('Value main__empty_value;')
	assert generated.contains('Value main__payload_value;')
	assert !generated.contains('const Value main__empty_value = ')
	assert !generated.contains('const Value main__payload_value = ')
}

fn test_sumtype_borrowed_reference_conditionals_preserve_identity() {
	dir := os.join_path(os.vtmp_dir(), 'sumtype_reference_conditional_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, "struct ConditionalRefLeaf {
    value int
}

struct ConditionalRefWrapper {
    target &ConditionalRefSum
}

type ConditionalRefSum = ConditionalRefLeaf | ConditionalRefWrapper

@[noinline]
fn conditional_choose_reference(flag bool, left &ConditionalRefSum, right &ConditionalRefSum) &ConditionalRefSum {
    return if flag { left } else { right }
}

@[noinline]
fn conditional_local_reference(typ &ConditionalRefSum) &ConditionalRefSum {
    clean := if typ is ConditionalRefWrapper { typ.target } else { typ }
    return clean
}

fn conditional_identity(value &ConditionalRefSum) &ConditionalRefSum {
    return value
}

@[noinline]
fn conditional_forward_reference(typ &ConditionalRefSum) &ConditionalRefSum {
    if typ is ConditionalRefWrapper {
        return conditional_identity(typ.target)
    }
    return conditional_identity(typ)
}

@[noinline]
fn conditional_block_reference(flag bool, left &ConditionalRefSum, right &ConditionalRefSum) &ConditionalRefSum {
    clean := if flag {
        assert left is ConditionalRefLeaf
        left
    } else {
        assert right is ConditionalRefLeaf
        right
    }
    return clean
}

@[noinline]
fn conditional_nested_reference(index int, first &ConditionalRefSum, second &ConditionalRefSum, third &ConditionalRefSum) &ConditionalRefSum {
    return if index == 0 { first } else if index == 1 { second } else { third }
}

@[noinline]
fn conditional_explicit_value_control(typ &ConditionalRefSum) ConditionalRefSum {
    return if typ is ConditionalRefWrapper { *typ.target } else { *typ }
}

fn conditional_ref_value(typ &ConditionalRefSum) int {
    if typ is ConditionalRefLeaf {
        return typ.value
    }
    return -1
}

fn main() {
    mut first := ConditionalRefSum(ConditionalRefLeaf{value: 41})
    second := ConditionalRefSum(ConditionalRefLeaf{value: 73})
    third := ConditionalRefSum(ConditionalRefLeaf{value: 89})
    wrapper := ConditionalRefSum(ConditionalRefWrapper{target: &first})
    assert voidptr(conditional_choose_reference(true, &first, &second)) == voidptr(&first)
    assert voidptr(conditional_choose_reference(false, &first, &second)) == voidptr(&second)
    assert voidptr(conditional_local_reference(&first)) == voidptr(&first)
    assert voidptr(conditional_local_reference(&wrapper)) == voidptr(&first)
    assert voidptr(conditional_forward_reference(&first)) == voidptr(&first)
    assert voidptr(conditional_forward_reference(&wrapper)) == voidptr(&first)
    assert voidptr(conditional_block_reference(true, &first, &second)) == voidptr(&first)
    assert voidptr(conditional_block_reference(false, &first, &second)) == voidptr(&second)
    assert voidptr(conditional_nested_reference(0, &first, &second, &third)) == voidptr(&first)
    assert voidptr(conditional_nested_reference(1, &first, &second, &third)) == voidptr(&second)
    assert voidptr(conditional_nested_reference(2, &first, &second, &third)) == voidptr(&third)
    selected := conditional_local_reference(&wrapper)
    copied := conditional_explicit_value_control(&wrapper)
    first = ConditionalRefSum(ConditionalRefLeaf{value: 97})
    assert conditional_ref_value(selected) == 97
    assert conditional_ref_value(conditional_forward_reference(&wrapper)) == 97
    assert conditional_ref_value(&copied) == 41
    assert conditional_ref_value(conditional_choose_reference(false, &first, &second)) == 73
    println('borrowed-reference conditionals ok')
}
")!
	mut args := [@VEXE, '-nocache']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
	}
	result := os.exec([...args, 'run', path])
	assert result.exit_code == 0, result.output
	assert result.output.contains('borrowed-reference conditionals ok'), result.output
}
