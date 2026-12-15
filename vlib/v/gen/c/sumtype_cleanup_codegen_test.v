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
