import os

// A backed enum (`enum E as u8`) is stored in its backing type, also as the element of an
// array, fixed array or map. The assert failure message stringifies such values with its
// own helpers, which must read the elements with that type, not as a 4 byte `int`.
enum Small as u8 {
	a
	b
	c
}

enum Wide as u64 {
	lo = 1
	hi = 0x1_0000_0000
}

fn test_backed_enum_collections_str() {
	small := [Small.a, .b, .c]!
	assert '${small}' == '[a, b, c]'
	assert small.str() == '[a, b, c]'
	wide := [Wide.hi, .lo]!
	assert '${wide}' == '[hi, lo]'
	nested := [[Small.b, .c]!, [Small.a, .b]!]!
	assert '${nested}' == '[[b, c], [a, b]]'
	rows := [[Small.c, .b]!]
	assert '${rows}' == '[[c, b]]'
	by_key := {
		Small.c: [Small.b, .a]!
	}
	assert '${by_key}' == '{c: [b, a]}'
}

const enum_decls = 'enum Small as u8 {
	a
	b
	c
}

enum Wide as u64 {
	lo = 1
	hi = 0x1_0000_0000
}
'

// The elements of these were read as `int`s: the messages showed other enum values.
const flat_checks = '
@[assert_continues]
fn check_flat() {
	small := [Small.a, .b, .c]!
	assert small == [Small.c, .b, .a]!
	wide := [Wide.hi, .lo]!
	assert wide == [Wide.lo, .hi]!
	shared sh := [Small.c, .b]!
	rlock sh {
		assert sh == [Small.a, .a]!
	}
}
'

// These named an undeclared `Array_fixed_int_2` element type: the C did not compile.
const nested_checks = '
@[assert_continues]
fn check_nested() {
	nested := [[Small.b, .c]!, [Small.a, .b]!]!
	assert nested == [[Small.a, .a]!, [Small.c, .c]!]!
	rows := [[Small.c, .b]!]
	assert rows == [[Small.a, .a]!]
	by_key := {
		Small.c: [Small.b, .a]!
	}
	assert by_key == {
		Small.a: [Small.a, .a]!
	}
}
'

fn test_backed_enum_fixed_arrays_in_assert_messages() ! {
	path := os.join_path(os.vtmp_dir(), 'v3_backed_enum_assert_${os.getpid()}.v')
	defer {
		os.rm(path) or {}
	}
	os.write_file(path, enum_decls + flat_checks + nested_checks + '
fn main() {
	check_flat()
	check_nested()
}
')!
	mut args := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// Match the Ubuntu shard's GC mode.
			args << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' {
			args << '-glibc'
		}
	}
	args << ['run', path]
	result := os.exec(args)
	assert result.exit_code == 0, result.output
	for line in [
		'left value: small = [a, b, c]',
		'right value: [Small.c, .b, .a]! = [c, b, a]',
		'left value: wide = [hi, lo]',
		'right value: [Wide.lo, .hi]! = [lo, hi]',
		'left value: sh = [c, b]',
		'right value: [Small.a, .a]! = [a, a]',
		'left value: nested = [[b, c], [a, b]]',
		'right value: [[Small.a, .a]!, [Small.c, .c]!]! = [[a, a], [c, c]]',
		'left value: rows = [[c, b]]',
		'right value: [[Small.a, .a]!] = [[a, a]]',
		'left value: by_key = {c: [b, a]}',
	] {
		assert result.output.contains(line), result.output
	}
}
