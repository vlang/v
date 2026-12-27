module mldsa

import os

// reduce_once_reference is the reduction written with a branch, for comparing values only.
fn reduce_once_reference(a u32) u32 {
	return if a >= q { a - q } else { a }
}

fn test_field_reduce_once_values() {
	for a in [u32(0), 1, q - 1, q, q + 1, 2 * q - 1, 2 * q, 2 * q + 1, 0x7fff_ffff, 0x8000_0000,
		0x8000_0000 + q - 1, 0x8000_0000 + q, 0xffff_fffe, 0xffff_ffff] {
		assert u32(field_reduce_once(a)) == reduce_once_reference(a), 'a = ${a}'
	}
	// The first 512 multiples of q, from 0: each with the two values after it and, from q on,
	// the two before it.
	for k in u32(0) .. 512 {
		base := k * q
		for delta in u32(0) .. 3 {
			assert u32(field_reduce_once(base + delta)) == reduce_once_reference(base + delta)
			if base >= 2 {
				assert u32(field_reduce_once(base - delta)) == reduce_once_reference(base - delta)
			}
		}
	}
}

fn test_ct_select_values() {
	for a in [i32(-5), -1, 0, 1, 7, i32(q / 2), i32(q / 2) + 1, i32(q) - 1] {
		for b in [i32(-5), -1, 0, 1, 7, i32(q / 2), i32(q) - 1] {
			leq := if a <= b { i32(11) } else { i32(22) }
			assert ct_select_leq(a, b, 11, 22) == leq, '${a} <= ${b}'
			if a >= 0 && b >= 0 {
				eq := if a == b { u32(11) } else { u32(22) }
				assert ct_select_eq(u32(a), u32(b), 11, 22) == eq, '${a} == ${b}'
			}
		}
		abs := if a < 0 { u32(-a) } else { u32(a) }
		assert ct_abs(a) == abs, 'abs ${a}'
	}
}

// c_definition returns the lines of the definition of the C function `name` in the generated
// C `c`: from the line that starts in column 0, holds ` name(` and ends in `{`, to the first
// line after it that is `}`, both included. It returns no lines when there is no such pair.
fn c_definition(c string, name string) []string {
	lines := c.split_into_lines()
	for i, line in lines {
		if line == '' || line[0] in [` `, `\t`] || !line.ends_with('{') || !line.contains(' ${name}(') {
			continue
		}
		for j in i + 1 .. lines.len {
			if lines[j] == '}' {
				return lines[i..j + 1]
			}
		}
	}
	return []string{}
}

// first_difference returns '' when `got` and `saved` hold the same lines. Otherwise it returns a
// sentence about the first line that differs, or the first line that only one of them holds.
fn first_difference(got []string, saved []string) string {
	for i, line in got {
		if i >= saved.len {
			return 'line ${i + 1} is not in the saved text: ${line}'
		}
		if line != saved[i] {
			return 'line ${i + 1} is `${line}`, the saved text has `${saved[i]}`'
		}
	}
	if saved.len > got.len {
		return 'line ${got.len + 1} is only in the saved text: ${saved[got.len]}'
	}
	return ''
}

// test_first_difference runs first_difference on lists written here and compares what it
// returns.
fn test_first_difference() {
	assert first_difference([]string{}, []string{}) == ''
	assert first_difference(['a', 'b'], ['a', 'b']) == ''
	assert first_difference(['a', 'b'], ['a', 'c']) == 'line 2 is `b`, the saved text has `c`'
	assert first_difference(['a', 'b', 'x'], ['a', 'b']) == 'line 3 is not in the saved text: x'
	assert first_difference(['a', 'b'], ['a', 'b', 'y']) == 'line 3 is only in the saved text: y'
}

// test_c_definition runs c_definition on C written here and compares what it returns.
fn test_c_definition() {
	c := [
		'u64 m__f(u64 x);',
		'u64 m__f_other(u64 x) {',
		'\treturn m__f(x);',
		'}',
		'',
		'V_NOINLINE u64 m__f(u64 x) {',
		'\tif (x) {',
		'\t\treturn m__g(',
		'\t\t\tx);',
		'\t}',
		'\treturn x;',
		'}',
		'u64 m__loop(u64 x) {',
		'\tfor (u64 i = 0; i < m__n(x); i++) {',
		'\t\tx++;',
		'\t}',
		'\treturn x;',
		'}',
		'u64 other_m__h(u64 x) {',
		'\treturn x;',
		'}',
		'u64 m__open(u64 x) {',
		'\treturn x;',
	].join('\n')
	assert c_definition(c, 'm__f') == ['V_NOINLINE u64 m__f(u64 x) {', '\tif (x) {', '\t\treturn m__g(',
		'\t\t\tx);', '\t}', '\treturn x;', '}']
	assert c_definition(c, 'm__f_other') == ['u64 m__f_other(u64 x) {', '\treturn m__f(x);', '}']
	// A name that is only called, also in an indented line that ends in `{`; a name that is only
	// the end of another name; a name that is not there; and a definition that is not closed.
	assert c_definition(c, 'm__g') == []string{}
	assert c_definition(c, 'm__n') == []string{}
	assert c_definition(c, 'm__h') == []string{}
	assert c_definition(c, 'm__none') == []string{}
	assert c_definition(c, 'm__open') == []string{}
	// Lines that end in `\r\n` give the same lines.
	assert c_definition(c.replace('\n', '\r\n'), 'm__f_other') == [
		'u64 m__f_other(u64 x) {',
		'\treturn m__f(x);',
		'}',
	]
}

// test_secret_choices_match_the_saved_c generates the C of the fixture for Linux on amd64
// with `-cc gcc`, once without more flags and once with `-prod`, and compares the definitions
// of ct_abs, ct_select_eq, ct_select_leq, field_centered_mod, field_infinity_norm and
// field_reduce_once, line by line, with `testdata/field_reduce_cgen.expected`. Each definition
// is followed by an empty line.
fn test_secret_choices_match_the_saved_c() ! {
	src := os.join_path(@DIR, 'testdata', 'field_reduce_cgen.vv')
	saved := os.read_file(os.join_path(@DIR, 'testdata', 'field_reduce_cgen.expected'))!.split_into_lines()
	for more in [[]string{}, ['-prod']] {
		mut args := more.clone()
		args << ['-os', 'linux', '-arch', 'amd64', '-cc', 'gcc', '-o', '-', src]
		res := run_compiler(args)
		assert res.exit_code == 0, res.output
		mut got := []string{}
		for name in ['ct_abs', 'ct_select_eq', 'ct_select_leq', 'field_centered_mod',
			'field_infinity_norm', 'field_reduce_once'] {
			got << c_definition(res.output, 'mldsa__${name}')
			got << ''
		}
		assert first_difference(got, saved) == '', more.str()
	}
}

// run_compiler starts the compiler under test with `args`, after removing VFLAGS, CFLAGS and
// LDFLAGS from the environment.
fn run_compiler(args []string) os.Result {
	os.unsetenv('VFLAGS')
	os.unsetenv('CFLAGS')
	os.unsetenv('LDFLAGS')
	mut cmd := [@VEXE]
	cmd << args
	return os.exec(cmd)
}

// test_run_compiler_hides_the_callers_flags sets the three variables, runs a program through
// run_compiler, and checks that the program prints all three as empty.
fn test_run_compiler_hides_the_callers_flags() ! {
	src := os.join_path(os.vtmp_dir(), 'run_compiler_flags_${os.getpid()}.v')
	os.write_file(src, "import os\n\nprintln('[' + os.getenv('VFLAGS') + '|' + os.getenv('CFLAGS') + '|' + os.getenv('LDFLAGS') + ']')\n")!
	defer {
		os.rm(src) or {}
	}
	os.setenv('VFLAGS', '-d set_by_the_test', true)
	os.setenv('CFLAGS', '-DSET_BY_THE_TEST', true)
	os.setenv('LDFLAGS', '-L/set_by_the_test', true)
	res := run_compiler(['run', src])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '[||]'
}
