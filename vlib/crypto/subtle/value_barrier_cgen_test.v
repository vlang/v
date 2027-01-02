import os

// The flags of the build whose C is compared with the saved text.
const saved_c_flags = ['-os', 'linux', '-arch', 'amd64', '-cc', 'gcc']

// The functions whose C definitions are compared, in the order of the saved text.
const saved_c_names = ['constant_time_byte_eq', 'constant_time_compare', 'constant_time_copy',
	'constant_time_eq', 'constant_time_less_or_eq', 'constant_time_select', 'value_barrier']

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

// string_number_masked looks at the first `(_s` in `line`. When digits and then `)` follow it,
// it returns `line` with those digits changed to `N`; otherwise it returns `line` itself.
fn string_number_masked(line string) string {
	start := line.index('(_s') or { return line }
	mut end := start + 3
	for end < line.len && line[end].is_digit() {
		end++
	}
	if end == start + 3 || end == line.len || line[end] != `)` {
		return line
	}
	return line[..start + 3] + 'N' + line[end..]
}

fn generated_c(flags []string) string {
	return generated_c_of('value_barrier_cgen.vv', flags)
}

// generated_c_of returns the C that the compiler under test prints for a file in `testdata`.
fn generated_c_of(fixture string, flags []string) string {
	src := os.join_path(@DIR, 'testdata', fixture)
	mut args := flags.clone()
	args << ['-o', '-', src]
	res := run_compiler(args)
	assert res.exit_code == 0, res.output
	return res.output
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

// test_string_number_masked runs string_number_masked on written lines and compares what it
// returns.
fn test_string_number_masked() {
	assert string_number_masked('\t\tv_panic(_s346);') == '\t\tv_panic(_sN);'
	assert string_number_masked('f(_s7)') == 'f(_sN)'
	for line in ['', 'x = 1;', 'f(_s);', 'f(_s12x);', 'f(_stuff);', 'f(_sum) + g(_s12)', 'f(_s12',
		'f(a, _s12);', 'g_s12);'] {
		assert string_number_masked(line) == line, line
	}
}

// test_helper_definitions_match_the_saved_c generates the C of the fixture with the flags in
// `saved_c_flags`, once as they are and once with `-prod` before them, and compares the
// definitions of the functions in `saved_c_names`, line by line, with
// `testdata/value_barrier_cgen.expected`. Each definition is followed by an empty line, and
// each line goes through string_number_masked.
fn test_helper_definitions_match_the_saved_c() ! {
	saved := os.read_file(os.join_path(@DIR, 'testdata', 'value_barrier_cgen.expected'))!.split_into_lines()
	for more in [[]string{}, ['-prod']] {
		mut flags := more.clone()
		flags << saved_c_flags
		c := generated_c(flags)
		mut got := []string{}
		for name in saved_c_names {
			got << c_definition(c, 'subtle__${name}').map(string_number_masked(it))
			got << ''
		}
		assert first_difference(got, saved) == '', more.str()
	}
}

// test_barrier_is_a_volatile_store_and_load checks the generated C of the barrier for each row
// of flags below. Its body is `volatile u64 r = x;` and `return r;`. Its definition starts with
// `V_NOINLINE`, or with `__declspec(noinline)` when the flags name msvc.
fn test_barrier_is_a_volatile_store_and_load() {
	rows := [
		['-cc', 'gcc'],
		['-cc', 'clang'],
		['-cc', 'tcc'],
		['-prod', '-cc', 'gcc'],
		['-prod', '-cc', 'clang'],
		['-arch', 'i386', '-cc', 'gcc'],
		['-arch', 'arm64', '-os', 'linux', '-cc', 'gcc'],
		['-arch', 'amd64', '-os', 'windows', '-cc', 'gcc'],
		['-arch', 'amd64', '-os', 'windows', '-cc', 'msvc'],
		['-os', 'cross', '-arch', 'amd64'],
		['-os', 'cross', '-arch', 'arm64'],
	]
	for flags in rows {
		c := generated_c(flags)
		never_inlined := if 'msvc' in flags { '__declspec(noinline)' } else { 'V_NOINLINE' }
		assert c_definition(c, 'subtle__value_barrier') == [
			'${never_inlined} u64 subtle__value_barrier(u64 x) {',
			'\tvolatile u64 r = x;',
			'\treturn r;',
			'}',
		], flags.str()
	}
}

// test_helpers_run_at_compile_time generates the C of a program that calls constant_time_eq,
// constant_time_select, constant_time_less_or_eq and constant_time_compare in `$comptime`, and
// checks the values the compiler worked out for them.
fn test_helpers_run_at_compile_time() {
	for flags in [['-cc', 'gcc'], ['-cc', 'tcc'], ['-prod', '-cc', 'clang'], ['-os', 'cross']] {
		c := generated_c_of('comptime_helpers.vv', flags)
		for value in ['main__same (0)', 'main__picked (10)', 'main__ordered (1)', 'main__bytes_same (1)'] {
			assert c.contains('#define ${value}\n'), '${flags}: no `#define ${value}`'
		}
	}
}

// test_fixture_passes_the_ownership_check generates the C of the fixture with `-ownership` and
// checks that the compiler exits with 0.
fn test_fixture_passes_the_ownership_check() {
	generated_c(['-ownership', '-cc', 'gcc'])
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
