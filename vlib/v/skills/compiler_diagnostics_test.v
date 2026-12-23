import os

// v-testing's SKILL.md says which asserts get the "a `-prod` build drops it" notice: a channel
// receive in every build, a call that modifies its receiver or takes a `mut` argument under
// `-prod` as well, and nothing for an operand that is only read for its type.
const skill_assert_source = "
fn bump(mut a []int) bool {
	a << 1
	return true
}

fn main() {
	ch := chan int{cap: 1}
	ch <- 1
	assert <-ch == 1
	mut values := [1, 2, 3]
	assert values.pop() == 3
	assert bump(mut values)
	empty := chan int{}
	assert typeof(<-empty).name == 'int'
	assert sizeof(<-empty) == sizeof(int)
	got := values.len
	assert got == 3
}
"

fn test_assert_skill_claim_in_default_and_prod_builds() {
	root := os.join_path(os.vtmp_dir(), 'skill_assert_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, skill_assert_source.trim_left('\n')) or { panic(err) }
	prod_check := spawn os.exec([@VEXE, '-prod', '-check', source])
	ordinary := os.exec([@VEXE, '-check', source])
	prod := prod_check.wait()
	assert ordinary.exit_code == 0, ordinary.output
	notices := ordinary.output.split_into_lines().filter(it.contains('notice: assert contains'))
	assert notices.len == 1, notices.join('\n')
	assert notices[0].contains('a channel receive')
	assert notices[0].contains(':9:'), notices[0]

	assert prod.exit_code == 0, prod.output
	prod_notices := prod.output.split_into_lines().filter(it.contains('notice: assert contains'))
	assert prod_notices.len == 3, prod_notices.join('\n')
	assert prod_notices[0].contains('a channel receive')
	assert prod_notices[1].contains('a call that modifies its receiver')
	assert prod_notices[2].contains('a call with a `mut` argument')
}

// Keep the empty directory warning in v-workflow/references/FLAGS.md accurate.
fn test_empty_directory_check() {
	dir := os.join_path(os.vtmp_dir(), 'skill_empty_directory_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	flags := ['-check', '-W', '-prod']
	mut checks := []thread os.Result{}
	for flag in flags {
		mut args := [@VEXE, '-nocache', '-nocolor', '-check']
		if flag != '-check' {
			args << flag
		}
		args << dir
		checks << spawn os.exec(args)
	}
	for i, result in checks.wait() {
		flag := flags[i]
		severity := if flag == '-check' { 'warning' } else { 'error' }
		assert result.exit_code == int(flag != '-check'), result.output
		assert result.output.contains('${severity}: no V source files were found in directory'), result.output
		assert !result.output.contains('will be built'), result.output
	}
}

// SUMTYPES.md promises the missing-else diagnostic for both complete and
// partial matches on an external non-exhaustive enum.
fn test_non_exhaustive_enum_skill_diagnostic() {
	fixture := os.join_path(@VEXEROOT, 'vlib', 'v', 'checker', 'tests', 'modules',
		'non_exhaustive_enum_external_err', 'main.v')
	result := os.exec([@VEXE, '-check', fixture])
	assert result.exit_code != 0, result.output
	assert result.output.count('error: match on non-exhaustive `Status` from module `amod` must include `else {}`') == 2, result.output
	assert !result.output.contains('error: match must be exhaustive'), result.output
}
