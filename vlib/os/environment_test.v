import os
import time

fn test_getenv() {
	// VEXE is set by the V builtin test runner
	assert os.getenv('VEXE').len > 0
	assert os.getenv('PATH').len > 0
}

fn test_getenv_opt() {
	assert os.getenv_opt('VEXE') or { '' }.len > 0
}

fn test_setenv() {
	os.setenv('foo', 'bar', true)
	assert os.getenv('foo') == 'bar'
	// `setenv` should not set if `overwrite` is false
	os.setenv('foo', 'bar2', false)
	assert os.getenv('foo') == 'bar'
	// `setenv` should overwrite if `overwrite` is true
	os.setenv('foo', 'bar2', true)
	assert os.getenv('foo') == 'bar2'
	assert os.getenv_opt('foo') or { '' } == 'bar2'
}

fn test_unsetenv() {
	os.setenv('foo', 'bar', true)
	os.unsetenv('foo')
	assert os.getenv('foo') == ''
}

fn test_environ() {
	os.setenv('myvar1', 'bar1', true)
	os.setenv('myvar2', 'bar2', true)
	assert os.getenv('myvar1') == 'bar1'
	assert os.getenv('myvar2') == 'bar2'
	assert os.getenv('myvar_not_defined') == ''
	all := os.environ()
	assert all['myvar1'] == 'bar1'
	assert all['myvar2'] == 'bar2'
	assert all['myvar_not_defined'] == ''
}

fn test_setenv_var_not_exists() {
	key := time.new(time.now()).unix()
	os.setenv('foo${key}', 'bar', false)
	assert os.getenv('foo${key}') == 'bar'
}

fn test_getenv_empty_var() {
	key := time.new(time.now()).unix()
	os.setenv('empty${key}', '""', false)
	assert os.getenv('empty${key}') == '""'
}

fn test_setenv_without_overwrite_keeps_the_value_and_succeeds() {
	name := 'V_TEST_SETENV_KEEP_${os.getpid()}'
	defer { os.unsetenv(name) }
	assert os.setenv(name, 'first', true) == 0
	assert os.setenv(name, 'second', false) == 0
	assert os.getenv(name) == 'first'
}

fn test_environ_non_ascii() {
	os.setenv('Büro', 'gebäude', false)
	assert os.getenv('Büro') == 'gebäude'
	os.setenv('Büro', 'gebäudehaus', true)
	assert os.getenv('Büro') == 'gebäudehaus'
	os.setenv('Büro', 'gebäudehaus in der Straße', true)
	assert os.getenv('Büro') == 'gebäudehaus in der Straße'
	os.unsetenv('Büro')
	assert os.getenv('Büro') == ''

	os.setenv('한국어', '초보자를 위한', false)
	assert os.getenv('한국어') == '초보자를 위한'
	os.unsetenv('한국어')
	assert os.getenv('한국어') == ''
}

fn test_environment_mutation_round_trip() {
	suffix := '${time.now().unix_nano()}'
	key := 'VLIBC_ENV_ROUNDTRIP_${suffix}'
	inherited := 'VLIBC_ENV_INHERITED_${suffix}'

	// Seed an inherited-style value through the same live table the reads use.
	assert os.setenv(inherited, 'from-parent', true) == 0
	assert os.getenv(inherited) == 'from-parent'
	assert os.getenv_opt(inherited) or { '' } == 'from-parent'
	assert os.environ()[inherited] == 'from-parent'

	// set: every read path must see the new value
	assert os.setenv(key, 'value', true) == 0
	assert os.getenv(key) == 'value'
	assert os.getenv_opt(key) or { '' } == 'value'
	assert os.environ()[key] == 'value'

	// overwrite: every read path must see the replacement
	assert os.setenv(key, 'overwritten', true) == 0
	assert os.getenv(key) == 'overwritten'
	assert os.getenv_opt(key) or { '' } == 'overwritten'
	assert os.environ()[key] == 'overwritten'

	// overwrite a pre-existing value
	assert os.setenv(inherited, 'replaced', true) == 0
	assert os.getenv(inherited) == 'replaced'
	assert os.getenv_opt(inherited) or { '' } == 'replaced'
	assert os.environ()[inherited] == 'replaced'

	// unset: every read path must see the variable gone
	assert os.unsetenv(key) == 0
	assert os.unsetenv(inherited) == 0
	assert os.getenv(key) == ''
	assert os.getenv_opt(key) or { '<unset>' } == '<unset>'
	assert os.environ()[key] == ''
	assert os.getenv(inherited) == ''
	assert os.getenv_opt(inherited) or { '<unset>' } == '<unset>'
	assert os.environ()[inherited] == ''
}

const args_cut_probe = '--vtest-os-args-cut'

fn testsuite_begin() {
	if os.args.len == 6 && os.args[1] == args_cut_probe {
		first := os.args[0]
		assert os.args_after(first) == os.args
		assert os.args_before(first) == [first]
		assert os.args_after('cut') == [first, 'keep', 'cut', 'tail']
		assert os.args_before('cut') == [first, args_cut_probe]
		exit(0)
	}
}

fn test_args_after_and_before_cut_at_the_first_argument() {
	result := os.exec([os.executable(), args_cut_probe, 'cut', 'keep', 'cut', 'tail'])
	assert result.exit_code == 0, result.output
}

fn test_args_after_and_before_keep_args_when_the_word_is_absent() {
	absent := 'a-word-that-is-not-part-of-the-process-argv'
	assert absent !in os.args
	assert os.args_after(absent) == os.args
	assert os.args_before(absent) == os.args
}
