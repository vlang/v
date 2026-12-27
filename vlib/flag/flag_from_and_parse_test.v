import flag

const some_args_1 = ['--mix', '-m', 'ok', '-d', 'one', '--test=abc', '-d', 'two', '/path/to/a',
	'path/to/b']

struct UsingConfig {
	am       string         @[only: m]
	def_test string = 'def' @[long: test; short: t]
	device   []string       @[short: d]
	paths    []string       @[tail]
mut:
	amount   int = 1
	mix      bool
	mix_hard bool = true
}

fn test_using() {
	mut config := UsingConfig{
		mix_hard: false
		amount:   8
	}

	config, _ = flag.using[UsingConfig](config, some_args_1)!
	assert config.mix
	assert config.mix_hard == false
	assert config.am == 'ok'
	assert config.def_test == 'abc'
	assert config.device[0] == 'one'
	assert config.device[1] == 'two'
	assert config.amount == 8
	assert config.paths.len == 2
	assert config.paths[0] == '/path/to/a'
	assert config.paths[1] == 'path/to/b'

	config.mix = false // is changed to true via `--mix`
	config.mix_hard = true // should be kept as `true`, since no flags changed it
	config.amount = 888

	config2, _ := flag.using[UsingConfig](config, some_args_1)!
	assert config2.mix
	assert config2.mix_hard
	assert config2.am == 'ok'
	assert config2.def_test == 'abc'
	assert config2.device[0] == 'one'
	assert config2.device[1] == 'two'
	assert config2.device[2] == 'one' // `config` already had items pushed from `some_args_1` so this grows when using `using[T](struct,...)`
	assert config2.device[3] == 'two'
	assert config2.device.len == 4
	assert config2.amount == 888
	assert config2.paths.len == 4
	assert config2.paths[0] == '/path/to/a'
	assert config2.paths[1] == 'path/to/b'
	assert config2.paths[2] == '/path/to/a'
	assert config2.paths[3] == 'path/to/b'
}

pub struct Options {
pub:
	verbosity  int
	dump_usage bool
pub mut:
	additional_args []string
	archs           []string
	v_flags         []string
	api_level       string
}

fn test_flag_parse() {
	args := ['/my/app', '-v', '3', '-f', '-d sdl_memory_no_gc', '-f', '-d shy_use_wren', '--api',
		'21', '--archs', 'arm64-v8a', '/path/to/input.v']

	mut fp := flag.new_flag_parser(args)
	fp.application('bug')
	fp.version('0.2.0')
	fp.description('bugged')
	fp.arguments_description('not important')

	fp.skip_executable()

	mut opt := Options{
		v_flags:    fp.string_multi('flag', `f`, 'Additional flags for the V compiler')
		archs:      fp.string('archs', 0, 'arm64-v8a,armeabi-v7a,x86,x86_64',
			'Comma separated string with any of archs').split(',')
		dump_usage: fp.bool('help', `h`, false, 'Show this help message and exit')
		verbosity:  fp.int_opt('verbosity', `v`, 'Verbosity level 1-3') or { 0 }
		api_level:  fp.string('api', 0, '21', 'Android API level to use (--list-apis)')
	}

	opt.additional_args = fp.finalize() or { panic(err) }

	assert opt.v_flags[0] == '-d sdl_memory_no_gc'
	assert opt.v_flags[1] == '-d shy_use_wren' // looks like the builtin support for `-h` eats the "h" in this flag
	assert opt.dump_usage == false
}

fn test_stop_on_first_non_flag_issue_30699_repro() {
	mut fp := flag.new_flag_parser(['flg', 'pos1', '--b'])
	fp.skip_executable()
	fp.stop_on_first_non_flag()
	b := fp.bool('b', `b`, false, '', flag.FlagConfig{})
	rest := fp.finalize()!
	assert !b
	assert rest == ['pos1', '--b']
}

fn test_default_behavior_preserved_without_stop_on_first_non_flag() {
	mut fp := flag.new_flag_parser(['flg', 'pos1', '--b'])
	fp.skip_executable()
	b := fp.bool('b', `b`, false, '', flag.FlagConfig{})
	rest := fp.finalize()!
	assert b
	assert rest == ['pos1']
}

fn test_flags_before_positional_parsed_and_after_ignored() {
	mut fp := flag.new_flag_parser(['flg', '--a', '-n', '42', 'pos1', '--b', '-x', 'ignored'])
	fp.skip_executable()
	fp.stop_on_first_non_flag('-n', '-x')
	a := fp.bool('a', `a`, false, '')
	n := fp.int('n', `n`, 0, '')
	b := fp.bool('b', `b`, false, '')
	x := fp.string('x', `x`, '', '')
	rest := fp.finalize()!
	assert a
	assert n == 42
	assert !b
	assert x == ''
	assert rest == ['pos1', '--b', '-x', 'ignored']
}

fn test_single_dash_treated_as_non_flag() {
	mut fp := flag.new_flag_parser(['flg', '-', '--b'])
	fp.skip_executable()
	fp.stop_on_first_non_flag()
	b := fp.bool('b', `b`, false, '')
	rest := fp.finalize()!
	assert !b
	assert rest == ['-', '--b']
}

fn test_unknown_flag_before_first_non_flag_errors() {
	mut fp := flag.new_flag_parser(['flg', '--unknown', 'pos1', '--b'])
	fp.skip_executable()
	fp.stop_on_first_non_flag()
	b := fp.bool('b', `b`, false, '')
	if _ := fp.finalize() {
		assert false
	} else {
		assert err.msg().contains('Unknown flag `--unknown`')
	}
	assert !b
}

fn test_string_flag_with_equal_sign() {
	mut fp := flag.new_flag_parser(['flg', '--s=hello', 'pos1', '--b'])
	fp.skip_executable()
	fp.stop_on_first_non_flag()
	s := fp.string('s', `s`, '', '')
	b := fp.bool('b', `b`, false, '')
	rest := fp.finalize()!
	assert s == 'hello'
	assert !b
	assert rest == ['pos1', '--b']
}

fn test_multiple_positionals_and_multiple_flags_after() {
	mut fp := flag.new_flag_parser(['flg', 'pos1', 'pos2', '--b', '-s', 'test'])
	fp.skip_executable()
	fp.stop_on_first_non_flag()
	b := fp.bool('b', `b`, false, '')
	s := fp.string('s', `s`, '', '')
	rest := fp.finalize()!
	assert !b
	assert s == ''
	assert rest == ['pos1', 'pos2', '--b', '-s', 'test']
}

fn test_dashdash_terminator_with_stop_on_first_non_flag() {
	mut fp := flag.new_flag_parser(['flg', '--a', '--', 'pos1', '--b'])
	fp.skip_executable()
	fp.stop_on_first_non_flag()
	a := fp.bool('a', `a`, false, '')
	b := fp.bool('b', `b`, false, '')
	rest := fp.finalize()!
	assert a
	assert !b
	assert rest == ['pos1', '--b']
}

fn test_value_flags_do_not_depend_on_getter_order() {
	for bool_first in [true, false] {
		mut fp := flag.new_flag_parser(['app', '--number', '42', '--enabled', 'item', '--enabled'])
		fp.skip_executable()
		fp.stop_on_first_non_flag('--number')
		mut enabled := false
		mut number := 0
		if bool_first {
			enabled = fp.bool('enabled', 0, false, '')
			number = fp.int('number', 0, 0, '')
		} else {
			number = fp.int('number', 0, 0, '')
			enabled = fp.bool('enabled', 0, false, '')
		}
		assert enabled
		assert number == 42
		assert fp.finalize()! == ['item', '--enabled']
	}
}

fn test_boolean_before_positional_is_not_a_value_option() {
	mut fp := flag.new_flag_parser(['app', '--enabled', 'item', '--number', '42'])
	fp.skip_executable()
	fp.stop_on_first_non_flag('--number')
	assert fp.int('number', 0, 0, '') == 0
	assert fp.bool('enabled', 0, false, '')
	assert fp.finalize()! == ['item', '--number', '42']
}

fn test_value_options_preserve_empty_and_dash_values() {
	for value in ['', '-', '-42', 'false'] {
		mut fp := flag.new_flag_parser(['app', '-s', value, '--enabled', 'item'])
		fp.skip_executable()
		fp.stop_on_first_non_flag('--string', '-s')
		assert fp.bool('enabled', 0, false, '')
		assert fp.string('string', `s`, '', '') == value
		assert fp.finalize()! == ['item']
	}
}

fn test_dashdash_after_positional_is_preserved() {
	mut fp := flag.new_flag_parser(['app', 'item', '--', '--enabled'])
	fp.skip_executable()
	fp.stop_on_first_non_flag()
	assert !fp.bool('enabled', 0, false, '')
	assert fp.finalize()! == ['item', '--', '--enabled']
}

fn test_explicit_boolean_value_before_positional() {
	mut fp := flag.new_flag_parser(['app', '--enabled', 'false', '--number', '42', 'item'])
	fp.skip_executable()
	fp.stop_on_first_non_flag('--number')
	assert fp.int('number', 0, 0, '') == 42
	assert !fp.bool('enabled', 0, true, '')
	assert fp.finalize()! == ['item']
}

fn test_boolean_cluster_leaves_following_word_positional() {
	mut fp := flag.new_flag_parser(['app', '-ab', 'false', '--enabled'])
	fp.skip_executable()
	fp.stop_on_first_non_flag()
	assert !fp.bool('enabled', 0, false, '')
	assert fp.bool('a', `a`, false, '')
	assert fp.bool('b', `b`, false, '')
	assert fp.finalize()! == ['false', '--enabled']
}

fn finalize_error(mut fp flag.FlagParser) string {
	rest := fp.finalize() or { return err.msg() }
	return 'no error, rest: ${rest}'
}

fn test_int_flag_with_a_non_integer_value_fails_in_finalize() {
	mut fp := flag.new_flag_parser(['flg', '--n', 'abc'])
	fp.skip_executable()
	n := fp.int('n', `n`, 7, '')
	assert n == 7
	assert finalize_error(mut fp) == 'Invalid value `abc` for flag `--n`: expected an integer'
}

fn test_int_flag_with_trailing_garbage_fails_in_finalize() {
	mut fp := flag.new_flag_parser(['-n', '42abc'])
	fp.int('n', `n`, 0, '')
	assert finalize_error(mut fp) == 'Invalid value `42abc` for flag `--n`: expected an integer'
}

fn test_int_flag_that_overflows_fails_in_finalize() {
	mut fp := flag.new_flag_parser(['--n=99999999999999999999'])
	n := fp.int('n', `n`, 0, '')
	assert n == 0
	assert finalize_error(mut fp) == 'Invalid value `99999999999999999999` for flag `--n`: out of range for int'
}

fn test_int_flag_accepts_the_whole_int_range() {
	max := max_int.str()
	min := min_int.str()
	mut fp := flag.new_flag_parser(['--max', max, '--min=${min}'])
	assert fp.int('max', 0, 0, '') == max_int
	assert fp.int('min', 0, 0, '') == min_int
	assert fp.finalize()! == []
	// one past the largest `int` (64 bits on 64-bit targets), is out of range
	too_big := (u64(max_int) + 1).str()
	mut fp2 := flag.new_flag_parser(['--n', too_big])
	fp2.int('n', 0, 0, '')
	assert finalize_error(mut fp2) == 'Invalid value `${too_big}` for flag `--n`: out of range for int'
}

fn test_int_flag_still_accepts_what_string_int_accepts() {
	mut fp := flag.new_flag_parser(['-a', '42', '--b=-7', '--c', '0x10', '--d=1_000', '--e', '010',
		'--f=+3', '--g', '0b101', '--h=0o17'])
	assert fp.int('a_int', `a`, 0, '') == 42
	assert fp.int('b', 0, 0, '') == -7
	assert fp.int('c', 0, 0, '') == 16
	assert fp.int('d', 0, 0, '') == 1000
	assert fp.int('e', 0, 0, '') == 10
	assert fp.int('f', 0, 0, '') == 3
	assert fp.int('g', 0, 0, '') == 5
	assert fp.int('h', 0, 0, '') == 15
	assert fp.finalize()! == []
}

fn test_int_opt_returns_the_error_and_finalize_fails_too() {
	mut fp := flag.new_flag_parser(['--n', 'abc'])
	if n := fp.int_opt('n', 0, '') {
		assert false, 'expected an error, got ${n}'
	} else {
		assert err.msg() == 'Invalid value `abc` for flag `--n`: expected an integer'
	}
	assert finalize_error(mut fp) == 'Invalid value `abc` for flag `--n`: expected an integer'
}

fn test_int_val_with_an_option_default_returns_none_and_finalize_fails() {
	mut fp := flag.new_flag_parser(['--n', 'abc'])
	assert fp.int_val('n', 0, ?int(none), '') == none
	assert finalize_error(mut fp) == 'Invalid value `abc` for flag `--n`: expected an integer'
}

fn test_int_multi_leaves_out_invalid_values_and_finalize_fails() {
	mut fp := flag.new_flag_parser(['-n', '1', '-n', 'x', '-n', '3'])
	assert fp.int_multi('num', `n`, '') == [1, 3]
	assert finalize_error(mut fp) == 'Invalid value `x` for flag `--num`: expected an integer'
}

fn test_float_flag_with_a_non_number_value_fails_in_finalize() {
	mut fp := flag.new_flag_parser(['flg', '--f', 'xyz'])
	fp.skip_executable()
	f := fp.float('f', `f`, 1.5, '')
	assert f == 1.5
	assert finalize_error(mut fp) == 'Invalid value `xyz` for flag `--f`: expected a number'
}

fn test_float_flag_with_trailing_garbage_or_overflow_fails_in_finalize() {
	mut fp := flag.new_flag_parser(['--f=2.5x'])
	fp.float('f', 0, 0.0, '')
	assert finalize_error(mut fp) == 'Invalid value `2.5x` for flag `--f`: expected a number'
	mut fp2 := flag.new_flag_parser(['--f=1e400'])
	fp2.float('f', 0, 0.0, '')
	assert finalize_error(mut fp2) == 'Invalid value `1e400` for flag `--f`: out of range for f64'
}

fn test_float_flags_still_accept_valid_numbers() {
	mut fp := flag.new_flag_parser(['--a=2.5', '--b', '-1e3', '-c', '.5', '--d', '7'])
	assert fp.float('a', 0, 0.0, '') == 2.5
	assert fp.float('b', 0, 0.0, '') == -1000.0
	assert fp.float('c_float', `c`, 0.0, '') == 0.5
	assert fp.float_opt('d', 0, '')! == 7.0
	assert fp.finalize()! == []
}

fn test_float_opt_and_float_multi_report_invalid_values() {
	mut fp := flag.new_flag_parser(['--f', 'nope', '-m', '1.5', '-m', 'bad'])
	if f := fp.float_opt('f', 0, '') {
		assert false, 'expected an error, got ${f}'
	} else {
		assert err.msg() == 'Invalid value `nope` for flag `--f`: expected a number'
	}
	assert fp.float_multi('multi', `m`, '') == [1.5]
	// the first invalid value is reported
	assert finalize_error(mut fp) == 'Invalid value `nope` for flag `--f`: expected a number'
}

fn test_bool_flag_with_a_value_other_than_true_or_false_fails_in_finalize() {
	mut fp := flag.new_flag_parser(['--b=yes'])
	assert fp.bool('b', 0, false, '') == false
	assert finalize_error(mut fp) == 'Invalid value `yes` for flag `--b`: expected `true` or `false`'
	mut fp2 := flag.new_flag_parser(['--b=false', '--c=true', '--d', 'false'])
	assert fp2.bool('b', 0, true, '') == false
	assert fp2.bool('c', 0, false, '') == true
	assert fp2.bool('d', 0, true, '') == false
	assert fp2.finalize()! == []
}

struct NumericConfig {
	n   int
	i8  i8
	u8  u8
	u64 u64
	f   f64
	f32 f32
	ns  []int
	fs  []f32
}

fn to_struct_error(args []string) string {
	c, _ := flag.to_struct[NumericConfig](args) or { return err.msg() }
	return 'no error: ${c}'
}

fn test_to_struct_rejects_out_of_range_and_non_number_values() {
	assert to_struct_error(['--n=99999999999999999999']) == 'can not assign out of range value `99999999999999999999` from flag `--n=99999999999999999999` to `NumericConfig.n`'
	assert to_struct_error(['--i8', '128']) == 'can not assign out of range value `128` from flag `--i8` to `NumericConfig.i8`'
	assert to_struct_error(['--u8', '256']) == 'can not assign out of range value `256` from flag `--u8` to `NumericConfig.u8`'
	assert to_struct_error(['--u64', '-1']) == 'can not assign out of range value `-1` from flag `--u64` to `NumericConfig.u64`'
	assert to_struct_error(['--f', 'xyz']) == 'can not assign non-number value `xyz` from flag `--f` to `NumericConfig.f`'
	assert to_struct_error(['--f', '1e400']) == 'can not assign out of range value `1e400` from flag `--f` to `NumericConfig.f`'
	assert to_struct_error(['--f32', '1e39']) == 'can not assign out of range value `1e39` from flag `--f32` to `NumericConfig.f32`'
	assert to_struct_error(['--ns', '1', '--ns', 'x']) == 'can not assign non-integer value `x` from flag `--ns` to `NumericConfig.ns`'
	assert to_struct_error(['--fs', 'x']) == 'can not assign non-number value `x` from flag `--fs` to `NumericConfig.fs`'
}

fn test_to_struct_accepts_values_that_fit() {
	c, rest := flag.to_struct[NumericConfig](['--n', max_int.str(), '--i8=-128', '--u8', '+255',
		'--u64', '18446744073709551615', '--f', '2.5', '--f32', '-3e38', '--ns', '1', '--ns', '-2',
		'--ns', '0x10', '--ns', '1_000', '--fs', 'inf'])!
	assert rest == []
	assert c.n == max_int
	assert c.i8 == -128
	assert c.u8 == 255
	assert c.u64 == max_u64
	assert c.f == 2.5
	assert c.f32 == f32(-3e38)
	assert c.ns == [1, -2, 16, 1000]
	assert c.fs.len == 1 && c.fs[0] > max_f32_value
}

const max_f32_value = f32(3.40282346638528859811704183484516925440e+38)

fn test_string_flag_accepts_an_explicitly_empty_value() {
	mut fp := flag.new_flag_parser(['flg', '--s='])
	fp.skip_executable()
	s := fp.string('s', `s`, 'default', '')
	assert s == ''
	assert fp.finalize()! == []
}

fn test_string_flag_accepts_an_empty_next_argument() {
	mut fp := flag.new_flag_parser(['--long', '', '-s', '', 'pos'])
	assert fp.string('long', 0, 'default', '') == ''
	assert fp.string('short', `s`, 'default', '') == ''
	assert fp.finalize()! == ['pos']
}

fn test_string_opt_and_string_val_return_an_explicitly_empty_value() {
	mut fp := flag.new_flag_parser(['--a=', '--b='])
	a := fp.string_opt('a', 0, '') or { 'not given' }
	assert a == ''
	b := fp.string_val('b', 0, ?string(none), '')
	if value := b {
		assert value == ''
	} else {
		assert false, '--b= should give an empty string, not none'
	}
	assert fp.finalize()! == []
}

fn test_string_multi_keeps_empty_values() {
	mut fp := flag.new_flag_parser(['--s=', '--s=x', '-s', ''])
	assert fp.string_multi('s', `s`, '') == ['', 'x', '']
	assert fp.finalize()! == []
}

fn test_empty_value_does_not_match_a_flag_with_a_longer_name() {
	mut fp := flag.new_flag_parser(['--ss=', '--s=abc'])
	assert fp.string('s', 0, 'default', '') == 'abc'
	assert fp.string('ss', 0, 'default', '') == ''
	assert fp.finalize()! == []
}

fn test_empty_value_for_a_numeric_flag_is_an_invalid_value() {
	mut fp := flag.new_flag_parser(['--n='])
	assert fp.int('n', 0, 5, '') == 5
	assert finalize_error(mut fp) == 'Invalid value `` for flag `--n`: expected an integer'
	mut fp2 := flag.new_flag_parser(['--f='])
	assert fp2.float('f', 0, 1.5, '') == 1.5
	assert finalize_error(mut fp2) == 'Invalid value `` for flag `--f`: expected a number'
}

fn test_empty_value_for_a_bool_flag_is_an_invalid_value() {
	mut fp := flag.new_flag_parser(['--b='])
	assert fp.bool('b', `b`, false, '') == false
	assert finalize_error(mut fp) == 'Invalid value `` for flag `--b`: expected `true` or `false`'
}

fn test_repeated_bool_flag_is_accepted() {
	mut fp := flag.new_flag_parser(['flg', '--b', '--b'])
	fp.skip_executable()
	assert fp.bool('b', `b`, false, '') == true
	assert fp.finalize()! == []
}

fn test_repeated_bool_flag_last_value_wins() {
	mut fp := flag.new_flag_parser(['-a', '--a=false', '--b=false', '-b', '--c', 'true', '--c',
		'false', '-d', '-d'])
	assert fp.bool('a', `a`, false, '') == false
	assert fp.bool('b', `b`, false, '') == true
	assert fp.bool('c', 0, true, '') == false
	assert fp.bool_opt('d', `d`, '')! == true
	assert fp.finalize()! == []
}

fn test_repeated_short_bool_flags_in_clusters_are_all_consumed() {
	mut fp := flag.new_flag_parser(['-vv', '-av', '-v', 'pos'])
	assert fp.bool('verbose', `v`, false, '') == true
	assert fp.bool('all', `a`, false, '') == true
	assert fp.finalize()! == ['pos']
}

fn test_repeated_bool_flag_keeps_positionals() {
	mut fp := flag.new_flag_parser(['--b', 'pos1', '--b', 'pos2'])
	assert fp.bool('b', `b`, false, '') == true
	assert fp.finalize()! == ['pos1', 'pos2']
}

fn test_repeated_int_flag_last_value_wins() {
	mut fp := flag.new_flag_parser(['flg', '--n', '1', '--n', '2'])
	fp.skip_executable()
	assert fp.int('n', `n`, 0, '') == 2
	assert fp.finalize()! == []
	mut fp2 := flag.new_flag_parser(['a', '-n', '1', 'b', '--n=3', 'c'])
	assert fp2.int_opt('n', `n`, '')! == 3
	assert fp2.finalize()! == ['a', 'b', 'c']
}

fn test_repeated_float_and_string_flags_last_value_wins() {
	mut fp := flag.new_flag_parser(['--f', '1.5', '--f=2.5', '-s', 'a', '--s=b', '--t', 'x', '--t',
		'y'])
	assert fp.float('f', 0, 0.0, '') == 2.5
	assert fp.string('s', `s`, '', '') == 'b'
	assert fp.string_opt('t', 0, '')! == 'y'
	assert fp.finalize()! == []
}

fn test_every_value_of_a_repeated_numeric_flag_is_checked() {
	mut fp := flag.new_flag_parser(['--n', 'abc', '--n', '2'])
	assert fp.int('n', 0, 7, '') == 7
	assert finalize_error(mut fp) == 'Invalid value `abc` for flag `--n`: expected an integer'
	mut fp2 := flag.new_flag_parser(['--b=yes', '--b'])
	assert fp2.bool('b', 0, false, '') == false
	assert finalize_error(mut fp2) == 'Invalid value `yes` for flag `--b`: expected `true` or `false`'
}

fn test_multi_flags_still_collect_every_value() {
	mut fp := flag.new_flag_parser(['-n', '1', '--n=2', '-s', 'a', '--s', 'b', '-f', '0.5', '-f',
		'1.5'])
	assert fp.int_multi('n', `n`, '') == [1, 2]
	assert fp.string_multi('s', `s`, '') == ['a', 'b']
	assert fp.float_multi('f', `f`, '') == [0.5, 1.5]
	assert fp.finalize()! == []
}

// Test that long flags accept their value both as `--name=value` and as the next argument `--name value`,
// like GNU's `getopt_long()` and GO's `flag` module do.
struct CliArgs {
	sort_by   string @[long: sort; short: s]
	count     int
	verbose   bool     @[short: v]
	files     []string @[long: file]
	verbosity int      @[repeats; short: l]
	paths     []string @[tail]
}

const long_styles = [flag.Style.short_long, .long, .go_flag]

fn test_long_flag_with_value_as_next_arg() {
	for style in long_styles {
		opts, no_matches := flag.to_struct[CliArgs](['--sort', 'name', '--count', '3', '--verbose',
			'--file', 'a', '--file=b', 'x', 'y'],
			style: style
		)!
		assert opts.sort_by == 'name', '${style}'
		assert opts.count == 3, '${style}'
		assert opts.verbose, '${style}'
		assert opts.files == ['a', 'b'], '${style}'
		assert opts.paths == ['x', 'y'], '${style}'
		assert no_matches == [], '${style}'
	}
}

fn test_long_flag_with_assigned_value() {
	for style in long_styles {
		opts, no_matches := flag.to_struct[CliArgs](['--sort=name', '--count=3', 'x'],
			style: style
		)!
		assert opts.sort_by == 'name', '${style}'
		assert opts.count == 3, '${style}'
		assert opts.paths == ['x'], '${style}'
		assert no_matches == [], '${style}'
	}
}

fn test_long_flag_value_starting_with_delimiter() {
	for style in long_styles {
		opts, no_matches := flag.to_struct[CliArgs](['--sort', '-name', '--count', '-3', '--verbose'],
			style: style
		)!
		assert opts.sort_by == '-name', '${style}'
		assert opts.count == -3, '${style}'
		assert opts.verbose, '${style}'
		assert no_matches == [], '${style}'
	}
}

fn test_long_flag_without_value() {
	for style in long_styles {
		if _, _ := flag.to_struct[CliArgs](['--verbose', '--sort'], style: style) {
			assert false, 'flags should not have reached this assert'
		} else {
			assert err.msg() == 'flag `--sort` mapping to `sort_by` expects an argument. E.g.: `--sort value` or `--sort=value`'
		}
	}
}

fn test_long_flag_repeats_needs_assignment() {
	for style in long_styles {
		if _, _ := flag.to_struct[CliArgs](['--verbosity', '3'], style: style) {
			assert false, 'flags should not have reached this assert'
		} else {
			assert err.msg() == 'field `verbosity` has @[repeats], only POSIX short style allows repeating'
		}
		opts, _ := flag.to_struct[CliArgs](['--verbosity=3'], style: style)!
		assert opts.verbosity == 3
	}
}

fn test_short_long_single_dash_long_name() {
	// GO `flag` (and GNU `getopt_long_only()`) style: `-sort name` = `--sort name`, *not* `-s ort name`
	opts, no_matches := flag.to_struct[CliArgs](['-sort', 'name', '-count=3', '-verbose', '-file',
		'a', '-lll'])!
	assert opts.sort_by == 'name'
	assert opts.count == 3
	assert opts.verbose
	assert opts.files == ['a']
	assert opts.verbosity == 3
	assert no_matches == []

	// POSIX short with sticky argument still works
	opts2, _ := flag.to_struct[CliArgs](['-sname', '-vlll'])!
	assert opts2.sort_by == 'name'
	assert opts2.verbose
	assert opts2.verbosity == 3

	if _, _ := flag.to_struct[CliArgs](['-sort', 'a', '-sort', 'b']) {
		assert false, 'flags should not have reached this assert'
	} else {
		assert err.msg() == 'flag `-sort b` is already mapped to field `sort_by` via `-sort a`'
	}
}

fn test_go_flag_single_dash_assignment() {
	opts, no_matches := flag.to_struct[CliArgs](['-sort=name', '-count=3', '-file=a', '-file',
		'b', 'x'],
		style: .go_flag
	)!
	assert opts.sort_by == 'name'
	assert opts.count == 3
	assert opts.files == ['a', 'b']
	assert opts.paths == ['x']
	assert no_matches == []
}

fn test_short_cluster_with_unknown_flag() {
	if _, _ := flag.to_struct[CliArgs](['-vxl']) {
		assert false, 'flags should not have reached this assert'
	} else {
		assert err.msg() == 'unknown flag `-x` in short flag cluster `-vxl`'
	}
	opts, no_matches := flag.to_struct[CliArgs](['-vxl', '-l'], mode: .relaxed)!
	assert !opts.verbose
	assert opts.verbosity == 1
	assert no_matches == ['-vxl']
}

// Test .short (POSIX) parse style

const exe_and_posix_args = ['/path/to/exe', '-vv', 'vvv', '-mwindows', '-t', 'abc', '-done', '-d',
	'two', '-dthree', '-xyz', '2']

const exe_and_posix_args_with_tail = ['/path/to/exe', '-vvv', 'vvv', '-t', 'abc', '-done', '-d',
	'two', '-dthree', '/path/to/x', '/path/to/y', '/path/to/z']

const posix_multi_short_args_1 = ['-vv', 'vvv', '-done', '-d', 'two', '-yxz2']
const posix_multi_short_args_2 = ['-vv', 'vvv', '-done', '-d', 'two', '-yxz', '2']
const posix_multi_short_args_3 = ['-vv', 'vvv', '-xyz', '2', '-done', '-d', 'two']
const posix_multi_short_args_4 = ['-yxz2', '-vv', 'vvv', '-done', '-d', 'two']
const posix_multi_short_args_1_err = ['-zxy']
const repeatable_cluster_args_1 = ['-mv']
const repeatable_cluster_args_2 = ['-vmm']
const repeatable_cluster_args_3 = ['-mmv']

struct Config {
	linker_option string         @[short: m]
	test          string = 'def' @[short: t]
	device        []string       @[short: d]
	paths         []string       @[tail]
	verbosity     int            @[repeats; short: v]
	not_mapped    string = 'not changed'
	x             bool
	b             bool @[only: y]
	u             int  @[short: z]
}

struct RepeatableClusterConfig {
	show_version bool @[only: v]
	multi        int  @[only: m; repeats]
}

fn test_pure_posix_short() {
	config, _ := flag.to_struct[Config](exe_and_posix_args, skip: 1, style: .short)!
	assert config.verbosity == 5
	assert config.test == 'abc'
	assert 'one' in config.device
	assert 'two' in config.device
	assert 'three' in config.device
	assert config.linker_option == 'windows'
	assert config.not_mapped == 'not changed'
	assert config.paths.len == 0
	assert config.x
	assert config.b
	assert config.u == 2
}

fn test_pure_posix_multi_short_1() {
	config, _ := flag.to_struct[Config](posix_multi_short_args_1, style: .short)!
	assert config.verbosity == 5
	assert config.test == 'def'
	assert 'one' in config.device
	assert 'two' in config.device
	assert config.linker_option == ''
	assert config.not_mapped == 'not changed'
	assert config.paths.len == 0
	assert config.x
	assert config.b
	assert config.u == 2
}

fn test_pure_posix_multi_short_2() {
	config, _ := flag.to_struct[Config](posix_multi_short_args_2, style: .short)!
	assert config.verbosity == 5
	assert config.test == 'def'
	assert 'one' in config.device
	assert 'two' in config.device
	assert config.linker_option == ''
	assert config.not_mapped == 'not changed'
	assert config.paths.len == 0
	assert config.x
	assert config.b
	assert config.u == 2
}

fn test_pure_posix_multi_short_3() {
	config, _ := flag.to_struct[Config](posix_multi_short_args_3, style: .short)!
	assert config.verbosity == 5
	assert config.test == 'def'
	assert 'one' in config.device
	assert 'two' in config.device
	assert config.linker_option == ''
	assert config.not_mapped == 'not changed'
	assert config.paths.len == 0
	assert config.x
	assert config.b
	assert config.u == 2
}

fn test_pure_posix_multi_short_4() {
	config, _ := flag.to_struct[Config](posix_multi_short_args_4, style: .short)!
	assert config.verbosity == 5
	assert config.test == 'def'
	assert 'one' in config.device
	assert 'two' in config.device
	assert config.linker_option == ''
	assert config.not_mapped == 'not changed'
	assert config.paths.len == 0
	assert config.x
	assert config.b
	assert config.u == 2
}

fn test_pure_posix_multi_short_err_1() {
	if _, _ := flag.to_struct[Config](posix_multi_short_args_1_err, style: .short) {
		assert false, 'flags should not have reached this assert'
	} else {
		assert err.msg() == 'can not assign non-integer value `xy` from flag `-zxy` to `Config.u`'
	}
}

fn test_pure_posix_short_repeatable_cluster_1() {
	config, _ := flag.to_struct[RepeatableClusterConfig](repeatable_cluster_args_1, style: .short)!
	assert config.show_version
	assert config.multi == 1
}

fn test_pure_posix_short_repeatable_cluster_2() {
	config, _ := flag.to_struct[RepeatableClusterConfig](repeatable_cluster_args_2, style: .short)!
	assert config.show_version
	assert config.multi == 2
}

fn test_pure_posix_short_repeatable_cluster_3() {
	config, _ := flag.to_struct[RepeatableClusterConfig](repeatable_cluster_args_3, style: .short)!
	assert config.show_version
	assert config.multi == 2
}

fn test_pure_posix_short_no_exe() {
	config, _ := flag.to_struct[Config](exe_and_posix_args[1..], style: .short)!
	assert config.verbosity == 5
	assert config.test == 'abc'
	assert 'one' in config.device
	assert 'two' in config.device
	assert 'three' in config.device
	assert config.linker_option == 'windows'
	assert config.not_mapped == 'not changed'
	assert config.paths.len == 0
}

fn test_pure_posix_short_with_tail() {
	config, _ := flag.to_struct[Config](exe_and_posix_args_with_tail, skip: 1, style: .short)!
	assert config.verbosity == 6
	assert config.test == 'abc'
	assert 'one' in config.device
	assert 'two' in config.device
	assert 'three' in config.device
	assert config.linker_option == ''
	assert config.not_mapped == 'not changed'
	assert config.paths.len == 3
	assert config.paths[0] == '/path/to/x'
	assert config.paths[1] == '/path/to/y'
	assert config.paths[2] == '/path/to/z'
}

fn test_pure_posix_short_with_tail_no_exe() {
	config, _ := flag.to_struct[Config](exe_and_posix_args_with_tail[1..], style: .short)!
	assert config.verbosity == 6
	assert config.test == 'abc'
	assert 'one' in config.device
	assert 'two' in config.device
	assert 'three' in config.device
	assert config.linker_option == ''
	assert config.not_mapped == 'not changed'
	assert config.paths.len == 3
	assert config.paths[0] == '/path/to/x'
	assert config.paths[1] == '/path/to/y'
	assert config.paths[2] == '/path/to/z'
}

// Test .long (GNU) parse style
const exe_and_gnu_args = ['/path/to/exe', '--f=10.2', '--mix', '--f2=2', '--test=test', '--amount=5',
	'--version=1.2.3']
const exe_and_gnu_args_with_tail = ['/path/to/exe', '--f2=2', '--f=10.2', '--mix', '--test=test',
	'--amount=6', '--version=1.2.3', '/path/to/x', '/path/to/y', '/path/to/z']

struct GnuConfig {
	f           f32
	f2          f64
	mix         bool
	some_test   string = 'abc' @[long: test]
	path        string         @[tail]
	amount      int = 1
	version_str string @[long: version]
}

fn test_pure_gnu_long() {
	config, _ := flag.to_struct[GnuConfig](exe_and_gnu_args, skip: 1, style: .long)!
	assert config.f == 10.2
	assert config.f2 == 2.0
	assert config.mix == true
	assert config.some_test == 'test'
	assert config.path == ''
	assert config.amount == 5
	assert config.version_str == '1.2.3'
}

fn test_pure_gnu_long_no_exe() {
	config, _ := flag.to_struct[GnuConfig](exe_and_gnu_args[1..], style: .long)!
	assert config.f == 10.2
	assert config.f2 == 2.0
	assert config.mix == true
	assert config.some_test == 'test'
	assert config.path == ''
	assert config.amount == 5
	assert config.version_str == '1.2.3'
}

fn test_pure_gnu_long_with_tail() {
	config, no_matches := flag.to_struct[GnuConfig](exe_and_gnu_args_with_tail,
		skip:  1
		style: .long
	)!
	assert config.path == '/path/to/x' // path is of type `string`, not `[]string`
	assert no_matches[0] == '/path/to/y'
	assert no_matches[1] == '/path/to/z'

	assert config.amount == 6
}

fn test_pure_gnu_long_with_tail_no_exe() {
	a := exe_and_gnu_args_with_tail[1..]
	config, no_matches := flag.to_struct[GnuConfig](a, style: .long)!
	assert config.path == '/path/to/x'
	assert no_matches[0] == '/path/to/y'
	assert no_matches[1] == '/path/to/z'

	assert config.amount == 6
}

// Test .v (V) parse style

const exe_and_v_args = ['/path/to/exe', '-version', '-d', 'ident=val', '-o', '/path/to', '-test',
	'abc', '-done', '-define', 'two', '-live']
const exe_and_v_args_with_tail = ['/path/to/exe', '-version', '-d', 'ident=val', '-test', 'abc',
	'-done', '-d', 'two', '-live', 'run', '/path/to']

struct Prefs {
	version    bool @[short: v]
	is_live    bool @[long: live]
	is_done    bool @[long: done]
	test       string
	defines    []string @[long: define; short: d]
	tail       []string @[tail]
	out        string   @[only: o]
	not_mapped string = 'not changed'
}

fn test_pure_v_style() {
	prefs, _ := flag.to_struct[Prefs](exe_and_v_args, skip: 1, style: .v)!
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.test == 'abc'
	assert prefs.defines.len == 2
	assert prefs.defines[0] == 'ident=val'
	assert prefs.defines[1] == 'two'
	assert prefs.tail.len == 0
	assert prefs.out == '/path/to'
	assert prefs.not_mapped == 'not changed'
}

fn test_pure_v_style_no_exe() {
	prefs, _ := flag.to_struct[Prefs](exe_and_v_args[1..], style: .v)!
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.test == 'abc'
	assert prefs.defines.len == 2
	assert prefs.defines[0] == 'ident=val'
	assert prefs.defines[1] == 'two'
	assert prefs.tail.len == 0
	assert prefs.out == '/path/to'
	assert prefs.not_mapped == 'not changed'
}

fn test_pure_v_style_with_tail() {
	prefs, _ := flag.to_struct[Prefs](exe_and_v_args_with_tail, skip: 1, style: .v)!
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.test == 'abc'
	assert prefs.not_mapped == 'not changed'
	assert prefs.defines.len == 2
	assert prefs.defines[0] == 'ident=val'
	assert prefs.defines[1] == 'two'
	assert prefs.out == ''
	assert prefs.not_mapped == 'not changed'
	assert prefs.tail.len == 2
	assert prefs.tail[0] == 'run'
	assert prefs.tail[1] == '/path/to'
}

fn test_pure_v_style_with_tail_no_exe() {
	prefs, _ := flag.to_struct[Prefs](exe_and_v_args_with_tail[1..], style: .v)!
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.test == 'abc'
	assert prefs.not_mapped == 'not changed'
	assert prefs.defines.len == 2
	assert prefs.defines[0] == 'ident=val'
	assert prefs.defines[1] == 'two'
	assert prefs.out == ''
	assert prefs.not_mapped == 'not changed'
	assert prefs.tail.len == 2
	assert prefs.tail[0] == 'run'
	assert prefs.tail[1] == '/path/to'
}

// Test .v_flag_parser (V flag.FlagParser) parse style
const exe_and_v_flag_parser_args = ['/path/to/exe', '--version', '-p', 'ident=val', '--o', '/path/to',
	'--test', 'abc', '--done', '--pop', 'two', '--live']
const exe_and_v_flag_parser_args_with_tail = ['/path/to/exe', '--version', '-p', 'ident=val', '--test',
	'abc', '--done', '-p', 'two', '--live', 'run', '/path/to', 'platforms;android-21']
const error_wrong_assignment_flags = ['--o=error']

struct ParserPrefs {
	version    bool @[short: v]
	is_live    bool @[long: live]
	is_done    bool @[long: done]
	dump_usage bool @[long: 'help'; short: h]
	test       string
	pop_flags  []string @[long: pop; short: p]
	tail       []string @[tail]
	out        string   @[only: o]
	not_mapped string = 'not changed'
}

fn test_long_v_style() {
	prefs, _ := flag.to_struct[ParserPrefs](exe_and_v_flag_parser_args,
		skip:  1
		style: .v_flag_parser
	)!
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.dump_usage == false
	assert prefs.test == 'abc'
	assert prefs.pop_flags.len == 2
	assert prefs.pop_flags[0] == 'ident=val'
	assert prefs.pop_flags[1] == 'two'
	assert prefs.tail.len == 0
	assert prefs.out == '/path/to'
	assert prefs.not_mapped == 'not changed'
}

fn test_long_v_style_no_exe() {
	prefs, _ := flag.to_struct[ParserPrefs](exe_and_v_flag_parser_args[1..], style: .v_flag_parser)!
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.dump_usage == false
	assert prefs.test == 'abc'
	assert prefs.pop_flags.len == 2
	assert prefs.pop_flags[0] == 'ident=val'
	assert prefs.pop_flags[1] == 'two'
	assert prefs.tail.len == 0
	assert prefs.out == '/path/to'
	assert prefs.not_mapped == 'not changed'
}

fn test_long_v_style_with_tail() {
	prefs, _ := flag.to_struct[ParserPrefs](exe_and_v_flag_parser_args_with_tail,
		skip:  1
		style: .v_flag_parser
	)!
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.dump_usage == false
	assert prefs.test == 'abc'
	assert prefs.not_mapped == 'not changed'
	assert prefs.pop_flags.len == 2
	assert prefs.pop_flags[0] == 'ident=val'
	assert prefs.pop_flags[1] == 'two'
	assert prefs.out == ''
	assert prefs.not_mapped == 'not changed'
	assert prefs.tail.len == 3
	assert prefs.tail[0] == 'run'
	assert prefs.tail[1] == '/path/to'
	assert prefs.tail[2] == 'platforms;android-21'
}

fn test_long_v_style_with_tail_no_exe() {
	prefs, _ := flag.to_struct[ParserPrefs](exe_and_v_flag_parser_args_with_tail[1..],
		style: .v_flag_parser
	)!
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.dump_usage == false
	assert prefs.test == 'abc'
	assert prefs.not_mapped == 'not changed'
	assert prefs.pop_flags.len == 2
	assert prefs.pop_flags[0] == 'ident=val'
	assert prefs.pop_flags[1] == 'two'
	assert prefs.out == ''
	assert prefs.not_mapped == 'not changed'
	assert prefs.tail.len == 3
	assert prefs.tail[0] == 'run'
	assert prefs.tail[1] == '/path/to'
	assert prefs.tail[2] == 'platforms;android-21'
}

fn test_long_v_style_with_exe_and_short_alias() {
	prefs, _ := flag.to_struct[ParserPrefs](['/path/to/exe', '-h'],
		skip:  1
		style: .v_flag_parser
	)!
	assert prefs.version == false
	assert prefs.is_live == false
	assert prefs.is_done == false
	assert prefs.dump_usage == true
	assert prefs.test == ''
	assert prefs.not_mapped == 'not changed'
	assert prefs.pop_flags.len == 0
	assert prefs.out == ''
	assert prefs.not_mapped == 'not changed'
	assert prefs.tail.len == 0
}

fn test_long_v_style_error_message() {
	if _, _ := flag.to_struct[ParserPrefs](exe_and_v_flag_parser_args[1..], style: .v) {
		assert false, 'flags should not have reached this assert'
	} else {
		assert err.msg() == 'long delimiter `--` encountered in flag `--version` in v (V) style parsing mode. Maybe you meant `.v_flag_parser`?'
	}
	if _, _ := flag.to_struct[ParserPrefs](error_wrong_assignment_flags, style: .v_flag_parser) {
		assert false, 'flags should not have reached this assert'
	} else {
		assert err.msg() == '`=` in flag `--o=error` is not supported in V `flag.FlagParser` (long) style parsing mode. Use `--flag value` instead'
	}
}

const cmd_exe_args = ['/a', 'C:\\', '/B', 'xyz', '/a', 'D:\\', '/d', '/e', '/c', '"xyz"']

const cmd_exe_mixed_args = ['/a', 'C:\\', '/Big', 'hij', '/a', 'D:\\', '/Dev', '/e', '/c', '"xyz"']

const cmd_exe_args_with_tail = ['/a', 'C:\\', '/b', '/B', 'xyz', '/a', 'D:\\', '/d', '/e', '/c',
	'"xyz"', '"/path/to/x"', '"/path/to/y"', '"/path/to/z"']

struct CmdExe {
	big_b      string = 'def' @[long: Big; short: B]
	small_b    bool           @[short: b]
	a_device   []string       @[short: a]
	paths      []string       @[tail]
	not_mapped string = 'not changed'
	e          bool
	b          bool   @[long: Dev; only: d]
	u          string @[short: c]
}

fn test_cmd_exe() {
	config, _ := flag.to_struct[CmdExe](cmd_exe_args, style: .cmd_exe, delimiter: '/')!
	assert config.big_b == 'xyz'
	assert config.small_b == false
	assert config.a_device.len == 2
	assert config.a_device[0] == 'C:\\'
	assert config.a_device[1] == 'D:\\'
	assert config.paths.len == 0
	assert config.not_mapped == 'not changed'
	assert config.e
	assert config.b
	assert config.u == '"xyz"'
}

fn test_cmd_exe_mixed() {
	config, _ := flag.to_struct[CmdExe](cmd_exe_mixed_args, style: .cmd_exe, delimiter: '/')!
	assert config.big_b == 'hij'
	assert config.small_b == false
	assert config.a_device.len == 2
	assert config.a_device[0] == 'C:\\'
	assert config.a_device[1] == 'D:\\'
	assert config.paths.len == 0
	assert config.not_mapped == 'not changed'
	assert config.e
	assert config.b
	assert config.u == '"xyz"'
}

fn test_cmd_exe_with_tail() {
	config, _ := flag.to_struct[CmdExe](cmd_exe_args_with_tail, style: .cmd_exe, delimiter: '/')!
	assert config.big_b == 'xyz'
	assert config.small_b
	assert config.a_device.len == 2
	assert config.a_device[0] == 'C:\\'
	assert config.a_device[1] == 'D:\\'
	assert config.paths.len == 3
	assert config.paths[0] == '"/path/to/x"'
	assert config.paths[1] == '"/path/to/y"'
	assert config.paths[2] == '"/path/to/z"'
	assert config.not_mapped == 'not changed'
	assert config.e
	assert config.b
	assert config.u == '"xyz"'
}

// Test .v (V) parse style
const exe_and_go_flag_args = ['/path/to/exe', '-version', '-d', 'ident=val', '-o', '/path/to',
	'-test', 'abc', '-done', '-define', 'two', '-live', '--flag', '--flag-value=ok']
const exe_and_go_flag_args_with_tail = ['/path/to/exe', '-version', '--flag', '--flag-value=ok',
	'-d', 'ident=val', '-test', 'abc', '-done', '-d', 'two', '-live', 'run', '/path/to']

struct GoCli {
	flag       bool
	flag_value string
	version    bool @[short: v]
	is_live    bool @[long: live]
	is_done    bool @[long: done]
	test       string
	defines    []string @[long: define; short: d]
	tail       []string @[tail]
	out        string   @[only: o]
	not_mapped string = 'not changed'
}

fn test_go_flag_style() {
	prefs, _ := flag.to_struct[GoCli](exe_and_go_flag_args, skip: 1, style: .go_flag)!
	assert prefs.flag
	assert prefs.flag_value == 'ok'
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.test == 'abc'
	assert prefs.defines.len == 2
	assert prefs.defines[0] == 'ident=val'
	assert prefs.defines[1] == 'two'
	assert prefs.tail.len == 0
	assert prefs.out == '/path/to'
	assert prefs.not_mapped == 'not changed'
}

fn test_go_flag_style_no_exe() {
	prefs, _ := flag.to_struct[GoCli](exe_and_go_flag_args[1..], style: .go_flag)!
	assert prefs.flag
	assert prefs.flag_value == 'ok'
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.test == 'abc'
	assert prefs.defines.len == 2
	assert prefs.defines[0] == 'ident=val'
	assert prefs.defines[1] == 'two'
	assert prefs.tail.len == 0
	assert prefs.out == '/path/to'
	assert prefs.not_mapped == 'not changed'
}

fn test_go_flag_style_with_tail() {
	prefs, _ := flag.to_struct[GoCli](exe_and_go_flag_args_with_tail, skip: 1, style: .go_flag)!
	assert prefs.flag
	assert prefs.flag_value == 'ok'
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.test == 'abc'
	assert prefs.not_mapped == 'not changed'
	assert prefs.defines.len == 2
	assert prefs.defines[0] == 'ident=val'
	assert prefs.defines[1] == 'two'
	assert prefs.out == ''
	assert prefs.not_mapped == 'not changed'
	assert prefs.tail.len == 2
	assert prefs.tail[0] == 'run'
	assert prefs.tail[1] == '/path/to'
}

fn test_go_flag_style_with_tail_no_exe() {
	prefs, _ := flag.to_struct[GoCli](exe_and_go_flag_args_with_tail[1..], style: .go_flag)!
	assert prefs.flag
	assert prefs.flag_value == 'ok'
	assert prefs.version
	assert prefs.is_live
	assert prefs.is_done
	assert prefs.test == 'abc'
	assert prefs.not_mapped == 'not changed'
	assert prefs.defines.len == 2
	assert prefs.defines[0] == 'ident=val'
	assert prefs.defines[1] == 'two'
	assert prefs.out == ''
	assert prefs.not_mapped == 'not changed'
	assert prefs.tail.len == 2
	assert prefs.tail[0] == 'run'
	assert prefs.tail[1] == '/path/to'
}

fn test_finalize_reports_missing_flag_values() {
	mut fp := flag.new_flag_parser(['--port'])
	assert fp.int('port', 0, 80, '') == 80
	assert finalize_error(mut fp) == 'Missing value for flag `--port`'
}

fn test_finalize_reports_missing_short_value_before_long_flag() {
	mut fp := flag.new_flag_parser(['-o', '--verbose'])
	fp.allow_unknown_args()
	assert fp.string('output', `o`, 'stdout', '') == 'stdout'
	assert fp.bool('verbose', 0, false, '')
	assert finalize_error(mut fp) == 'Missing value for flag `-o`'
}

fn test_finalize_rejects_unknown_short_flag_clusters() {
	mut fp := flag.new_flag_parser(['-xyz'])
	assert finalize_error(mut fp) == 'Unknown flag `-xyz`'
	mut partial := flag.new_flag_parser(['-xyz'])
	assert partial.bool('extra', `x`, false, '')
	assert finalize_error(mut partial) == 'Unknown flag `-yz`'
	mut invalid := flag.new_flag_parser(['-123abc'])
	assert finalize_error(mut invalid) == 'Unknown flag `-123abc`'
}

fn test_finalize_keeps_positional_arguments_and_permitted_flags() {
	mut fp := flag.new_flag_parser(['-', '-1', '-2.5', '-1e3', '-0xff', '--', '-xyz'])
	assert fp.finalize()! == ['-', '-1', '-2.5', '-1e3', '-0xff', '-xyz']
	mut allowed := flag.new_flag_parser(['-xyz'])
	allowed.allow_unknown_args()
	assert allowed.finalize()! == ['-xyz']
}

fn test_missing_value_before_long_flag_is_independent_of_registration_order() {
	for verbose_first in [true, false] {
		mut fp := flag.new_flag_parser(['--output', '--verbose', 'file'])
		if verbose_first {
			assert fp.bool('verbose', 0, false, '')
		}
		assert fp.string('output', 0, 'stdout', '') == 'stdout'
		if !verbose_first {
			assert fp.bool('verbose', 0, false, '')
		}
		assert fp.args == ['file']
		assert finalize_error(mut fp) == 'Missing value for flag `--output`'
	}
}

fn test_missing_value_before_already_consumed_long_option() {
	mut fp := flag.new_flag_parser(['tool', '-o', '--port', '80', 'file'])
	fp.skip_executable()
	assert fp.int('port', 0, 0, '') == 80
	assert fp.string('output', `o`, 'stdout', '') == 'stdout'
	assert fp.args == ['file']
	assert finalize_error(mut fp) == 'Missing value for flag `-o`'
}

fn test_bool_does_not_take_a_value_across_a_removed_long_flag() {
	mut fp := flag.new_flag_parser(['--verbose', '--port=80', 'false'])
	assert fp.int('port', 0, 0, '') == 80
	assert fp.bool('verbose', 0, false, '')
	assert fp.finalize()! == ['false']
}
