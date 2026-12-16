// Test .short (POSIX) parse style
import flag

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
