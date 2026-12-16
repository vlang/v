// Test .short (POSIX) parse style
import flag

const cmd_exe_args = ['/a', 'C:\\', '/B', 'xyz', '/a', 'D:\\', '/d', '/e', '/c', '"xyz"']

const cmd_exe_mixed_args = ['/a', 'C:\\', '/Big', 'hij', '/a', 'D:\\', '/Dev', '/e', '/c', '"xyz"']

const cmd_exe_args_with_tail = ['/a', 'C:\\', '/b', '/B', 'xyz', '/a', 'D:\\', '/d', '/e', '/c',
	'"xyz"', '"/path/to/x"', '"/path/to/y"', '"/path/to/z"']

struct Config {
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
	config, _ := flag.to_struct[Config](cmd_exe_args, style: .cmd_exe, delimiter: '/')!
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
	config, _ := flag.to_struct[Config](cmd_exe_mixed_args, style: .cmd_exe, delimiter: '/')!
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
	config, _ := flag.to_struct[Config](cmd_exe_args_with_tail, style: .cmd_exe, delimiter: '/')!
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

struct Prefs {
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
	prefs, _ := flag.to_struct[Prefs](exe_and_go_flag_args, skip: 1, style: .go_flag)!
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
	prefs, _ := flag.to_struct[Prefs](exe_and_go_flag_args[1..], style: .go_flag)!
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
	prefs, _ := flag.to_struct[Prefs](exe_and_go_flag_args_with_tail, skip: 1, style: .go_flag)!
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
	prefs, _ := flag.to_struct[Prefs](exe_and_go_flag_args_with_tail[1..], style: .go_flag)!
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
