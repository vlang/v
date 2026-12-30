import flag

const doc1 = 'an app 1.2.3
--------------------------------------------------------
Some config struct

Options:
  -v, --show-version        Show version and exit

  -d, --debug <int>         Debug level

  -l <f32>                  This doc text is overwritten
Use ESC to exit'

const doc2 = 'an app 1.2.3
-----------------------------------------------------------------------------
Some config struct

Options:
  -v, --show-version        Show version and exit

  -d, --debug <int>         Debug level

  -l <f32>                  This is a doc string of the field `level` on
                            struct `Config`

  -e, --extra               Extra flag that does not exist on the struct, but
                            we want documented (in same format as the others)
Use ESC to exit'

const doc3 = 'my app 1.0
--------------------------------------------------------
My application

Options:
  -v, --show-version        Show version and exit

  -d, --debug <int>         Debug level

  -l <f32>                  This doc text is overwritten
Use ESC to exit'

@[xdoc: 'Some config struct']
@[footer: 'Use ESC to exit']
@[name: 'an app']
@[version: '1.2.3']
struct Config {
	show_version bool @[short: v; xdoc: 'Show version and exit']
	debug_level  int  @[long: debug; short: d; xdoc: 'Debug level']
	level        f32  @[only: l; xdoc: 'This doc text is overwritten']
}

fn test_direct_to_doc() {
	assert flag.to_doc[Config]()! == doc1
}

fn test_attrs() {
	assert flag.to_doc[Config](
		fields: {
			'level':       'This is a doc string of the field `level` on struct `Config`'
			'-e, --extra': 'Extra flag that does not exist on the struct, but we want documented (in same format as the others)'
		}
	)! == doc2
}

fn test_attrs_override() {
	assert flag.to_doc[Config](
		name:        'my app'
		version:     '1.0'
		description: 'My application'
	)! == doc3
}

const doc4 = 'flag_to_doc_test 1.0
--------------------------------------------------------------------------------
Flag to doc test.
Content here

Options:
  -v, --show-version        Show version and exit

  -d, --debug <int>         Debug level

  -l <f32>                  Level of lorem ipsum
                            and more
                            many many many more.
                            Notice how user newlines/format is kept since
                            input lines are all less or within
                            the default layout.description_padding
                            and max width

  --example <string>        Looong example text without newlines or anything
                            else and lorem ipsum and more and many many many
                            more. Should be auto fitted

  --square

  -m, -mmm... (can repeat)  This flag can be repeated

  -w, --wroom <int> (allowed multiple times)

  --the-limit <string>      Looongbobbytextwithoutnewlinesoranythingelseandlorem
                            ipsumandmoreandmanymanymanymore
                            ffffffffffffffffffffffffffffffff f

  -e, --extra               Secret flag that does not exist on the struct,
                            but we want documented (in same format as the
                            others)

  -q, --quiet-and-quite-long-flag <string>
                            Mega long description and secret flag that does
                            not exist on the struct, but we want documented.
                            Also the flag has custom newlines and the flag
                            line itself is super long

Footer content'

const doc5 = 'flag_to_doc_test 1.0
--------------------------------------------------------------------------------
Flag to doc test.
Content here

Options:
  -v, --show-version        Show version and exit
  -d, --debug <int>         Debug level
  -l <f32>                  Level of lorem ipsum
                            and more
                            many many many more.
                            Notice how user newlines/format is kept since
                            input lines are all less or within
                            the default layout.description_padding
                            and max width
  --example <string>        Looong example text without newlines or anything
                            else and lorem ipsum and more and many many many
                            more. Should be auto fitted
  --square
  -m, -mmm... (can repeat)  This flag can be repeated
  -w, --wroom <int> (allowed multiple times)
  --the-limit <string>      Looongbobbytextwithoutnewlinesoranythingelseandlorem
                            ipsumandmoreandmanymanymanymore
                            ffffffffffffffffffffffffffffffff f
  -e, --extra               Secret flag that does not exist on the struct,
                            but we want documented (in same format as the
                            others)
  -q, --quiet-and-quite-long-flag <string>
                            Mega long description and secret flag that does
                            not exist on the struct, but we want documented.
                            Also the flag has custom newlines and the flag
                            line itself is super long

Footer content'

@[name: 'flag_to_doc_test']
@[version: '1.0']
struct DocTest {
	show_version bool @[short: v; xdoc: 'Show version and exit']
	debug_level  int  @[long: debug; short: d; xdoc: 'Debug level']
	level        f32  @[only: l; xdoc: 'Override this doc string']
	example      string
	square       bool
	multi        int   @[only: m; repeats]
	wroom        []int @[short: w]
	the_limit    string
}

const field_docs = {
	'level':                                    'Level of lorem ipsum\nand more\nmany many many more.\nNotice how user newlines/format is kept since\ninput lines are all less or within\nthe default layout.description_padding\nand max width'
	'example':                                  'Looong example text without newlines or anything else and lorem ipsum and more and many many many more. Should be auto fitted'
	'the_limit':                                'Looongbobbytextwithoutnewlinesoranythingelseandlorem ipsumandmoreandmanymanymanymore ffffffffffffffffffffffffffffffff f'
	'multi':                                    'This flag can be repeated'
	'-e, --extra':                              'Secret flag that does not exist on the struct, but we want documented (in same format as the others)'
	'-q, --quiet-and-quite-long-flag <string>': 'Mega long description and secret flag that does not exist on the struct, but we want documented. Also the flag has custom newlines\nand the flag line itself is super long'
}

fn test_flag_to_doc_spacing_and_new_lines() {
	assert flag.to_doc[DocTest](
		description: 'Flag to doc test.
Content here'
		footer:      '
Footer content'
		fields:      unsafe { field_docs }
	)! == doc4

	// Test in compact mode also
	assert flag.to_doc[DocTest](
		options:     flag.DocOptions{
			compact: true
		}
		description: 'Flag to doc test.
Content here'
		footer:      '
Footer content'
		fields:      unsafe { field_docs }
	)! == doc5
}

struct DocTestXDoc {
	dim int @[xdoc: 'dimensions, one of: 1, 2, 3.']
}

fn test_to_doc_with_xdoc_containing_colon() {
	expected := '
Options:
  --dim <int>               dimensions, one of: 1, 2, 3.'

	help := flag.to_doc[DocTestXDoc]()!
	assert help == expected
}

struct QuotedXdocConfig {
	p_fpga_ver string @[long: fp_ver; name: 'FPGA Version'; xdoc: 'String to use as simulated FPGA version in Version responses. Must be in the form "a.bb.cccc"']
	p_cm_ver   string @[long: cm_ver; name: 'CM Version'; xdoc: 'String to use as simulated CM version in Version responses. Must be in the form "a.bb.cccc"']
}

fn test_flag_to_doc_with_quoted_xdoc_attrs() {
	doc := flag.to_doc[QuotedXdocConfig]()!
	assert doc.contains('--fp-ver <string>')
	assert doc.contains('--cm-ver <string>')
	assert doc.contains('Must be in the form "a.bb.cccc"')
}

const posix_and_gnu_args_no_tail = ['-f']

const posix_and_gnu_args_tail = ['-f', 'tail']
const posix_and_gnu_args_tails = ['-f', 'tail0', 'tail1', 'tail2']

const skip_posix_and_gnu_args_tail = ['skipme', '-f', 'tail']
const skip_posix_and_gnu_args_tails = ['skipme', '-f', 'tail0', 'tail1', 'tail2']

struct ConfigTail {
	mix  bool
	path string @[tail]
}

struct ConfigTails {
	mix   bool
	paths []string @[tail]
}

fn test_flag_tail() {
	// Test `@[tail]` edge-cases
	config1, no_matches1 := flag.to_struct[ConfigTail](posix_and_gnu_args_tail)!
	assert config1.mix == false
	assert config1.path == 'tail'
	assert no_matches1 == ['-f']

	config2, no_matches2 := flag.to_struct[ConfigTails](posix_and_gnu_args_tails)!
	assert config2.mix == false
	assert config2.paths == ['tail0', 'tail1', 'tail2']
	assert no_matches2 == ['-f']

	config3, no_matches3 := flag.to_struct[ConfigTail](skip_posix_and_gnu_args_tail, skip: 1)!
	assert config3.mix == false
	assert config3.path == 'tail'
	assert no_matches3 == ['-f']

	config4, no_matches4 := flag.to_struct[ConfigTails](skip_posix_and_gnu_args_tails, skip: 1)!
	assert config4.mix == false
	assert config4.paths == ['tail0', 'tail1', 'tail2']
	assert no_matches4 == ['-f']

	config5, no_matches5 := flag.to_struct[ConfigTail](posix_and_gnu_args_tail, skip: 1)!
	assert config5.mix == false
	assert config5.path == 'tail'
	assert no_matches5 == []

	config6, no_matches6 := flag.to_struct[ConfigTails](posix_and_gnu_args_tails, skip: 1)!
	assert config6.mix == false
	assert config6.paths == ['tail0', 'tail1', 'tail2']
	assert no_matches6 == []

	config7, no_matches7 := flag.to_struct[ConfigTail](posix_and_gnu_args_no_tail)!
	assert config7.mix == false
	assert config7.path == ''
	assert no_matches7 == ['-f']

	config8, no_matches8 := flag.to_struct[ConfigTail](posix_and_gnu_args_no_tail, skip: 1)!
	assert config8.mix == false
	assert config8.path == ''
	assert no_matches8 == []
}

struct CliOptions {
	show_help bool @[long: 'help'; short: h]
}

struct CliOptions2 {
	show_help bool @[long: 'help'; short: h]
	long      string
}

fn test_v_style_short_tail_bool() {
	cli_options, unmatched := flag.to_struct[CliOptions](['some.exe', '-h'],
		skip:  1
		style: .v
		mode:  .relaxed
	)!

	if unmatched.len > 0 {
		assert false
	}
	if cli_options.show_help {
		assert true
	} else {
		assert false
	}
}

fn test_v_style_long_tail_bool() {
	cli_options, unmatched := flag.to_struct[CliOptions](['some.exe', '-help'],
		skip:  1
		style: .v
		mode:  .relaxed
	)!

	if unmatched.len > 0 {
		assert false
	}
	if cli_options.show_help {
		assert true
	} else {
		assert false
	}
}

fn test_v_style_short_bool() {
	cli_options, unmatched := flag.to_struct[CliOptions2](['some.exe', '-h', '-long', 'val'],
		skip:  1
		style: .v
		mode:  .relaxed
	)!

	if unmatched.len > 0 {
		assert false
	}
	if cli_options.show_help {
		assert true
	} else {
		assert false
	}
	assert cli_options.long == 'val'
}

fn test_v_style_long_bool() {
	cli_options, unmatched := flag.to_struct[CliOptions2](['some.exe', '-help', '-long', 'val'],
		skip:  1
		style: .v
		mode:  .relaxed
	)!

	if unmatched.len > 0 {
		assert false
	}
	if cli_options.show_help {
		assert true
	} else {
		assert false
	}
	assert cli_options.long == 'val'
}

const all_style_enums = [flag.Style.short, .short_long, .long, .v, .v_flag_parser]
const posix_gnu_style_enums = [flag.Style.short, .short_long, .long]
const mixed_args = ['/path/to/exe', '-vv', 'vvv', '-version', '--mix', '--mix-all=all', '-ldflags',
	'-m', '2', '-fgh', '["test", "test"]', '-m', '{map: 2, ml-q:"hello"}']

const posix_and_gnu_args = ['-vv', 'vvv', '-mwindows', '-d', 'one', '--device=two', '--amount=8',
	'-d', 'three']

const posix_and_gnu_args_with_subcmd = ['/path/to/exe', 'subcmd', '-vv', 'vvv', '-mwindows', '-d',
	'one', '--device=two', '--amount=8', '-d', 'three']

const posix_and_gnu_args_with_paths = ['/path/to/exe', '-vv', 'vvv', '-mwindows', '-d', 'one',
	'--device=two', '--amount=8', '-d', 'three', '/path/to/a', '/path/to/b']

const posix_args_error = ['/path/to/exe', '-vv', 'vvv', '-mwindows', '-m', 'gnu']
const gnu_args = ['--f=10.2', '--mix', '--test=test', '--amount=5', '--version', 'other']
const gnu_args_error = ['--f=10.2', '--mix', '--test=test', '--amount=5', '--version', 'other',
	'oo']
const ignore_args_error = ['--show-version', '--some-test=ouch', '--amount=5', 'end']

struct Params {
	mix           bool
	linker_option string         @[only: m]
	mix_hard      bool           @[json: muh] // Test that no other attributes get picked up
	def_test      string = 'def' @[long: test; short: t]
	device        []string       @[short: d]
	paths         []string       @[tail]
	amount        int = 1
	verbosity     int  @[repeats; short: v]
	show_version  bool @[long: version]
	no_long_beef  bool @[only: n]
}

struct LongConfig {
	f            f32
	mix          bool
	some_test    string = 'abc' @[long: test]
	path         string         @[tail]
	amount       int = 1
	show_version bool @[long: version]
}

struct IgnoreConfig {
	some_test    string = 'abc' @[ignore]
	path         string         @[tail]
	amount       int = 1
	show_version bool
}

fn test_flags() {
	// Test .short_long parse style
	config1, _ := flag.to_struct[Params](posix_and_gnu_args_with_subcmd, skip: 1)!
	assert config1.mix == false
	assert config1.verbosity == 5
	assert config1.amount == 8
	assert config1.def_test == 'def'
	assert 'one' in config1.device
	assert 'two' in config1.device
	assert 'three' in config1.device
	assert config1.linker_option == 'windows'

	config2, _ := flag.to_struct[Params](posix_and_gnu_args)!
	assert config2.mix == false
	assert config2.verbosity == 5
	assert config2.amount == 8
	assert config2.def_test == 'def'
	assert 'one' in config2.device
	assert 'two' in config2.device
	assert 'three' in config2.device
	assert config2.device.len == 3
	assert config2.linker_option == 'windows'

	mut posix_and_gnu_args_plus_test := posix_and_gnu_args.clone()
	posix_and_gnu_args_plus_test << ['--test=ok', '-d', 'four']
	config3, _ := flag.to_struct[Params](posix_and_gnu_args_plus_test)!
	assert config3.mix == false
	assert config3.verbosity == 5
	assert config3.amount == 8
	assert config3.def_test == 'ok'
	assert config3.device.len == 4
	assert 'one' == config3.device[0]
	assert 'two' == config3.device[1]
	assert 'three' == config3.device[2]
	assert 'four' == config3.device[3]
	assert config3.linker_option == 'windows'

	config4, _ := flag.to_struct[Params](posix_and_gnu_args_with_paths, skip: 1)!
	assert config4.verbosity == 5
	assert config4.amount == 8
	assert config4.def_test == 'def'
	assert config4.device.len == 3
	assert 'one' == config4.device[0]
	assert 'two' == config4.device[1]
	assert 'three' == config4.device[2]
	assert config4.linker_option == 'windows'
	assert config4.paths.len == 2
	assert config4.paths[0] == '/path/to/a'
	assert config4.paths[1] == '/path/to/b'
}

fn test_long_flags() {
	// Test .long parse style
	lc1, _ := flag.to_struct[LongConfig](gnu_args, style: .long)!
	assert lc1.f == 10.2
	assert lc1.mix == true
	assert lc1.some_test == 'test'
	assert lc1.path == 'other'
	assert lc1.amount == 5
	assert lc1.show_version == true
}

fn test_flag_error_messages() {
	// Test error for GNU long flag in .short (Posix) mode
	if _, _ := flag.to_struct[Params](posix_and_gnu_args_with_subcmd,
		skip:  1
		style: .short
	)
	{
		assert false, 'flags should not have reached this assert'
	} else {
		assert err.msg() == 'long delimiter `--` encountered in flag `--device=two` in short (POSIX) style parsing mode'
	}

	// Test double mapping of flags
	if _, _ := flag.to_struct[Params](posix_args_error, skip: 1) {
		assert false, 'flags should not have reached this assert'
	} else {
		assert err.msg() == 'flag `-m gnu` is already mapped to field `linker_option` via `-m windows`'
	}

	for e_num in all_style_enums {
		// Test no match for non-flag as first arg (usually the `/path/to/executable`) - which must be skipped with `.skip`
		if _, no_matches := flag.to_struct[Params](posix_and_gnu_args_with_subcmd,
			style: e_num
		)
		{
			assert no_matches == ['/path/to/exe', 'subcmd'] // index 0 = executable, index 1 = subcmd
		}
	}

	for e_num in posix_gnu_style_enums {
		if _, _ := flag.to_struct[Params](mixed_args, skip: 1, style: e_num) {
			assert false, 'flags should not have reached this assert'
		} else {
			if e_num == .short {
				// `-version` is a cluster of the short flags `-v -e -r -s -i -o -n` in POSIX style
				assert err.msg() == 'unknown flag `-e` in short flag cluster `-version`'
			} else if e_num == .long {
				assert err.msg() == 'short delimiter `-` encountered in flag `-vv` in long (GNU) style parsing mode'
			} else {
				assert err.msg() == 'flag `-m {map: 2, ml-q:"hello"}` is already mapped to field `linker_option` via `-m 2`'
			}
			assert true
		}
	}
	if _, no_matches := flag.to_struct[LongConfig](gnu_args_error, style: .long) {
		assert no_matches == ['oo']
	} else {
		assert false, 'flags should not have reached this assert'
	}

	if _, _ := flag.to_struct[LongConfig](['--version=1.2.3'], style: .long) {
		assert false, 'flags should not have reached this assert'
	} else {
		assert err.msg() == 'flag `--version=1.2.3` can not be assigned to bool field "show_version"'
	}
	if _, no_matches := flag.to_struct[IgnoreConfig](ignore_args_error, style: .long) {
		assert no_matches == ['--some-test=ouch']
	}
}

fn test_flag_no_error_messages_when_relaxed() {
	// Test that there's no errors in `mode: .relaxed`
	_, no_matches1 := flag.to_struct[Params](posix_and_gnu_args_with_subcmd,
		skip:  1
		style: .short
		mode:  .relaxed
	)!
	assert no_matches1 == ['subcmd', '--device=two', '--amount=8']

	_, no_matches2 := flag.to_struct[LongConfig](gnu_args_error,
		style: .long
		mode:  .relaxed
	)!
	assert no_matches2 == ['oo']

	if _, _ := flag.to_struct[LongConfig](['--version=1.2.3'],
		style: .long
		mode:  .relaxed
	)
	{
		assert false, 'flags should not have reached this assert'
	} else {
		// Type errors should not be ignored, only non-matching flags/args
		assert err.msg() == 'flag `--version=1.2.3` can not be assigned to bool field "show_version"'
	}

	_, no_matches3 := flag.to_struct[IgnoreConfig](ignore_args_error,
		style: .long
		mode:  .relaxed
	)!
	assert no_matches3 == ['--some-test=ouch']
}

const one_ok_gnu_arg_no_tail = ['-flip', '--g', '/path/to', '--mix', '-ver']
const two_ok_gnu_arg_no_tail = ['-flip', '--g', '--sound=blop', '/path/to', '--mix', '-ver']

const one_ok_gnu_arg_tail = ['-flip', '--g', '/path/to', '--mix', '-ver', 'tail']
const two_ok_gnu_arg_tail = ['-flip', '--g', '--sound=blop', '/path/to', '--mix', '-ver', 'tail']

struct RelaxedConfig {
	mix   bool
	sound string
	beep  bool
	path  string @[tail]
}

fn test_flag_relaxed_mode() {
	// Test `mode: .relaxed`
	config1, no_matches1 := flag.to_struct[RelaxedConfig](one_ok_gnu_arg_no_tail, mode: .relaxed)!
	assert config1.mix == true
	assert config1.sound == ''
	assert config1.beep == false
	assert config1.path == ''
	assert no_matches1 == ['-flip', '--g', '/path/to', '-ver']

	config2, no_matches2 := flag.to_struct[RelaxedConfig](two_ok_gnu_arg_no_tail, mode: .relaxed)!
	assert config2.mix == true
	assert config2.sound == 'blop'
	assert config2.beep == false
	assert config2.path == ''
	assert no_matches2 == ['-flip', '--g', '/path/to', '-ver']

	config3, no_matches3 := flag.to_struct[RelaxedConfig](one_ok_gnu_arg_tail, mode: .relaxed)!
	assert config3.mix == true
	assert config3.sound == ''
	assert config3.beep == false
	assert config3.path == 'tail'
	assert no_matches3 == ['-flip', '--g', '/path/to', '-ver']

	config4, no_matches4 := flag.to_struct[RelaxedConfig](two_ok_gnu_arg_tail, mode: .relaxed)!
	assert config4.mix == true
	assert config4.sound == 'blop'
	assert config4.beep == false
	assert config4.path == 'tail'
	assert no_matches4 == ['-flip', '--g', '/path/to', '-ver']
}

const edge_case = ['appimage', '-v', '3', '-o', '/tmp/lol.appimage', '/home/user/Projects/game/']

pub struct AppImageOptions {
pub:
	verbosity    int  @[short: v; xdoc: 'Verbosity level 1-3']
	dump_usage   bool @[long: help; short: h; xdoc: 'Show this help message and exit']
	show_version bool @[long: version; xdoc: 'Output version information and exit']
pub mut:
	input  string   @[tail]
	output string   @[short: o; xdoc: 'Path to output (dir/file)']
	assets []string @[short: a; xdoc: 'Asset dir(s) to include in build']
}

fn test_edge_case() {
	aio, no_matches := flag.to_struct[AppImageOptions](edge_case, skip: 1)!
	assert aio.verbosity == 3
	assert aio.output == '/tmp/lol.appimage'
	assert aio.input == '/home/user/Projects/game/'
	assert aio.dump_usage == false
	assert aio.show_version == false
	assert aio.assets == []
	assert no_matches == []
}

struct InvalidShortAlias {
	verbose bool @[short: verb]
}

fn test_to_struct_reports_invalid_short_alias() {
	flag.to_struct[InvalidShortAlias]([]string{}) or {
		assert err.msg() == 'attribute @[short: verb] on InvalidShortAlias.verbose can only be a single character'
		return
	}
	assert false
}
