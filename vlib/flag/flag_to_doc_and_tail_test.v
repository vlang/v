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
