import flag

struct UnixConfig {
	all       bool   @[short: a]
	brief     bool   @[short: b]
	verbose   bool   @[short: v]
	output    string @[short: o]
	force     bool   @[short: f]
	count     int    @[short: c]
	long_name string @[long: 'long-name']
}

fn test_unix_long_and_short_flags() {
	config, _ := flag.to_struct[UnixConfig](['--all', '-v', '--long-name', 'hello', '-o', 'app.out'],
		style: .unix
	)!
	assert config.all
	assert config.verbose
	assert config.long_name == 'hello'
	assert config.output == 'app.out'
	assert !config.brief
}

fn test_unix_bundled_bool_flags() {
	config, _ := flag.to_struct[UnixConfig](['-abv'], style: .unix)!
	assert config.all
	assert config.brief
	assert config.verbose
	assert config.output == ''
}

fn test_unix_attached_short_value() {
	config, _ := flag.to_struct[UnixConfig](['-oapp.out'], style: .unix)!
	assert config.output == 'app.out'
	assert config.count == 0
}

fn test_unix_separate_short_value() {
	config, _ := flag.to_struct[UnixConfig](['-o', 'app.out', '-c', '7'], style: .unix)!
	assert config.output == 'app.out'
	assert config.count == 7
}

fn test_unix_bundle_with_attached_value() {
	config, _ := flag.to_struct[UnixConfig](['-abvoapp.out'], style: .unix)!
	assert config.all
	assert config.brief
	assert config.verbose
	assert config.output == 'app.out'
}

fn test_unix_bundle_with_separate_value() {
	config, _ := flag.to_struct[UnixConfig](['-abvo', 'app.out'], style: .unix)!
	assert config.all
	assert config.brief
	assert config.verbose
	assert config.output == 'app.out'
}

struct UnixArrayConfig {
	all      bool     @[short: a]
	includes []string @[short: i]
}

fn test_unix_missing_value_is_an_error() {
	for args in [['-o'], ['-ao'], ['-abvo'], ['-v', '-abc']] {
		flag.to_struct[UnixConfig](args, style: .unix) or {
			assert err.msg().contains('expects an argument'), '${args}: ${err}'
			continue
		}
		assert false, 'expected an error for ${args}'
	}
	flag.to_struct[UnixArrayConfig](['-ai'], style: .unix) or {
		assert err.msg().contains('expects an argument for `-i`'), err.msg()
		return
	}
	assert false, 'expected an error for a bundled array flag without a value'
}

fn test_unix_explicit_empty_value() {
	for args in [['-o', ''], ['-o', '', '-a'], ['-ao', ''], ['-bo', '', '-a']] {
		config, no_matches := flag.to_struct[UnixConfig](args, style: .unix)!
		assert config.output == '', '${args}'
		assert config.all == args.any(it.contains('a')), '${args}'
		assert no_matches == [], '${args}'
	}
}

fn test_unix_explicit_empty_array_value() {
	for args in [['-i', ''], ['-i', '', '-a'], ['-ai', '']] {
		config, no_matches := flag.to_struct[UnixArrayConfig](args, style: .unix)!
		assert config.includes == [''], '${args}'
		assert config.all == args.any(it.contains('a')), '${args}'
		assert no_matches == [], '${args}'
	}
	config, no_matches := flag.to_struct[UnixArrayConfig](['-i', 'x', '-i', '', '-iy'],
		style: .unix
	)!
	assert config.includes == ['x', '', 'y']
	assert no_matches == []
	flag.to_struct[UnixArrayConfig](['-i'], style: .unix) or {
		assert err.msg().contains('expects an argument')
		return
	}
	assert false, 'expected an error for an array flag without a value'
}

fn test_unix_empty_value_other_styles_unchanged() {
	for style in [flag.Style.short, .short_long] {
		config, no_matches := flag.to_struct[UnixConfig](['-ao', ''], style: style)!
		assert config.all
		assert config.output == ''
		assert no_matches == [''], '${style}'
		flag.to_struct[UnixArrayConfig](['-i', ''], style: style) or {
			assert err.msg().contains('expects an argument')
			continue
		}
		assert false, 'expected an error for an empty array value in ${style}'
	}
}

fn test_unix_bundled_array_flag_takes_value() {
	config, _ := flag.to_struct[UnixArrayConfig](['-ai', 'x', '-iy'], style: .unix)!
	assert config.all
	assert config.includes == ['x', 'y']
}

fn test_unix_long_flag_with_equals() {
	config, _ := flag.to_struct[UnixConfig](['--long-name=hello', '--output=app.out'],
		style: .unix
	)!
	assert config.long_name == 'hello'
	assert config.output == 'app.out'
}

fn test_unix_rejects_single_dash_long_name() {
	_, _ := flag.to_struct[UnixConfig](['-all'], style: .unix) or {
		assert err.msg().contains('unknown flag')
		return
	}
	assert false, 'expected an error for single dash long flag in unix style'
}

fn test_unix_default_short_long_style_unchanged() {
	config, _ := flag.to_struct[UnixConfig](['-long-name', 'hello'])!
	assert config.long_name == 'hello'
}

fn test_unix_doc_includes_short_and_long_flags() {
	doc := flag.to_doc[UnixConfig](style: .unix)!
	assert doc.contains('-o, --output')
	assert doc.contains('-a, --all')
}
