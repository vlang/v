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
