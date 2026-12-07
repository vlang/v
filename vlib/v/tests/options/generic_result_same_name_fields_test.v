import flag

struct FlagConfig {
	label string = 'initial'
}

fn test_generic_result_preserves_caller_fields_and_defaults() {
	parsed, rest := flag.to_struct[FlagConfig](['app', '-label=parsed', 'extra'],
		skip:  1
		style: .go_flag
	)!
	assert parsed.label == 'parsed'
	assert rest == ['extra']

	defaulted, no_args := flag.using[FlagConfig](FlagConfig{ label: 'default' }, ['app'],
		skip:  1
		style: .go_flag
	)!
	assert defaulted.label == 'default'
	assert no_args == []string{}

	library, _ := flag.using[flag.FlagConfig](flag.FlagConfig{ val_desc: 'library' }, ['app'],
		skip:  1
		style: .go_flag
	)!
	assert library.val_desc == 'library'
}
