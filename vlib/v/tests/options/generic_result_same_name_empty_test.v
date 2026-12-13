import flag

struct FlagConfig {}

fn test_generic_result_preserves_empty_caller_type() {
	config, rest := flag.to_struct[FlagConfig](['app', 'extra'], skip: 1, style: .go_flag) or {
		panic(err)
	}
	assert config == FlagConfig{}
	assert rest == ['extra']
}
