import v.tests.testdata.generic_match_values as bpe

fn match_identity[T](value T) T {
	return value
}

fn test_inferred_generic_call_in_first_match_arm() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { bpe.identity(bpe.Tokenizer{11}) }
			else { bpe.Tokenizer{12} }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_inferred_generic_call_in_last_match_arm() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { bpe.Tokenizer{11} }
			else { bpe.identity(bpe.Tokenizer{12}) }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_inferred_generic_calls_in_both_match_arms() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { bpe.identity(bpe.Tokenizer{11}) }
			else { bpe.identity(bpe.Tokenizer{12}) }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_local_generic_call_in_match_arm() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { match_identity(bpe.Tokenizer{11}) }
			else { bpe.Tokenizer{12} }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_explicit_generic_call_in_match_arm() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { bpe.identity[bpe.Tokenizer](bpe.Tokenizer{11}) }
			else { bpe.Tokenizer{12} }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_non_generic_match_arms_keep_imported_struct_type() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { bpe.Tokenizer{11} }
			else { bpe.Tokenizer{12} }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_generic_and_non_generic_if_arms_keep_imported_struct_type() {
	for choice in 0 .. 2 {
		generic := if choice == 0 { bpe.identity(bpe.Tokenizer{11}) } else { bpe.Tokenizer{12} }
		plain := if choice == 0 { bpe.Tokenizer{11} } else { bpe.Tokenizer{12} }
		assert generic.value == 11 + choice
		assert plain.value == 11 + choice
	}
}

fn test_inferred_generic_match_arm_preserves_non_integer_values() {
	for choice in 0 .. 2 {
		number := match choice {
			0 { bpe.identity(1.5) }
			else { 2.5 }
		}
		text := match choice {
			0 { bpe.identity('first') }
			else { 'second' }
		}
		assert number == 1.5 + choice
		assert text == ['first', 'second'][choice]
	}
}
