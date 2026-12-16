import v.tests.testdata.generic_match_values as bpe

type MatchDumpChoice = int | string

type MatchDumpValue = bpe.Tokenizer | string

fn match_identity[T](value T) T {
	return value
}

fn match_optional_identity[T](value T, present bool) ?T {
	if !present {
		return none
	}
	return value
}

fn match_result_identity[T](value T, success bool) !T {
	if !success {
		return error('no value')
	}
	return value
}

fn match_reference[T](value &T) &T {
	return value
}

fn match_mut_value(mut value bpe.Tokenizer, choice int) bpe.Tokenizer {
	return match choice {
		0 { value }
		else { value }
	}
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

fn test_parenthesized_inferred_generic_match_arms() {
	for choice in 0 .. 2 {
		first := match choice {
			0 { (bpe.identity(bpe.Tokenizer{11})) }
			else { bpe.Tokenizer{12} }
		}
		last := match choice {
			0 { bpe.Tokenizer{11} }
			else { (bpe.identity(bpe.Tokenizer{12})) }
		}
		assert first.value == 11 + choice
		assert last.value == 11 + choice
	}
}

fn test_parenthesized_nested_generic_match_argument() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { match_identity((bpe.identity(bpe.Tokenizer{11}))) }
			else { bpe.Tokenizer{12} }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_optional_generic_match_arm_with_fallback() {
	for present in [false, true] {
		for choice in 0 .. 2 {
			tokenizer := match choice {
				0 { match_optional_identity(bpe.Tokenizer{11}, present) or { bpe.Tokenizer{13} } }
				else { bpe.Tokenizer{12} }
			}
			expected := if choice == 1 {
				12
			} else if present {
				11
			} else {
				13
			}
			assert tokenizer.value == expected
		}
	}
}

fn test_result_generic_match_arm_with_fallback() {
	for success in [false, true] {
		for choice in 0 .. 2 {
			tokenizer := match choice {
				0 { match_result_identity(bpe.Tokenizer{11}, success) or { bpe.Tokenizer{13} } }
				else { bpe.Tokenizer{12} }
			}
			expected := if choice == 1 {
				12
			} else if success {
				11
			} else {
				13
			}
			assert tokenizer.value == expected
		}
	}
}

fn test_dumped_inferred_generic_match_arm() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { dump(bpe.identity(bpe.Tokenizer{11})) }
			else { bpe.Tokenizer{12} }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_dereferenced_inferred_generic_match_arm() {
	for choice in 0 .. 2 {
		tokenizer := match choice {
			0 { *(match_reference(&bpe.Tokenizer{11})) }
			else { bpe.Tokenizer{12} }
		}
		assert tokenizer.value == 11 + choice
	}
}

fn test_parenthesized_mut_parameter_match_value() {
	mut tokenizer := bpe.Tokenizer{23}
	for choice in 0 .. 2 {
		assert match_mut_value(mut tokenizer, choice).value == 23
	}
}

fn test_dumped_generic_call_in_smartcast_match_arms() {
	for choice in [MatchDumpChoice(0), MatchDumpChoice('text')] {
		first := match choice {
			int { dump(bpe.identity(bpe.Tokenizer{11})) }
			string { bpe.Tokenizer{12} }
		}
		last := match choice {
			int { bpe.Tokenizer{11} }
			string { dump(bpe.identity(bpe.Tokenizer{12})) }
		}
		expected := if choice is int { 11 } else { 12 }
		assert first.value == expected
		assert last.value == expected
	}
}

fn test_nested_dumped_generic_call_in_smartcast_match_arm() {
	for choice in [MatchDumpChoice(0), MatchDumpChoice('text')] {
		tokenizer := match choice {
			int { dump((dump(bpe.identity(bpe.Tokenizer{11})))) }
			string { bpe.Tokenizer{12} }
		}
		expected := if choice is int { 11 } else { 12 }
		assert tokenizer.value == expected
	}
}

fn test_dumped_generic_call_in_smartcast_if_branch() {
	for choice in [MatchDumpChoice(0), MatchDumpChoice('text')] {
		tokenizer := if choice is int {
			dump(bpe.identity(bpe.Tokenizer{11}))
		} else {
			bpe.Tokenizer{12}
		}
		expected := if choice is int { 11 } else { 12 }
		assert tokenizer.value == expected
	}
}

fn test_dumped_smartcast_value_keeps_variant_type() {
	for value in [MatchDumpValue(bpe.Tokenizer{23}), MatchDumpValue('text')] {
		tokenizer := match value {
			bpe.Tokenizer { dump(value) }
			string { bpe.Tokenizer{24} }
		}
		if_tokenizer := if value is bpe.Tokenizer {
			dump(value)
		} else {
			bpe.Tokenizer{24}
		}
		expected := if value is bpe.Tokenizer { 23 } else { 24 }
		assert tokenizer.value == expected
		assert if_tokenizer.value == expected
	}
}
