module util

fn test_suggestion_say_recommends_a_close_match() {
	suggestion := new_suggestion('prntln', ['println', 'printf', 'panic'], SuggestionParams{})
	message := suggestion.say('unknown function `prntln`')
	assert message.starts_with('unknown function `prntln`.')
	assert message.contains('Did you mean')
	assert message.contains('println')
}

fn test_suggestion_say_lists_one_possibility_below_the_threshold() {
	suggestion := new_suggestion('zzz', ['abc'], SuggestionParams{ similarity_threshold: f32(2) })
	message := suggestion.say('unknown name `zzz`')
	assert message.contains('1 possibility')
	assert message.contains('abc')
}

fn test_suggestion_say_lists_several_possibilities() {
	params := SuggestionParams{ similarity_threshold: f32(2) }
	suggestion := new_suggestion('zzz', ['abc', 'def'], params)
	message := suggestion.say('unknown name `zzz`')
	assert message.contains('2 possibilities')
	assert message.contains('abc')
	assert message.contains('def')
}

fn test_suggestion_say_without_candidates_keeps_the_message() {
	suggestion := new_suggestion('wanted', [], SuggestionParams{})
	assert suggestion.say('plain message') == 'plain message'
}

fn test_suggestion_say_never_recommends_a_type_spelling() {
	suggestion := new_suggestion('Foo', ['[]Foo'], SuggestionParams{ similarity_threshold: f32(0) })
	message := suggestion.say('unknown type `Foo`')
	assert !message.contains('Did you mean')
	assert message.contains('[]Foo')
}

fn test_suggestion_say_stops_listing_at_twenty_five_possibilities() {
	mut possibilities := []string{cap: 30}
	for i in 0 .. 30 {
		possibilities << 'candidate_${i}'
	}
	suggestion := new_suggestion('target', possibilities, SuggestionParams{
		similarity_threshold: f32(2)
	})
	assert suggestion.say('unknown `target`') == 'unknown `target`'
}
