module tempname

fn test_unique_token_is_unique_across_sequential_calls() {
	mut seen := map[string]bool{}
	for _ in 0 .. 1000 {
		token := unique_token()
		assert token !in seen
		seen[token] = true
	}
}

fn compact_tokens_for_worker() []string {
	mut tokens := []string{cap: 100}
	for _ in 0 .. 100 {
		tokens << compact_unique_token()
	}
	return tokens
}

fn test_compact_unique_token_is_unique_across_workers() {
	mut workers := []thread []string{}
	for _ in 0 .. 8 {
		workers << spawn compact_tokens_for_worker()
	}
	mut seen := map[string]bool{}
	for tokens in workers.wait() {
		for token in tokens {
			assert token.split('.').len == 3
			assert token !in seen
			seen[token] = true
		}
	}
	assert seen.len == 800
}
