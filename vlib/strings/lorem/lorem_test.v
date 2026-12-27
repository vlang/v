module lorem

fn test_lorem_generate_basic() {
	output := generate(LoremCfg{
		paragraphs:              2
		sentences_per_paragraph: 3
		words_per_sentence:      5
	})
	assert output.len > 0
	// 2 paragraphs should be separated by "\n\n"
	assert output.count('\n\n') == 1
}

fn test_lorem_generate_deterministic() {
	cfg := LoremCfg{
		rng_seed:   12345
		paragraphs: 1
	}
	out1 := generate(cfg)
	out2 := generate(cfg)
	assert out1 == out2
}

fn test_lorem_generate_counts() {
	cfg := LoremCfg{
		paragraphs: 3
	}
	output := generate(cfg)
	// There should be 2 separators for 3 paragraphs
	assert output.count('\n\n') == 2
}

fn test_lorem_custom_corpus() {
	// 'bard' is shakespeare
	cfg := LoremCfg{
		corpus_name: 'bard'
		rng_seed:    999
		paragraphs:  1
	}
	output := generate(cfg)
	assert output.len > 0
	// Hard to check exact content due to randomness, but it should not crash
}

fn test_markov_order_below_one_is_clamped() {
	for order in [0, -1, -5] {
		out := generate(LoremCfg{
			markov_order: order
			rng_seed:     7
			paragraphs:   1
		})
		assert out.len > 0, 'markov_order ${order}'
	}
	zero := generate(LoremCfg{
		markov_order: 0
		rng_seed:     7
		paragraphs:   1
	})
	one := generate(LoremCfg{
		markov_order: 1
		rng_seed:     7
		paragraphs:   1
	})
	assert zero == one
}

fn test_lorem_vary() {
	// lorem_vary is private, effectively testing internal logic
	// base 10, min 5
	// delta = 10 * 0.2 = 2
	// range = [-2, 2]
	// result = 10 + [-2, 2] -> [8, 12]
	// We can't guarantee a specific value, but we can check bounds
	mut rng := LorumRNG{
		seed: 12345
	}
	for _ in 0 .. 100 {
		val := lorem_vary(mut rng, 10, 5)
		assert val >= 8
		assert val <= 12
	}
}

fn test_lorem_tokenize() {
	text := 'Hello\nWorld  Test'
	tokens := lorem_tokenize(text)
	assert tokens == ['Hello', 'World', 'Test']
}

fn test_long_seed_uses_last_markov_order_words() {
	for order in [2, 1] {
		out := generate(
			corpus_name:             'lorem'
			markov_order:            order
			seed_text:               'one two lorem ipsum'
			paragraphs:              1
			sentences_per_paragraph: 1
			words_per_sentence:      3
		)
		assert out.starts_with('Dolor ')
		assert out.split(' ').len == 3
		if order == 2 {
			assert out == 'Dolor sit amet.'
		}
	}
}
