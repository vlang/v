## Description

`strings.lorem` generates placeholder text. `generate(cfg)` returns a string
built from `LoremCfg`, which is `@[params]`:

- `words_per_sentence` (10), `sentences_per_paragraph` (5) and `paragraphs`
  (3) control the size of the result.
- `markov_order` (2), `corpus_name` and `seed_text` select the text model and
  its seed. If the seed phrase is longer than the order, generation starts
  from its last `markov_order` words.
- `rng_seed` makes the output reproducible.

```v
import strings.lorem

fn main() {
	text := lorem.generate(paragraphs: 1, words_per_sentence: 6, rng_seed: 42)
	println(text)
}
```
