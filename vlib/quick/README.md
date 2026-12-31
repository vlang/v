# quick

Module `quick` is V's equivalent of Go's `testing/quick`: property-based
testing with deterministic seeded generators for `bool`, `int`, `f64`,
and `string`.

`IntGenerator` generates integers in `[lo, hi)`, including intervals wider
than `max_int`. If `hi <= lo`, it returns `lo`.

The generator's modular arithmetic is intentional. `-check-overflow` builds
produce the same seeded sequence and support the same signed integer intervals.

## Shrinking

When a property fails, `check()` shrinks the counterexample before reporting
it. The random draws of the failing case are treated as a sequence, and that
sequence is greedily shortened and minimized while the property keeps failing.
The reported value is the smallest one the shrinker found, together with a
replay token:

```text
quick: counterexample after 3 cases: "aaaa" (shrunk from 57 draws; replay: qk1.…)
```

`check_report()` returns the same information as data:

```v ignore
mut g := quick.StringGenerator{ max_len: 64 }
report := quick.check_report(mut g, fn (s string) bool {
	return s.len < 4
}, quick.Config{ seed: 7 })
if f := report.failure {
	println('counterexample: ${f.value}')
	println('replay with: ${f.token()}')
}
```

The shrinker is a bounded greedy search, not a proof of global minimality:
it only accepts a candidate when the property still fails on it, and it
performs at most `Config.max_shrinks` replays.

## Replay

A `Failure` token encodes the generator state and the exact draws of the
failing case. It is versioned and checksummed, so malformed or truncated
tokens are rejected. `replay()` runs a token again:

```v ignore
v := quick.replay(mut g, fn (s string) bool {
	return s.len < 4
}, token)!
```

If the property no longer fails, or the generator consumes a different
number of draws, `replay()` returns an error instead of silently passing.
A token detects drift; it does not replace a regression test. Tokens are
hexadecimal text and grow with the number of draws (about 18 characters per
draw), so very long counterexamples produce long tokens.

## Configuration

`Config` tunes a run:

```v ignore
quick.Config{
	seed:        7
	max_count:   100
	shrink:      true
	max_shrinks: 1_000
}
```

Shrinking is on by default. `max_shrinks` bounds the number of candidate
replays, which also bounds the time spent shrinking an expensive property.
