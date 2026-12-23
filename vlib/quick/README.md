# quick

Module `quick` is V's equivalent of Go's `testing/quick`: property-based
testing with deterministic seeded generators for `bool`, `int`, `f64`,
and `string`.

`IntGenerator` generates integers in `[lo, hi)`, including intervals wider
than `max_int`. If `hi <= lo`, it returns `lo`.

The generator's modular arithmetic is intentional. `-check-overflow` builds
produce the same seeded sequence and support the same signed integer intervals.

## Shrinking and replay

A failing case is shrunk before it is reported: the recorded draw tape is
shortened and its draws are lowered while the property keeps failing. Every
candidate is re-checked, so a report never accepts a passing case.

`check_report` returns the minimal failure and a replay token; `replay`
reproduces it. `check` fails with the same information in its error message.

```v
import quick

fn main() {
	mut g := quick.StringGenerator{ max_len: 16 }
	report := quick.check_report(mut g, fn (s string) bool {
		return s.len < 4
	}, seed: 7) or {
		println('property held')
		return
	}
	println('minimal counterexample: ${report.failure.rendered}')
	failure := quick.replay(mut g, fn (s string) bool {
		return s.len < 4
	}, report.token) or {
		panic(err)
	}
	println('replayed: ${failure.value}')
}
```

A token that no longer fails, or whose checksum does not match, is rejected:
tokens are only valid for the generator and property that produced them.
