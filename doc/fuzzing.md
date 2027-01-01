# Fuzzing

V has no built-in fuzz engine. A fuzzer is an external program that generates inputs and
watches for crashes; V's side of the contract is a small harness and deterministic replay.

## The harness convention

A harness is an ordinary V program in a file named `<name>_fuzz.v`:

- `main` reads a file path from `os.args[1]`, or stdin when there is no argument.
- It passes the bytes to the code under test.
- It exits non-zero when the code under test fails: a panic, an abort, a failed `assert`,
  or a broken invariant.
- It exits 0 for invalid input that the code under test rejects cleanly. A fuzzer
  produces mostly invalid input, and that is not a bug.

The fuzzer only runs the program with different inputs; it needs to know nothing about V.

`vlib/v/fuzz/scanner_parser.v` is the in-repo reference harness. It reads V source from
`os.args[1]` or stdin, caps the input size, writes it to a temporary file, and runs the V
parser on it.

```v
import io
import os

// parse is the code under test: it rejects invalid input, but never panics.
fn parse(input string) !int {
	if input.len > 1024 {
		return error('input too long')
	}
	return input.len
}

fn main() {
	data := if os.args.len > 1 {
		os.read_bytes(os.args[1]) or { exit(1) }
	} else {
		io.read_all(reader: os.stdin()) or { exit(1) }
	}
	n := parse(data.bytestr()) or {
		return // invalid input: not a failure for the fuzzer
	}
	assert n <= data.len // an invariant for every input that parses
}
```

## Seeded randomized tests

A finding is only useful when it can be replayed. Record the input, and when the input
comes from a generator, record the seed. V tests read that seed from `VTEST_SEED`:

```v oksyntax
import os
import rand

seed := os.getenv('VTEST_SEED').u64() // 0 when unset
rand.seed([u32(seed), u32(seed >> 32)])
```

Put those two lines at the start of a test function, then generate inputs with
`rand.bytes`, `rand.intn`, `rand.string` or `rand.element`:

```v oksyntax
import os
import rand

fn test_seeded_inputs() {
	seed := os.getenv('VTEST_SEED').u64() // 0 when unset
	rand.seed([u32(seed), u32(seed >> 32)])
	for _ in 0 .. 100 {
		n := rand.intn(32) or { 0 }
		data := rand.bytes(n) or { []u8{} }
		text := rand.string(n)
		tag := rand.element(['small', 'medium', 'large']) or { '' }
		assert data.len == n && text.len == n
		assert tag in ['small', 'medium', 'large']
	}
}
```

Seed once, before the loop: reseeding inside it repeats the same sequence and hides the
bug. Replay a failure with a fixed seed, e.g. `VTEST_SEED=12345 v random_test.v` (on
Windows PowerShell, set `$env:VTEST_SEED = '12345'` first).

## Property patterns

A property states what must hold for every input, not what one input returns. Three
patterns cover most targets.

### Round-trip

Encode then decode, or parse then format then parse, and compare with the original.
Generate the original randomly:

```v oksyntax
import encoding.base64
import os
import rand

fn test_base64_round_trip() {
	seed := os.getenv('VTEST_SEED').u64()
	rand.seed([u32(seed), u32(seed >> 32)])
	for _ in 0 .. 100 {
		data := rand.bytes(32) or { []u8{} }
		assert base64.decode(base64.encode(data)) == data
	}
}
```

### Differential

Run two implementations on the same input. They must both accept and agree, or both
reject. This catches a fast path that drifts from a slow path, or two parsers for the
same format:

```v oksyntax
import json2

struct Point {
	x int
	y int
}

fn test_differential() {
	input := '{"x": 1, "y": 2}'
	from_json := json2.decode[Point](input) or { panic(err) }
	from_json5 := json2.decode_json5[Point](input) or { panic(err) }
	assert from_json == from_json5
}
```

### Never panics on arbitrary bytes

The weakest property, and the one a fuzz harness checks: every byte sequence is valid
input, errors are fine, a crash is not:

```v oksyntax
import json2
import os
import rand

fn test_decode_never_panics() {
	seed := os.getenv('VTEST_SEED').u64()
	rand.seed([u32(seed), u32(seed >> 32)])
	for _ in 0 .. 1000 {
		data := rand.bytes(64) or { []u8{} }
		json2.decode[json2.Any](data.bytestr()) or { continue }
	}
}
```

`examples/fuzzing/json_fuzz.v` applies this property to json2, with the bytes coming
from a file or stdin, so an external fuzzer can drive it.
`examples/fuzzing/random_test.v` is a seeded randomized test.

## Why V has no built-in fuzz engine

The engine is external, and mature engines already do that job:

| Engine | What it adds |
| --- | --- |
| AFL++ | coverage feedback and a fork server |
| honggfuzz | coverage feedback, hardware counters and sanitizers |
| libFuzzer | in-process fuzzing with LLVM coverage |
| radamsa | input mutation, without feedback |

An engine depends on instrumentation, sanitizers and process control, which are platform-
and backend-specific. V supports many targets, so it provides what an engine cannot: a
harness that is just a V program, replay of a saved input, and the `_test.v` runner for
regression tests. The repo's own drivers show the split:
`cmd/tools/fuzz/fuzz_v_parser_with_radamsa.sh` pipes radamsa mutations into the V parser,
and `cmd/tools/fuzz/fuzz.sh` runs a stress program in a loop.

## Replaying a finding

An engine reports a crashing input (or a seed). Turn it into a regression:

```sh
# replay the saved input through the harness
v run examples/fuzzing/json_fuzz.v crash.json

# replay a generated input from its seed
VTEST_SEED=12345 v examples/fuzzing/random_test.v
```

Keep the smallest input that still fails. An input that no longer reproduces after a fix
is not a regression test: commit the input (or the seed) together with the fix.
