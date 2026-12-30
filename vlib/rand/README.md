# Description

The V `rand` module provides two main ways in which users can generate pseudorandom numbers:

## Direct Access Through The `rand` Module

```
// Import the rand module
import rand

...

// Optionally seed the default generator
rand.seed([u32(3223878742), 1732001562])

...

// Use the top-level functions
rand.u32n(100)!
rand.int() // among others ...
```

## Through A Generator Of Choice

```
// Import the rand module
import rand
import rand.seed

// Import the module of the generator you want to use
import rand.pcg32

...

// Initialise the generator struct (note the `mut`)
mut rng := &rand.PRNG(pcg32.PCG32RNG{})

// Optionally seed the generator
rng.seed(seed.time_seed_array(pcg32.seed_len))

...

// Use functions of your choice
rng.u32n(100)!
rng.int() // among others ...
```

## Sampling characters and arrays

`ascii(len)` samples all 94 visible ASCII characters (codes 33–126), including `[` and `]`.
Adding these brackets changes the strings produced by `ascii` for a fixed seed.

With default bounds, `shuffle` leaves an empty array unchanged and `shuffle_clone` returns an
empty array. Choosing zero elements from an empty array with `choose` also succeeds.

## Integer ranges

`intn(max)` accepts any positive `int` bound, including bounds above `max_u32` on platforms
with 64-bit `int`. The signed range functions `int_in_range`, `i32_in_range` and `i64_in_range`
accept any representable endpoints with `min < max`. The lower endpoint is included and the
upper endpoint is excluded. For example, `rand.i64_in_range(min_i64, max_i64)!` can return
`min_i64` through `max_i64 - 1`.

## Seed Ownership For The Default Generator

`rand.new_default()` uses a fresh time-based seed when `seed_` is omitted or empty.
The empty default configuration does not retain an allocated seed array.
A nonempty explicit seed must contain two `u32` values. The function copies those values
into the generator and leaves the seed array owned by the caller on every backend.
The caller may reuse, modify or free that array after `new_default` returns. With `-gc none`,
release explicitly allocated seed arrays when they are no longer needed. Temporary seeds
created inside `new_default` for clock seeding are released by the function itself.

## More Information

You can change the default generator to a different one. The only requirement is that
the generator must implement the `PRNG` interface. See `get_current_rng()` and `set_rng()`.

> **Note**
> The global PRNG is not thread safe. It is recommended to use separate generators for
> separate threads in multi-threaded applications.

There are only a few extra functions that are defined only in this top-level `rand` module.
Otherwise, there is feature parity between the generator functions and the top-level functions.

`uuid_v7()` and `UUIDSession.next()` encode Unix milliseconds in the 48-bit timestamp
field required by [RFC 9562](https://www.rfc-editor.org/rfc/rfc9562.html#section-5.7).
Sessions use the 12-bit `rand_a` field for a 6-bit submillisecond fraction and
a 6-bit counter that wraps after 64 calls.

The top-level `uuid_v4()`, `uuid_v7()`, `ulid()` and `ulid_at_millisecond()` functions and
`UUIDSession.next()` take their random bits from the operating system, not from the default PRNG.
`rand.seed()` and `rand.set_rng()` do not affect them. These functions panic if the system can not
provide random bytes. For reproducible ULIDs, call `ulid_at_millisecond()` on a seeded generator.
On JavaScript, `ulid()` and `ulid_at_millisecond()` use Web Crypto to generate the random
part of the 26-character identifier.

# General Background

A PRNG is a Pseudo Random Number Generator.
Computers cannot generate truly random numbers without an external source of noise or entropy.
We can use algorithms to generate sequences of seemingly random numbers,
but their outputs will always be deterministic, according to the seed values.

This is often useful for simulations that need the same starting seeds.
You may be debugging a program and want to restart it with the same
seeds, or you want to verify a working program is still
operating identically after compiler or operating system updates.

If you need truly random numbers that are going to be used for cryptography,
use the `crypto.rand` module.

# Seeding Functions

All the generators are initialized with time-based seeds.
The helper functions publicly available in `rand.seed` module are:

1. `time_seed_array()` - returns a `[]u32` that can be directly plugged into the `seed()` functions.
2. `time_seed_32()` and `time_seed_64()` - 32-bit and 64-bit values respectively
   that are generated from the current time.

When composing your own seeds, use "typical" u32 numbers, not small numbers. This
is especially important for PRNGs with large state, such as `mt19937`. You can create
random unsigned integers with openssl `rand` or with `v repl` as follows:

```
$ openssl rand -hex 4
e3655862
$ openssl rand -hex 4
97c4b1db
$ v repl
>>> import rand
>>> [rand.u32(),rand.u32()]
[2132382944, 2443871665]
```

# Caveats

Note that the `sys.SysRNG` struct (in the C backend) uses `C.srand()` which sets the seed globally.
Consequently, all instances of the RNG will be affected.
This problem does not arise for the other RNGs.
A workaround (if you _must_ use the libc RNG) is to:

1. Seed the first instance.
2. Generate all values required.
3. Seed the second instance.
4. Generate all values required.
5. And so on...

# Notes

[Math interval](<https://en.wikipedia.org/wiki/Interval_(mathematics)#Including_or_excluding_endpoints>)
notation is used throughout the function documentation to denote what numbers ranges include.

An example of `[0, max)` thus denotes a range with all possible values
between `0` and `max` **including** 0 but **excluding** `max`.

## Zipf distribution

`rand.zipf(s: 1.5, v: 1.0, n: 1000)!` draws a rank from `0` through `n - 1`,
with probability proportional to `(v + rank)^(-s)`. The exponent `s` must be finite
and positive; the finite offset `v` must be at least one, and `n` must be positive.
Invalid configurations return an error. Reseeding reproduces the sequence.

For repeated draws, construct `mut z := rng.new_zipf(s: 1.5, v: 1.0, n: 1000)!`
and call `z.next()`. Construction stores an O(n) cumulative distribution;
each draw uses O(log n) binary search. The convenience `rand.zipf` call constructs
a new distribution for every draw.
