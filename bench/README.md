# V Benchmarks

All benchmarks compiled with `v -prod` on Apple M5, 16 GB RAM, macOS (arm64).
V version: 0.5.1.

## GC: Boehm vs VGC

Compares Boehm GC (`-gc boehm`) against V's built-in concurrent tri-color
mark-and-sweep (`-gc vgc`).
5 iterations per test, median reported.

```
v run bench/bench_gc.v
```

```
  test                                             boehm       vgc     ratio
  ———————————————————————————————————————————— ————————— ————————— —————————
  small allocs (1000000x string)                   39 ms     48 ms    1.23x
  tree build+walk (depth=18, 10x)                  48 ms    118 ms    2.46x
  array grow (100x 100000 pushes)                   9 ms     26 ms    2.89x
  map insert (20x 10k entries)                     20 ms     27 ms    1.35x
  mixed workload (50 rounds)                       10 ms     16 ms    1.60x

  heap usage:
    boehm: 29856 KB allocated, 29296 KB free
    vgc:   131072 KB allocated, 0 KB free
```

Boehm is still 1.2x-2.9x faster across these workloads and uses ~4x less heap.

## Closures

Measures closure creation, invocation, multi-threaded creation, and memory overhead.

```
v -prod -o /tmp/bench_closure bench/bench_closure.v && /tmp/bench_closure
```

```
| Test Name                 | Iterations | Time(ms) | Ops/sec      |
|---------------------------|------------|----------|--------------|
| Normal Function Call      |  100000000 |        0 |  +inf Mop/s  |
| Small Closure Creation    |   10000000 |      188 | 53.19 Mop/s  |
| Medium Closure Creation   |   10000000 |      376 | 26.60 Mop/s  |
| Large Closure Creation    |    1000000 |      121 |  8.26 Mop/s  |
| Small Closure Call        |  100000000 |      136 | 735.29 Mop/s |
| Medium Closure Call       |  100000000 |      133 | 751.88 Mop/s |
| Large Closure Call        |   10000000 |       16 | 625.00 Mop/s |
| Multi-threaded Creation   |    1000000 |       95 | 10.53 Mop/s  |
```

Memory: ~69 bytes per closure (medium, 4 captured vars). Closure calls are ~625-750 Mop/s.

## String Deduplication

Compares four deduplication strategies on 10,000 strings with ~30% duplicates.

```
v -prod -o /tmp/bench_string_dedup bench/bench_string_dedup.v && /tmp/bench_string_dedup
```

```
Method 1 (basic array)          33 ms   7000 unique
Method 2 (pre-allocated array)  27 ms   7000 unique
Method 3 (map)                   0 ms   7000 unique
Method 4 (set)                   0 ms   7000 unique
```

Maps and sets are orders of magnitude faster than linear array search for deduplication.

## Vectors (Boids Simulation)

N-body boids simulation with 10,000 entities: cohesion, separation, and alignment.

```
v -prod -o /tmp/bench_vectors bench/vectors/vectors.v && /tmp/bench_vectors
```

```
~50 ms per run (after warmup)
```

## Crypto: ECDSA

Key generation, signing, and verification (1,000 iterations each).

```
v -prod -o /tmp/bench_ecdsa bench/crypto/ecdsa/ecdsa.v && /tmp/bench_ecdsa
```

```
Average key generation time:   9 µs
Average sign time:            11 µs
Average verify time:          30 µs
```

## ASCII string word ops (is_pure_ascii, to_lower_ascii, to_upper_ascii)

Compares the 64-bit word-at-a-time (SWAR) implementations of `is_pure_ascii`,
`to_lower_ascii` and `to_upper_ascii` against scalar references of the previous
byte loops, on 1MB strings alternated between two inputs over 100 rounds.
Measured on Windows 11 x64 with gcc -O3; timing uses `time.sys_mono_now()`
because Windows `time.ticks()` is quantized to ~15.6 ms.

```
v -prod -cc gcc -cflags -fno-lto -o bench_ascii_swar.exe bench/bench_ascii_swar.v
./bench_ascii_swar.exe
```

```
is_pure_ascii, 1MB x 100 (pure vs non-ASCII in last byte):
scalar                       77.69 ms  (acc 50)
string.is_pure_ascii         20.44 ms  (acc 50)
  speedup vs scalar: 3.80x

to_lower_ascii, 1MB x 100 (base vs uppercased):
scalar                       57.32 ms  (acc 104869200)
string.to_lower_ascii        41.13 ms  (acc 104869200)
  speedup vs scalar: 1.39x

to_upper_ascii, 1MB x 100 (base vs uppercased):
scalar                       49.47 ms  (acc 104866000)
string.to_upper_ascii        37.90 ms  (acc 104866000)
  speedup vs scalar: 1.31x
```

The word scan gives ~3.8x on `is_pure_ascii`, but only ~1.3x on the case folds,
because gcc auto-vectorizes the scalar byte loops. With tcc the word paths
measure 1.6-1.8x; the word loop is gated to `-prod` or tcc builds because
unoptimized gcc is faster with the byte loop.

## String word ops (equal_fold, hamming_distance)

Compares the 64-bit word-at-a-time (SWAR) fast paths in `strings.equal_fold` and
`strings.hamming_distance` against scalar references of the previous byte loops,
on 1MB strings, 100 alternating rounds per case. Measured on macOS arm64.

```
v -prod -cc gcc -cflags -fno-lto -o bench_string_swar.exe bench/bench_string_swar.v
./bench_string_swar.exe
```

```
equal_fold, equal-after-fold (1MB x 100):
scalar                         94 ms  (acc 50)
strings.equal_fold             23 ms  (acc 50)
  speedup vs scalar: 4.09x

hamming_distance, 10% differing (1MB x 100):
scalar                         21 ms  (acc 5242900)
strings.hamming_distance       16 ms  (acc 5242900)
  speedup vs scalar: 1.31x
```

The C compiler auto-vectorizes the scalar Hamming loop, so the word path gains less
there. With tcc the word paths measure about 3x (`equal_fold`) and 5.6x
(`hamming_distance`). Like the `to_lower_ascii` word loop, they are gated to `-prod`
or tcc builds and do not import the `simd` module, which would make every program
that imports `strings` (and so `os`) parse and check it.
