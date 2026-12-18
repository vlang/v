## Description

`x.benchmark` is a small benchmarking harness. `setup(bench_func, params)`
wraps a `fn () !` in a `Benchmark`, and `Benchmark.run()` measures it.

`BenchmarkDefaults` is `@[params]`, so its fields can be passed directly:
`duration` (how long to measure, one second by default), `is_parallel` (run
each iteration in its own coroutine) and `n` (a fixed iteration count). The
`Benchmark` collects the results in `benchmark_result`, together with
`bench_time`, the iteration count `n`, `failed` and the memory/allocation
counters.

```v
import x.benchmark

fn work() ! {}

fn main() {
	mut b := benchmark.setup(work, n: 100) or { panic(err) }
	b.run()
	println('${b.n} iterations in ${b.bench_time}')
}
```
