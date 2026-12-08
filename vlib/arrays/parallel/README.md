## Description

`arrays.parallel` runs work over an array in parallel:

- `amap(input, worker, params)` returns the results of applying `worker` to
  every element.
- `run(input, worker, params)` calls `worker` for every element for its side
  effects.

`Params` is `@[params]` and sets `workers`, the number of parallel workers;
0 (the default) uses `runtime.nr_jobs()`, which honours the `VJOBS`
environment variable.

```v
import arrays.parallel

fn main() {
	squares := parallel.amap([1, 2, 3], fn (x int) int {
		return x * x
	})
	assert squares.len == 3
}
```
