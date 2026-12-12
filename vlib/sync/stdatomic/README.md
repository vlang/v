## Description

`sync.stdatomic` provides atomic operations and a generic `AtomicVal[T]`
wrapper on top of C11 atomics.

- `new_atomic(value)` and `atomic_value(value)` create an `AtomicVal[T]`.
- `AtomicVal` has `load`, `store`, `add`, `sub`, `swap` and
  `compare_and_swap` methods.
- Free functions operate on raw pointers: `load_u64`, `store_u64`, `add_u64`,
  `sub_u64`, `fetch_add_u64`, `fetch_sub_u64`, `compare_and_swap_u64`, and the
  `_i64` variants.

```v
import sync.stdatomic

fn main() {
	mut counter := stdatomic.new_atomic(0)
	assert counter.load() == 0
	counter.add(1)
	assert counter.load() == 1
	assert counter.compare_and_swap(1, 2)
	assert counter.swap(0) == 2
}
```
