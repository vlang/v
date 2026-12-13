## Description

`maps` is a module that provides utility functions to make working with maps easier.

`flat_map` requires its callback to return an array; it concatenates those arrays into one
result. Return `[item]` to contribute one item, or use `to_array` when the callback returns
a single value. A scalar-returning callback passed to `flat_map` is a type error.

```v
import maps

fn main() {
	values := {
		'a': 2
	}
	assert maps.flat_map(values, fn (key string, value int) []int {
		return [value, value * 10]
	}) == [2, 20]
	assert maps.to_array(values, fn (key string, value int) int {
		return value * 10
	}) == [20]
}
```

`new_counter[T]()` creates a `Counter[T]` for builtin map key types.
`inc(key)`, `dec(key)`, and `add_many(values)` change integer counts; missing keys read as zero
through `get(key)`. Counts may be zero or negative, and `total()` sums all counts.
`most_common(n)` returns up to `n` key/count entries in descending count order without
changing the counter. A nonpositive limit returns an empty array.

`new_default_map[K, V](factory)` creates a `DefaultMap[K, V]`.
`get(key)` invokes the factory only when the key is absent and stores its result.
`get_opt(key)` checks without creating an entry. `set(key, value)` stores or replaces a value,
and `len()` counts stored keys. Returned values use ordinary V assignment semantics;
references inside them are not deep-cloned. To replace an array or other stored value,
retrieve it, modify the local value, and call `set` with the result.

`grow(mut m, n)` reserves room for `n` more entries in `m` without rehashing.
